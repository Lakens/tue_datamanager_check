# The package to check: where it is, and its file and folder tables.

# Normalise a remote repository URL or DOI input (only called when `x` is not
# an existing local path). Accepts http(s) URLs, bare DOIs ("10.5281/zenodo.1"),
# "doi:10.xxxx/..." and "(dx.)doi.org/...". Returns a URL string, or NULL when
# `x` does not look like a URL or DOI.
.tdc_normalise_url <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return(NULL)
  s <- trimws(x)
  if (!nzchar(s)) return(NULL)
  if (grepl("^https?://", s, ignore.case = TRUE)) return(s)
  if (grepl("^doi\\s*:\\s*10\\.\\d{4,9}/\\S+$", s, ignore.case = TRUE, perl = TRUE)) {
    return(paste0("https://doi.org/", sub("^doi\\s*:\\s*", "", s, ignore.case = TRUE, perl = TRUE)))
  }
  if (grepl("^10\\.\\d{4,9}/\\S+$", s, perl = TRUE)) {
    return(paste0("https://doi.org/", s))
  }
  if (grepl("^(?:dx\\.)?doi\\.org/10\\.\\d{4,9}/\\S+$", s, ignore.case = TRUE, perl = TRUE)) {
    return(paste0("https://", s))
  }
  NULL
}

# Normalise a zip member path for safety and uniqueness checks.
.tdc_norm_zip_member <- function(name) {
  s <- gsub("\\\\", "/", as.character(name))
  s <- gsub("/+", "/", s)
  s <- sub("^(\\./)+", "", s)
  gsub("/\\.(?=/|$)", "", s, perl = TRUE)
}

# Unpack a local zip safely, refusing paths that escape `exdir` ("../",
# absolute paths, or Windows drive letters), duplicate normalised destinations,
# and failing loudly on listing/extraction warnings, errors, missing members,
# or size mismatches so a partially unpacked archive is never silently checked.
.tdc_safe_unzip <- function(zip_path, exdir) {
  list_warns <- character(0)
  lst <- tryCatch(
    withCallingHandlers(
      utils::unzip(zip_path, list = TRUE),
      warning = function(w) {
        list_warns <<- c(list_warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) stop("The zip file could not be opened: ", conditionMessage(e), call. = FALSE)
  )
  if (length(list_warns)) {
    stop("The zip file could not be opened cleanly: ", paste(unique(list_warns), collapse = "; "), call. = FALSE)
  }
  if (!is.data.frame(lst)) {
    stop("The zip file could not be opened.", call. = FALSE)
  }
  expected_rel <- character(0)
  expected_len <- numeric(0)
  if (nrow(lst) > 0) {
    raw_names <- as.character(lst$Name)
    if (any(is.na(raw_names) | !nzchar(raw_names))) {
      stop("The zip file contains unsafe paths and cannot be unpacked.", call. = FALSE)
    }
    bad <- grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", raw_names) |
      grepl("^([/\\\\]|[A-Za-z]:)", raw_names)
    if (any(bad)) stop("The zip file contains unsafe paths and cannot be unpacked.", call. = FALSE)
    norm_names <- .tdc_norm_zip_member(raw_names)
    is_dir <- grepl("/$", norm_names) | !nzchar(norm_names)
    file_idx <- which(!is_dir)
    expected_rel <- norm_names[file_idx]
    if (length(expected_rel) && (anyDuplicated(expected_rel) || anyDuplicated(tolower(expected_rel)))) {
      stop("The zip file contains duplicate member paths and cannot be unpacked.", call. = FALSE)
    }
    expected_len <- if ("Length" %in% names(lst)) suppressWarnings(as.numeric(lst$Length[file_idx])) else rep(NA_real_, length(file_idx))
    if (length(expected_rel) && any(is.na(expected_len) | !is.finite(expected_len) | expected_len < 0)) {
      stop("The zip file contains members with unverifiable sizes and cannot be unpacked.", call. = FALSE)
    }
  }
  warns <- character(0)
  extracted <- tryCatch(
    withCallingHandlers(
      utils::unzip(zip_path, exdir = exdir),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) stop("The zip file could not be unpacked: ", conditionMessage(e), call. = FALSE)
  )
  if (length(warns)) {
    stop("The zip file could not be unpacked completely: ", paste(unique(warns), collapse = "; "), call. = FALSE)
  }
  if (length(expected_rel) > 0L) {
    targets <- file.path(exdir, expected_rel)
    links <- Sys.readlink(targets)
    is_link <- !is.na(links) & nzchar(links)
    info <- file.info(targets)
    ok <- file.exists(targets) & (info$isdir %in% FALSE) & !is_link & utils::file_test("-f", targets)
    if (!all(ok)) {
      stop("The zip file could not be unpacked completely.", call. = FALSE)
    }
    canon_targets <- normalizePath(targets, winslash = "/", mustWork = TRUE)
    actual_rel <- .tdc_norm_zip_member(list.files(exdir, recursive = TRUE, all.files = TRUE, no.. = TRUE))
    if (length(unique(canon_targets)) != length(expected_rel) ||
        length(actual_rel) != length(expected_rel) ||
        !setequal(actual_rel, expected_rel)) {
      stop("The zip file could not be unpacked completely (member mismatch).", call. = FALSE)
    }
    sizes <- info$size
    if (any(is.na(sizes) | !is.finite(sizes) | sizes != expected_len)) {
      stop("The zip file could not be unpacked completely (extracted size mismatch).", call. = FALSE)
    }
  }
  extracted
}

# Whether metacheck's repo_check() supports `check_ownership = FALSE`
# (metacheck >= 0.6.0.12). Checked by argument name rather than version number,
# as for reproducibility_check's `layout`.
.tdc_has_check_ownership <- function() {
  tryCatch("check_ownership" %in% names(metacheck::module_info("repo_check")$arg_defaults),
           error = function(e) FALSE)
}

# The package folder. A zip is unpacked into a temporary folder so its
# contents can be checked (RAPS asks for unzipped packages; section 2 reports
# it). A folder that holds only one folder (apart from junk files such as
# .DS_Store) is a wrapper: the inner folder is the package. Junk files beside
# a wrapper folder (__MACOSX/ and .DS_Store at the top of a zip) lie outside
# the package folder that repo_check lists, so they are kept in `outer_junk`
# (paths from the top of what was handed in) for the junk check.
# Returns list(path, zipped, wrapper, outer_junk, given); path is NULL without
# local_path.
.tdc_package <- function(local_path) {
  out <- list(path = NULL, root = NULL, zipped = FALSE, wrapper = NULL, outer_junk = character(0),
              given = local_path, fetched = NULL)
  if (is.null(local_path)) return(out)
  if (!file.exists(local_path)) {
    url <- .tdc_normalise_url(local_path)
    if (!is.null(url)) {
      f <- .tdc_fetch_repo(url)
      out$path <- f$path
      out$root <- f$path
      out$outer_junk <- f$junk
      out$fetched <- f
      return(out)
    }
    stop("No folder or file found at ", local_path)
  }
  path <- normalizePath(local_path, winslash = "/", mustWork = TRUE)
  if (!dir.exists(path)) {
    if (!grepl("\\.zip$", path, ignore.case = TRUE)) {
      stop("local_path must be a folder, or a zip of one: ", local_path)
    }
    tmp <- tempfile("tdc_zip_")
    dir.create(tmp, recursive = TRUE)
    .tdc_safe_unzip(path, exdir = tmp)
    out$zipped <- TRUE
    path <- normalizePath(tmp, winslash = "/", mustWork = TRUE)
  }
  out$root <- path
  prefix <- ""
  repeat {
    entries <- list.files(path, all.files = TRUE, no.. = TRUE)
    junk <- metacheck:::.is_useless_file(entries)
    real <- entries[!junk]
    if (length(real) == 1 && dir.exists(file.path(path, real))) {
      out$wrapper <- c(out$wrapper, real)
      # (paste0() gives the prefix alone when there is no junk, hence the if)
      if (any(junk)) {
        out$outer_junk <- c(out$outer_junk, paste0(prefix, entries[junk],
                                                   ifelse(dir.exists(file.path(path, entries[junk])), "/", "")))
      }
      prefix <- paste0(prefix, real, "/")
      path <- file.path(path, real)
    } else break
  }
  out$path <- path
  out
}

# A link to an online repository (GitHub, OSF, Zenodo, Dataverse, ...): its
# public files, listed by repo_check and downloaded with metacheck's
# download_repo_files() (at most `max_file_size` MB per file and
# `max_download_size` MB in all, as on the SURF server), are copied into a
# temporary folder named after the repository, with the repository's folder
# structure, so the package is checked exactly as a local folder. Junk files
# are not downloaded (repo_check leaves them out of its file list); they come
# back as `junk` (repo_check's useless_files), for the junk check.
# Returns list(path, url, n_files, not_fetched, junk).
.tdc_fetch_repo <- function(url, max_file_size = 100, max_download_size = 500) {
  paper <- metacheck::test_paper(text = url, url = url)
  paper$info$title <- url
  has_own <- .tdc_has_check_ownership()
  rc <- if (has_own) {
    metacheck::module_run(paper, "repo_check", check_ownership = FALSE)
  } else {
    metacheck::module_run(paper, "repo_check")
  }
  files <- rc$table
  if (is.null(files) || !nrow(files)) {
    if (!has_own && !is.null(rc$table_not_checked) && nrow(rc$table_not_checked)) {
      stop("Listing ", url, " requires metacheck >= 0.6.0.12 (repo_check(check_ownership = FALSE)).",
           call. = FALSE)
    }
    why <- if (!is.null(rc$gated_repos) && nrow(rc$gated_repos)) paste0(" (", paste(unique(rc$gated_repos[[ncol(rc$gated_repos)]]), collapse = "; "), ")") else ""
    stop("No files could be listed at ", url, why, call. = FALSE)
  }
  files <- metacheck::download_repo_files(files, max_file_size = max_file_size,
                                          max_download_size = max_download_size)
  rel <- if ("file_path" %in% names(files)) files$file_path else files$file_name
  rel[is.na(rel) | !nzchar(rel)] <- files$file_name[is.na(rel) | !nzchar(rel)]
  rel <- sub("^/+", "", gsub("\\\\", "/", rel))
  got <- !is.na(files$file_location) & file.exists(files$file_location %||% "") &
    !grepl("(^|/)\\.\\.(/|$)", rel)
  name <- gsub("[^A-Za-z0-9._-]+", "_", sub("[?#].*$", "", basename(sub("/+$", "", url))))
  if (!nzchar(name) || name %in% c(".", "..")) name <- "repository"
  dest <- file.path(tempdir(), paste0("tdc_fetched_", as.integer(Sys.time())), name)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  for (i in which(got)) {
    target <- file.path(dest, rel[[i]])
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    file.copy(files$file_location[[i]], target, overwrite = TRUE)
  }
  junk <- rc$useless_files
  list(path = normalizePath(dest, winslash = "/"), url = url, n_files = sum(got),
       not_fetched = rel[!got],
       junk = if (!is.null(junk) && nrow(junk)) junk$file_path else character(0))
}

# The file table from repo_check's table: path (relative, "/"), name, ext,
# data_type, doc_role, size, location and repo_url. Junk files are not in it.
.tdc_files <- function(tbl) {
  if (is.null(tbl) || nrow(tbl) == 0) {
    return(data.frame(path = character(0), name = character(0), ext = character(0),
                      data_type = character(0), doc_role = character(0),
                      size = numeric(0), location = character(0), repo_url = character(0)))
  }
  col <- function(n) if (n %in% names(tbl)) tbl[[n]] else rep(NA, nrow(tbl))
  path <- col("file_path")
  path[is.na(path) | !nzchar(path)] <- col("file_name")[is.na(path) | !nzchar(path)]
  data.frame(path = gsub("\\\\", "/", path),
             name = col("file_name"),
             ext = tolower(tools::file_ext(col("file_name"))),
             data_type = col("data_type"),
             doc_role = col("doc_role"),
             size = suppressWarnings(as.numeric(col("file_size"))),
             location = col("file_location"),
             repo_url = col("repo_url"))
}

# A description of the package for the LLM (the revised README): the files
# at the top, and per folder (down to 3 levels) its own files and formats and
# what lies in its subfolders, so a package of thousands of files is
# described in a few dozen lines rather than file by file.
.tdc_package_info <- function(files, folders) {
  fmt_of <- function(ext) {
    e <- sort(table(ifelse(nzchar(ext), paste0(".", ext), "no extension")), decreasing = TRUE)
    paste(sprintf("%s %s", format(as.integer(e), big.mark = ",", trim = TRUE), names(e)), collapse = ", ")
  }
  dir_of <- ifelse(grepl("/", files$path), dirname(files$path), "")
  top_files <- files$path[dir_of == ""]
  shown <- folders[lengths(strsplit(folders, "/", fixed = TRUE)) <= 3]
  lines <- vapply(shown, function(f) {
    own <- dir_of == f
    below <- startsWith(files$path, paste0(f, "/")) & !own
    subs <- folders[dirname(folders) == f]
    paste0(f, "/: ",
           if (any(own)) sprintf("%d file%s (%s)", sum(own), if (sum(own) == 1) "" else "s", fmt_of(files$ext[own])) else "no files of its own",
           if (length(subs)) sprintf("; %d subfolder%s with %s file%s (%s)", length(subs), if (length(subs) == 1) "" else "s",
                                     format(sum(below), big.mark = ","), if (sum(below) == 1) "" else "s",
                                     if (any(below)) fmt_of(files$ext[below]) else "none") else "")
  }, character(1))
  paste0(
    "Files at the top: ", if (length(top_files)) paste(top_files, collapse = ", ") else "(none)", "\n",
    "All formats: ", fmt_of(files$ext), "\n",
    "Folders:\n", if (length(lines)) paste(lines, collapse = "\n") else "(none)")
}

# Every folder of the package (relative paths), without junk and hidden
# folders: for a local folder listed from disk (so empty folders are in it),
# else made from the files' paths.
.tdc_folders <- function(path, files) {
  if (!is.null(path)) {
    f <- list.dirs(path, recursive = TRUE, full.names = FALSE)
  } else {
    f <- unique(unlist(lapply(strsplit(files$path, "/", fixed = TRUE), function(s) {
      if (length(s) < 2) return(character(0))
      vapply(seq_len(length(s) - 1), function(i) paste(s[seq_len(i)], collapse = "/"), character(1))
    })))
  }
  f <- f[nzchar(f)]
  f[!metacheck:::.is_useless_file(f) & !grepl("(^|/)\\.", f)]
}
