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

# File names in a zip that are not UTF-8. A zip made on Windows stores names
# with accented letters in the old DOS encoding (the zip format's default,
# IBM code page 437) unless it marks them as UTF-8. On Linux and macOS such a
# name is unpacked byte for byte and is then not valid text: text functions
# stop on it ("input string 1 is invalid"). They are read as code page 437,
# as the zip format says, so the check runs; a letter stored in another old
# encoding shows as another letter, and nothing else changes.
.tdc_zip_names_utf8 <- function(x) {
  bad <- !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], from = "CP437", to = "UTF-8")
  x
}

# Gives the unpacked files and folders whose names are not valid UTF-8 the
# names .tdc_zip_names_utf8() reads, the deepest first, so that a folder is
# renamed after what is in it.
.tdc_rename_to_utf8 <- function(exdir) {
  all <- list.files(exdir, recursive = TRUE, all.files = TRUE, include.dirs = TRUE, no.. = TRUE)
  if (!length(all) || all(validUTF8(all))) return(invisible(NULL))
  parts <- strsplit(all, "/", fixed = TRUE, useBytes = TRUE)
  for (i in order(lengths(parts), decreasing = TRUE)) {
    name <- parts[[i]][[length(parts[[i]])]]
    if (validUTF8(name)) next
    to_name <- .tdc_zip_names_utf8(name)
    parent <- do.call(file.path, as.list(c(exdir, parts[[i]][-length(parts[[i]])])))
    to <- file.path(parent, to_name)
    if (is.na(to_name) || file.exists(to) || !file.rename(file.path(parent, name), to)) {
      stop("The zip file holds file names that could not be read and cannot be unpacked.", call. = FALSE)
    }
  }
  invisible(NULL)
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
    raw_names <- .tdc_zip_names_utf8(as.character(lst$Name))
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
    # "README.md" next to "readme.md" is two files on Linux, and one that
    # overwrites the other on Windows and macOS: refused only there.
    one_case <- .Platform$OS.type == "windows" || identical(unname(Sys.info()[["sysname"]]), "Darwin")
    if (length(expected_rel) && (anyDuplicated(expected_rel) || (one_case && anyDuplicated(tolower(expected_rel))))) {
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
  .tdc_rename_to_utf8(exdir)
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

# The package folder, zip, or remote repository URL/DOI.
# - A local zip is unpacked safely into a temporary folder so its contents can
#   be checked (RAPS asks for unzipped packages; section 2 reports it).
# - A local folder that holds only one folder (apart from junk files such as
#   .DS_Store) is a wrapper: the inner folder is the package. Junk files beside
#   a wrapper folder (__MACOSX/ and .DS_Store at the top of a zip) lie outside
#   the package folder that repo_check lists, so they are kept in `outer_junk`.
# - A remote URL or DOI is NOT eagerly copied to a temp folder: repo_check()
#   lists all files once (keeping full metadata for unfetched files and remote
#   archives), and data_check / code_check / .tdc_fetch_aux_files() download
#   only what content checks need.
# Returns list(path, url, remote, zipped, wrapper, outer_junk, given).
.tdc_package <- function(local_path) {
  out <- list(path = NULL, root = NULL, url = NULL, remote = FALSE, zipped = FALSE,
              wrapper = NULL, outer_junk = character(0), given = local_path)
  if (is.null(local_path)) return(out)
  if (!file.exists(local_path)) {
    url <- .tdc_normalise_url(local_path)
    if (!is.null(url)) {
      out$url <- url
      out$remote <- TRUE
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

# List a remote online repository once via repo_check(check_ownership = FALSE).
# Stops with an actionable message if an older metacheck lacks check_ownership
# and sets the deposit aside, or if no files could be listed.
.tdc_list_remote <- function(url) {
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
    why <- if (!is.null(rc$gated_repos) && nrow(rc$gated_repos)) {
      paste0(" (", paste(unique(rc$gated_repos[[ncol(rc$gated_repos)]]), collapse = "; "), ")")
    } else ""
    stop("No files could be listed at ", url, why, call. = FALSE)
  }
  rc
}

# TRUE for each element of `loc` that names an existing local file (safe for
# NA, logical NA, empty strings, and length-0 vectors).
.tdc_has_local <- function(loc) {
  if (is.null(loc) || !length(loc)) return(logical(0))
  loc <- as.character(loc)
  ok <- !is.na(loc) & nzchar(loc)
  out <- rep(FALSE, length(loc))
  if (any(ok)) out[ok] <- file.exists(loc[ok])
  out
}

# The file table from repo_check's table: path (relative, "/"), name, ext,
# data_type, doc_role, size, location, repo_url, plus remote archive metadata
# (file_url, archive_url, archive_member, archive_size, archive_format,
# archive_file_path). Junk files are not in it.
.tdc_files <- function(tbl) {
  if (is.null(tbl) || nrow(tbl) == 0) {
    return(data.frame(path = character(0), name = character(0), ext = character(0),
                      data_type = character(0), doc_role = character(0),
                      size = numeric(0), location = character(0), repo_url = character(0),
                      file_url = character(0), archive_url = character(0),
                      archive_member = character(0), archive_size = numeric(0),
                      archive_format = character(0), archive_file_path = character(0)))
  }
  col <- function(n, na_val = NA_character_) {
    if (n %in% names(tbl)) tbl[[n]] else rep(na_val, nrow(tbl))
  }
  ccol <- function(n) as.character(col(n, NA_character_))
  path <- ccol("file_path")
  nm <- ccol("file_name")
  path[is.na(path) | !nzchar(path)] <- nm[is.na(path) | !nzchar(path)]
  data.frame(path = gsub("\\\\", "/", path),
             name = nm,
             ext = tolower(tools::file_ext(nm)),
             data_type = ccol("data_type"),
             doc_role = ccol("doc_role"),
             size = suppressWarnings(as.numeric(col("file_size", NA_real_))),
             location = ccol("file_location"),
             repo_url = ccol("repo_url"),
             file_url = ccol("file_url"),
             archive_url = ccol("archive_url"),
             archive_member = ccol("archive_member"),
             archive_size = suppressWarnings(as.numeric(col("archive_size", NA_real_))),
             archive_format = ccol("archive_format"),
             archive_file_path = gsub("\\\\", "/", ccol("archive_file_path")))
}

# Normalised file-identity columns from either .tdc_files() or metacheck tables.
.tdc_norm_identity <- function(tbl) {
  n <- nrow(tbl)
  col <- function(a, b = NULL) {
    if (a %in% names(tbl)) as.character(tbl[[a]])
    else if (!is.null(b) && b %in% names(tbl)) as.character(tbl[[b]])
    else rep(NA_character_, n)
  }
  nm <- col("name", "file_name")
  p <- col("path", "file_path")
  p[is.na(p) | !nzchar(p)] <- nm[is.na(p) | !nzchar(p)]
  p <- gsub("\\\\", "/", p)
  norm_opt <- function(v) {
    v <- as.character(v)
    v[is.na(v) | !nzchar(v)] <- NA_character_
    v
  }
  list(path = norm_opt(p), repo = norm_opt(col("repo_url")),
       arch = norm_opt(col("archive_url")), memb = norm_opt(col("archive_member")))
}

# Shared bidirectional file-row matcher between two file tables (`dst` -> `src`).
# Enforces strict archive and repository identity:
#   1. Exact (repo_url, archive_url, archive_member), then unique (archive_url, archive_member).
#   2. (repo_url, path) ONLY when unique across the full table on BOTH sides and
#      no known archive_url/archive_member conflicts.
#   3. Bare path ONLY when at least one side lacks repo_url, path is unique on
#      BOTH sides, and no known repo/archive metadata conflicts.
.tdc_match_file_rows <- function(dst, src) {
  n_d <- if (is.data.frame(dst)) nrow(dst) else 0L
  n_s <- if (is.data.frame(src)) nrow(src) else 0L
  out <- rep(NA_integer_, n_d)
  if (!n_d || !n_s) return(out)
  d <- .tdc_norm_identity(dst)
  s <- .tdc_norm_identity(src)
  compat <- function(i, j) {
    if (!is.na(d$repo[[i]]) && !is.na(s$repo[[j]]) && d$repo[[i]] != s$repo[[j]]) return(FALSE)
    if (!is.na(d$arch[[i]]) && !is.na(s$arch[[j]]) && d$arch[[i]] != s$arch[[j]]) return(FALSE)
    if (!is.na(d$memb[[i]]) && !is.na(s$memb[[j]]) && d$memb[[i]] != s$memb[[j]]) return(FALSE)
    TRUE
  }
  is_uniq <- function(k) !is.na(k) & !duplicated(k) & !duplicated(k, fromLast = TRUE)

  # 1a. Exact (repo_url, archive_url, archive_member) ONLY when unique on BOTH
  #     full tables (nested archive children can inherit outer archive_url and
  #     archive_member, in which case tier 2 disambiguates by unique path).
  d_ra <- !is.na(d$repo) & !is.na(d$arch) & !is.na(d$memb)
  s_ra <- !is.na(s$repo) & !is.na(s$arch) & !is.na(s$memb)
  if (any(d_ra) && any(s_ra)) {
    k_d_ra <- ifelse(d_ra, paste(d$repo, d$arch, d$memb, sep = "\r"), NA_character_)
    k_s_ra <- ifelse(s_ra, paste(s$repo, s$arch, s$memb, sep = "\r"), NA_character_)
    u_d <- is_uniq(k_d_ra)
    u_s <- is_uniq(k_s_ra)
    for (i in which(d_ra & u_d)) {
      j <- match(k_d_ra[[i]], k_s_ra)
      if (!is.na(j) && u_s[[j]]) out[[i]] <- j
    }
  }

  # 1b. (archive_url, archive_member) when repo_url is absent on a side, unique on both
  need <- is.na(out)
  d_a <- need & !is.na(d$arch) & !is.na(d$memb)
  s_a <- !is.na(s$arch) & !is.na(s$memb)
  if (any(d_a) && any(s_a)) {
    k_d_all <- ifelse(!is.na(d$arch) & !is.na(d$memb), paste(d$arch, d$memb, sep = "\r"), NA_character_)
    k_s_all <- ifelse(s_a, paste(s$arch, s$memb, sep = "\r"), NA_character_)
    u_d <- is_uniq(k_d_all)
    u_s <- is_uniq(k_s_all)
    for (i in which(d_a & u_d)) {
      j <- match(k_d_all[[i]], k_s_all)
      if (!is.na(j) && u_s[[j]] && compat(i, j)) out[[i]] <- j
    }
  }

  # 2. (repo_url, path) when unique across BOTH full tables and compatible
  need <- is.na(out)
  if (any(need)) {
    k_d_rp <- ifelse(!is.na(d$repo) & !is.na(d$path), paste(d$repo, d$path, sep = "\r"), NA_character_)
    k_s_rp <- ifelse(!is.na(s$repo) & !is.na(s$path), paste(s$repo, s$path, sep = "\r"), NA_character_)
    u_d <- is_uniq(k_d_rp)
    u_s <- is_uniq(k_s_rp)
    for (i in which(need & u_d)) {
      j <- match(k_d_rp[[i]], k_s_rp)
      if (!is.na(j) && u_s[[j]] && compat(i, j)) out[[i]] <- j
    }
  }

  # 3. Path-only fallback ONLY when at least one side lacks repo_url, unique on
  #    BOTH full tables, and compatible
  need <- is.na(out)
  if (any(need)) {
    u_d <- is_uniq(d$path)
    u_s <- is_uniq(s$path)
    for (i in which(need & u_d)) {
      j <- match(d$path[[i]], s$path)
      if (is.na(j) || !u_s[[j]]) next
      if (!is.na(d$repo[[i]]) && !is.na(s$repo[[j]])) next
      if (compat(i, j)) out[[i]] <- j
    }
  }
  out
}

# Attach existing local file_location paths from another module's file table
# (data_check$structure, code_check$table, download_repo_files() output) onto
# `files`, without altering repo_check's classification columns (data_type,
# doc_role). Uses the shared strict identity matcher (.tdc_match_file_rows()).
.tdc_attach_locations <- function(files, tbl) {
  if (!nrow(files) || is.null(tbl) || !is.data.frame(tbl) || !nrow(tbl) ||
      !"file_location" %in% names(tbl)) return(files)
  loc <- as.character(tbl$file_location)
  ok <- .tdc_has_local(loc)
  if (!any(ok)) return(files)
  need <- !.tdc_has_local(files$location)
  if (!any(need)) return(files)
  h <- .tdc_match_file_rows(files, tbl)
  fill <- need & !is.na(h) & ok[h]
  if (any(fill)) files$location[fill] <- loc[h[fill]]
  files
}

# Derive an archive container's path from upstream `archive_file_path` when
# present, else from a member's combined display path (e.g.
# "data/bundle.zip/sub/results.csv" with archive_member "sub/results.csv" ->
# "data/bundle.zip") rather than blindly taking the first path segment.
.tdc_archive_container_path <- function(path, archive_member = NA_character_, archive_file_path = NA_character_) {
  n <- length(path)
  if (!n) return(character(0))
  path <- gsub("\\\\", "/", as.character(path))
  memb <- if (length(archive_member) == n) gsub("\\\\", "/", as.character(archive_member)) else rep(NA_character_, n)
  afp <- if (length(archive_file_path) == n) gsub("\\\\", "/", as.character(archive_file_path)) else rep(NA_character_, n)
  vapply(seq_len(n), function(i) {
    a <- afp[[i]]
    if (!is.na(a) && nzchar(a)) return(a)
    p <- path[[i]]
    if (is.na(p) || !nzchar(p)) return(NA_character_)
    m <- memb[[i]]
    if (!is.na(m) && nzchar(m)) {
      m <- sub("^/+", "", m)
      suf <- paste0("/", m)
      if (endsWith(p, suf) && nchar(p) > nchar(suf)) {
        return(substr(p, 1L, nchar(p) - nchar(suf)))
      }
    }
    hit <- regmatches(p, regexpr("^.*?\\.(?:tar\\.(?:gz|bz2|xz)|zip|tar|tgz|gz|bz2|xz|7z|rar)(?=/|$)",
                                 p, ignore.case = TRUE, perl = TRUE))
    if (length(hit) && nzchar(hit[[1]])) return(hit[[1]])
    sub("/.*$", "", p)
  }, character(1), USE.NAMES = FALSE)
}

# Integrate members of REMOTE opaque archives that repo_check could not peek
# over HTTP (ext in .tdc_archive_exts and archive_url NA) when data_check
# downloaded and expanded them in `dc_structure`, preserving container
# archive_size and recording downloaded zip paths (for complete member listing)
# plus any archives expanded only through data_check's filtered extractor.
# Never replaces local archive containers so .tdc_zip_members() sees all members.
.tdc_merge_expanded_archives <- function(files, dc_structure, remote = TRUE) {
  if (!isTRUE(remote) || !nrow(files) || is.null(dc_structure) || !is.data.frame(dc_structure) || !nrow(dc_structure)) return(files)
  is_opaque <- files$ext %in% .tdc_archive_exts & (is.na(files$archive_url) | !nzchar(files$archive_url))
  if (!any(is_opaque)) return(files)
  dc_files <- .tdc_files(dc_structure)
  if (!nrow(dc_files)) return(files)
  dc_arch_loc <- if ("archive_file_location" %in% names(dc_structure)) as.character(dc_structure$archive_file_location) else rep(NA_character_, nrow(dc_structure))
  out_list <- vector("list", nrow(files))
  changed <- FALSE
  partial_arch <- character(0)
  dl_arch_rows <- list()
  for (i in seq_len(nrow(files))) {
    if (!is_opaque[[i]]) {
      out_list[[i]] <- files[i, , drop = FALSE]
      next
    }
    arch_path <- files$path[[i]]
    arch_repo <- files$repo_url[[i]]
    pref <- paste0(arch_path, "/")
    same_repo <- if (!is.na(arch_repo) && nzchar(arch_repo)) {
      is.na(dc_files$repo_url) | !nzchar(dc_files$repo_url) | dc_files$repo_url == arch_repo
    } else TRUE
    idx_kids <- which(same_repo & startsWith(dc_files$path, pref))
    if (!length(idx_kids)) {
      out_list[[i]] <- files[i, , drop = FALSE]
      next
    }
    kids <- dc_files[idx_kids, , drop = FALSE]
    changed <- TRUE
    a_url <- if (!is.na(files$file_url[[i]]) && nzchar(files$file_url[[i]])) files$file_url[[i]] else paste0("expanded://", arch_repo %||% "", "/", arch_path)
    kids$archive_url <- a_url
    kids$archive_size <- files$size[[i]]
    kids$archive_member <- substr(kids$path, nchar(pref) + 1L, nchar(kids$path))
    kids$archive_format <- if (nzchar(files$ext[[i]])) files$ext[[i]] else NA_character_
    kids$archive_file_path <- arch_path
    if (is.na(kids$repo_url[1]) && !is.na(arch_repo)) kids$repo_url <- arch_repo
    out_list[[i]] <- kids
    # data_check's .archive_keep() omits ordinary PDFs/materials; record container
    # as partially expanded unless we can read its full zip directory below.
    partial_arch <- c(partial_arch, arch_path)
    aloc <- unique(dc_arch_loc[idx_kids])
    aloc <- aloc[.tdc_has_local(aloc)]
    if (length(aloc) && identical(files$ext[[i]], "zip")) {
      dl_arch_rows[[length(dl_arch_rows) + 1L]] <- data.frame(
        path = arch_path, name = basename(arch_path), ext = "zip",
        location = aloc[[1]]
      )
    }
  }
  if (!changed) return(files)
  res <- do.call(rbind, out_list)
  rownames(res) <- NULL
  attr(res, "partially_expanded_archives") <- unique(partial_arch)
  if (length(dl_arch_rows)) attr(res, "downloaded_archives") <- do.call(rbind, dl_arch_rows)
  res
}

# Fetch small remote files that TDC inspects directly when data_check has not
# already downloaded them: READMEs and codebooks (capped at `max_doc_mb` MB),
# plus format-inspected PDF/MAT/SVG/HTML files (capped at `max_fmt_mb` MB).
# Passes `repo_listing = rc_table` so upstream file-count limits are honoured,
# skips repositories already refused for file count (`refused_repos`), and
# records oversize/failed/gated files in attributes ("aux_oversize", "aux_failed").
.tdc_fetch_aux_files <- function(rc_table, files, max_doc_mb = 2, max_fmt_mb = 5,
                                 max_total_mb = 500, refused_repos = character(0)) {
  if (is.null(rc_table) || !nrow(rc_table) || !nrow(files)) return(files)
  has_local <- .tdc_has_local(files$location)
  has_target <- (!is.na(files$file_url) & nzchar(files$file_url)) |
    (!is.na(files$archive_url) & nzchar(files$archive_url) & !is.na(files$archive_member) & nzchar(files$archive_member))
  not_refused <- !(files$repo_url %in% refused_repos)
  mb <- 1024 * 1024
  is_doc <- files$doc_role %in% c("readme", "codebook")
  is_fmt <- files$ext %in% c("pdf", "mat", "svg", "html", "htm")
  # Effective per-file cap: a file matching both (e.g. a 3 MB README.pdf) uses
  # the higher cap so it is never both requested and marked oversize.
  cap_mb <- ifelse(is_doc & is_fmt, max(max_doc_mb, max_fmt_mb),
                   ifelse(is_fmt, max_fmt_mb, ifelse(is_doc, max_doc_mb, NA_real_)))
  eligible <- !has_local & has_target & not_refused & (is_doc | is_fmt)
  want <- eligible & (is.na(files$size) | files$size <= cap_mb * mb)
  over <- eligible & !is.na(files$size) & files$size > cap_mb * mb
  aux_oversize <- unique(as.character(files$name[over]))
  aux_failed <- character(0)
  if (!any(want)) {
    attr(files, "aux_oversize") <- aux_oversize[!is.na(aux_oversize) & nzchar(aux_oversize)]
    attr(files, "aux_failed") <- aux_failed
    return(files)
  }

  h_rc <- .tdc_match_file_rows(files, rc_table)
  sel <- unique(h_rc[want & !is.na(h_rc)])
  if (!length(sel)) {
    attr(files, "aux_oversize") <- aux_oversize[!is.na(aux_oversize) & nzchar(aux_oversize)]
    attr(files, "aux_failed") <- aux_failed
    return(files)
  }
  dl_err <- NULL
  dl <- tryCatch(
    suppressWarnings(suppressMessages(
      metacheck::download_repo_files(rc_table[sel, , drop = FALSE],
                                     max_file_size = max(max_doc_mb, max_fmt_mb),
                                     max_download_size = max_total_mb,
                                     repo_listing = rc_table)
    )),
    error = function(e) { dl_err <<- e; NULL }
  )
  if (!is.null(dl_err)) {
    aux_failed <- unique(c(aux_failed, as.character(files$name[want])))
  } else if (!is.null(dl)) {
    df_fail <- attr(dl, "failed")
    df_over <- attr(dl, "oversize_skipped")
    df_gated <- attr(dl, "gated")
    if (is.data.frame(df_fail) && "file_name" %in% names(df_fail)) {
      aux_failed <- unique(c(aux_failed, as.character(df_fail$file_name)))
    }
    if (is.data.frame(df_over) && "file_name" %in% names(df_over)) {
      aux_oversize <- unique(c(aux_oversize, as.character(df_over$file_name)))
    }
    if (is.data.frame(df_gated) && nrow(df_gated) && "repo_url" %in% names(df_gated)) {
      gated_names <- as.character(files$name[want & files$repo_url %in% df_gated$repo_url])
      aux_failed <- unique(c(aux_failed, gated_names))
    }
  }
  out <- .tdc_attach_locations(files, dl)
  # Any requested file still without a local copy after download_repo_files()
  # (e.g. silent refusal or budget exhaustion) must be recorded, not silently fine
  still_miss <- want & !.tdc_has_local(out$location)
  if (any(still_miss)) {
    unaccounted <- setdiff(as.character(out$name[still_miss]), c(aux_failed, aux_oversize))
    if (length(unaccounted)) aux_failed <- unique(c(aux_failed, unaccounted))
  }
  attr(out, "aux_oversize") <- aux_oversize[!is.na(aux_oversize) & nzchar(aux_oversize)]
  attr(out, "aux_failed") <- aux_failed[!is.na(aux_failed) & nzchar(aux_failed)]
  out
}

# Remote archives whose members were peeked/expanded into `files`
# (archive_url populated): data.frame(name, archive_url, format) with one row
# per distinct archive_url so archives sharing a basename never collide.
.tdc_remote_archive_table <- function(files) {
  empty <- data.frame(name = character(0), archive_url = character(0), format = character(0))
  if (!nrow(files) || !"archive_url" %in% names(files)) return(empty)
  in_arch <- !is.na(files$archive_url) & nzchar(files$archive_url)
  if (!any(in_arch)) return(empty)
  arch_rows <- files[in_arch, , drop = FALSE]
  uniq <- !duplicated(arch_rows$archive_url)
  sub_rows <- arch_rows[uniq, , drop = FALSE]
  memb <- if ("archive_member" %in% names(sub_rows)) sub_rows$archive_member else rep(NA_character_, nrow(sub_rows))
  afp <- if ("archive_file_path" %in% names(sub_rows)) sub_rows$archive_file_path else rep(NA_character_, nrow(sub_rows))
  nm <- .tdc_archive_container_path(sub_rows$path, memb, afp)
  fmt <- if ("archive_format" %in% names(sub_rows)) tolower(as.character(sub_rows$archive_format)) else rep(NA_character_, nrow(sub_rows))
  miss_fmt <- is.na(fmt) | !nzchar(fmt)
  if (any(miss_fmt)) fmt[miss_fmt] <- tolower(tools::file_ext(nm[miss_fmt]))
  data.frame(name = nm, archive_url = sub_rows$archive_url, format = fmt)
}

# Container names of distinct remote archives (one per distinct archive_url).
.tdc_remote_archives <- function(files) {
  .tdc_remote_archive_table(files)$name
}

# File table for structure/depth/layout/naming/README-inventory checks: remote
# peeked archive members (!is.na(archive_url)) are collapsed to one container
# row per distinct archive_url, matching how a local folder represents a .zip
# file (whose members are checked for formats, not depth, layout or naming).
.tdc_structure_files <- function(files) {
  if (!nrow(files) || !"archive_url" %in% names(files)) return(files)
  in_arch <- !is.na(files$archive_url) & nzchar(files$archive_url)
  if (!any(in_arch)) return(files)
  plain <- files[!in_arch, , drop = FALSE]
  arch_rows <- files[in_arch, , drop = FALSE]
  uniq <- !duplicated(arch_rows$archive_url)
  arch_rep <- arch_rows[uniq, , drop = FALSE]
  memb <- if ("archive_member" %in% names(arch_rep)) arch_rep$archive_member else rep(NA_character_, nrow(arch_rep))
  afp <- if ("archive_file_path" %in% names(arch_rep)) arch_rep$archive_file_path else rep(NA_character_, nrow(arch_rep))
  arch_names <- .tdc_archive_container_path(arch_rep$path, memb, afp)
  arch_rep$path <- arch_names
  arch_rep$name <- basename(arch_rep$path)
  arch_rep$ext <- tolower(tools::file_ext(arch_rep$name))
  arch_rep$data_type <- "unknown"
  arch_rep$doc_role <- NA_character_
  arch_rep$size <- arch_rep$archive_size
  arch_rep$location <- NA_character_
  arch_rep$archive_url <- NA_character_
  arch_rep$archive_member <- NA_character_
  if ("archive_file_path" %in% names(arch_rep)) arch_rep$archive_file_path <- NA_character_
  out <- rbind(plain, arch_rep)
  rownames(out) <- NULL
  out
}

# Unified content inventory for components, ethics/people, missing values, and
# acquisition coverage accounting: replaces listed local zip containers with
# their classified members (and includes any non-zip local archive members
# expanded by data_check) while keeping `files`/`struct_files` untouched for
# structure, size, naming and zipped checks.
.tdc_content_files <- function(files, members = NULL, dc_structure = NULL) {
  if (!nrow(files)) return(files)
  out <- files
  ensure_cols <- function(df) {
    template <- .tdc_files(NULL)
    for (nm in names(template)) {
      if (!nm %in% names(df)) df[[nm]] <- rep(if (is.numeric(template[[nm]])) NA_real_ else NA_character_, nrow(df))
    }
    df[, names(template), drop = FALSE]
  }
  out <- ensure_cols(out)
  listed_zips <- if (!is.null(members)) attr(members, "listed_zips") %||% character(0) else character(0)
  if (length(listed_zips)) {
    is_listed_local_zip <- out$ext %in% .tdc_archive_exts &
      (is.na(out$archive_url) | !nzchar(out$archive_url)) &
      out$path %in% listed_zips
    if (any(is_listed_local_zip)) out <- out[!is_listed_local_zip, , drop = FALSE]
  }
  key_of <- function(df) paste(ifelse(is.na(df$repo_url), "", df$repo_url), df$path, sep = "\r")
  if (is.data.frame(members) && nrow(members)) {
    m_repo <- if ("repo_url" %in% names(members)) as.character(members$repo_url) else rep(NA_character_, nrow(members))
    m_role <- if ("doc_role" %in% names(members)) as.character(members$doc_role) else rep(NA_character_, nrow(members))
    m_size <- if ("size" %in% names(members)) suppressWarnings(as.numeric(members$size)) else rep(NA_real_, nrow(members))
    m_cont <- if ("container" %in% names(members)) as.character(members$container) else .tdc_archive_container_path(members$path, members$member)
    m_df <- data.frame(
      path = as.character(members$path),
      name = as.character(members$name),
      ext = as.character(members$ext),
      data_type = as.character(members$data_type),
      doc_role = m_role,
      size = m_size,
      location = as.character(members$location),
      repo_url = m_repo,
      file_url = rep(NA_character_, nrow(members)),
      archive_url = rep(NA_character_, nrow(members)),
      archive_member = as.character(members$member),
      archive_size = rep(NA_real_, nrow(members)),
      archive_format = rep("zip", nrow(members)),
      archive_file_path = m_cont
    )
    add_m <- !key_of(m_df) %in% key_of(out)
    if (any(add_m)) out <- rbind(out, m_df[add_m, , drop = FALSE])
  }
  # Also surface any extracted children of remaining local non-zip archives
  # (e.g. local .tar.gz expanded by data_check) without removing the opaque
  # container from opaque_archives.
  if (is.data.frame(dc_structure) && nrow(dc_structure)) {
    dc_f <- .tdc_files(dc_structure)
    local_arch <- out[out$ext %in% .tdc_archive_exts & (is.na(out$archive_url) | !nzchar(out$archive_url)), , drop = FALSE]
    if (nrow(local_arch) && nrow(dc_f)) {
      extra <- list()
      for (i in seq_len(nrow(local_arch))) {
        pref <- paste0(local_arch$path[[i]], "/")
        same_repo <- if (!is.na(local_arch$repo_url[[i]]) && nzchar(local_arch$repo_url[[i]])) {
          is.na(dc_f$repo_url) | !nzchar(dc_f$repo_url) | dc_f$repo_url == local_arch$repo_url[[i]]
        } else TRUE
        kids <- dc_f[same_repo & startsWith(dc_f$path, pref), , drop = FALSE]
        if (!nrow(kids)) next
        kids$archive_member <- substr(kids$path, nchar(pref) + 1L, nchar(kids$path))
        kids$archive_format <- if (nzchar(local_arch$ext[[i]])) local_arch$ext[[i]] else NA_character_
        kids$archive_file_path <- local_arch$path[[i]]
        if (is.na(kids$repo_url[[1]]) && !is.na(local_arch$repo_url[[i]])) kids$repo_url <- local_arch$repo_url[[i]]
        extra[[length(extra) + 1L]] <- kids
      }
      if (length(extra)) {
        ex_df <- do.call(rbind, extra)
        add_e <- !key_of(ex_df) %in% key_of(out)
        if (any(add_e)) out <- rbind(out, ex_df[add_e, , drop = FALSE])
      }
    }
    out <- .tdc_attach_locations(out, dc_structure)
  }
  rownames(out) <- NULL
  out
}

# Fallback tabular extensions when running against an older metacheck without
# data_format(). Current metacheck exposes data_format(), which is preferred.
.tdc_tabular_exts <- c("csv", "tsv", "txt", "dat", "tab", "table", "xls", "xlsx", "xlsm",
                       "ods", "fods", "sav", "zsav", "por", "dta", "sas7bdat", "xpt",
                       "rds", "rda", "rdata", "jasp", "omv")

# Whether each row of `files` is a readable tabular data file according to
# metacheck's own data_format() classifier.
.tdc_is_tabular_data <- function(files) {
  if (!nrow(files)) return(logical(0))
  mc_ns <- asNamespace("metacheck")
  is_tab_ext <- if (exists("data_format", envir = mc_ns, inherits = FALSE)) {
    get("data_format", envir = mc_ns, inherits = FALSE)(files$ext) == "tabular"
  } else {
    files$ext %in% .tdc_tabular_exts
  }
  files$data_type %in% "data" & is_tab_ext
}

# Package size summary: total known STORED bytes plus whether any file or
# archive size was unknown (NA, e.g. LDbase). Counts each distinct remote
# archive_url once via archive_size. When archive_size is unknown, uncompressed
# member sizes are tracked separately (`unpacked_unknown_bytes`) rather than
# added to the stored lower bound so they never falsely exceed 2 TB.
.tdc_size_info <- function(files) {
  if (!nrow(files)) return(list(bytes = 0, unknown = FALSE, n_unknown = 0L, unpacked_unknown_bytes = 0))
  if (!"archive_url" %in% names(files)) {
    na_sz <- is.na(files$size)
    return(list(bytes = sum(as.numeric(files$size), na.rm = TRUE),
                unknown = any(na_sz), n_unknown = sum(na_sz), unpacked_unknown_bytes = 0))
  }
  in_arch <- !is.na(files$archive_url) & nzchar(files$archive_url)
  plain_sz <- as.numeric(files$size[!in_arch])
  plain_bytes <- sum(plain_sz, na.rm = TRUE)
  n_unk <- sum(is.na(plain_sz))
  if (!any(in_arch)) {
    return(list(bytes = plain_bytes, unknown = n_unk > 0L, n_unknown = n_unk, unpacked_unknown_bytes = 0))
  }
  arch_rows <- files[in_arch, , drop = FALSE]
  by_url <- split(arch_rows, factor(arch_rows$archive_url, unique(arch_rows$archive_url)))
  arch_bytes <- 0
  unpacked_unknown <- 0
  for (g in by_url) {
    asz <- g$archive_size[!is.na(g$archive_size)]
    if (length(asz)) {
      arch_bytes <- arch_bytes + as.numeric(asz[[1]])
    } else {
      n_unk <- n_unk + 1L
      unpacked_unknown <- unpacked_unknown + sum(as.numeric(g$size), na.rm = TRUE)
    }
  }
  list(bytes = plain_bytes + arch_bytes, unknown = n_unk > 0L, n_unknown = n_unk,
       unpacked_unknown_bytes = unpacked_unknown)
}

# Package total known stored size in bytes.
.tdc_total_bytes <- function(files) {
  .tdc_size_info(files)$bytes
}

# Summary of how the package was acquired and which files were downloaded and
# actually inspected for content checks (remote URL/DOI vs local zip/folder).
# `content_files` (defaults to `files`) supplies the unified content inventory
# (including classified local zip members) so archived data/code/codebooks are
# accounted for identically to plain files.
.tdc_acquisition <- function(pkg, rc, files, dc, cc, unreadable = character(0), dc_error = NULL,
                             content_files = files, opaque_archives = character(0)) {
  mode <- if (isTRUE(pkg$remote)) "remote"
          else if (isTRUE(pkg$zipped)) "zip"
          else if (!is.null(pkg$path)) "folder"
          else "paper"
  cfiles <- if (is.data.frame(content_files)) content_files else files
  opaque_archives <- unique(as.character(opaque_archives))
  opaque_archives <- opaque_archives[!is.na(opaque_archives) & nzchar(opaque_archives)]
  has_local <- .tdc_has_local(cfiles$location)
  has_local_files <- .tdc_has_local(files$location)
  is_arch_member <- rep(FALSE, nrow(cfiles))
  if ("archive_member" %in% names(cfiles)) {
    is_arch_member <- is_arch_member | (!is.na(cfiles$archive_member) & nzchar(cfiles$archive_member))
  }
  if ("archive_url" %in% names(cfiles)) {
    is_arch_member <- is_arch_member | (!is.na(cfiles$archive_url) & nzchar(cfiles$archive_url))
  }
  mc_ns <- asNamespace("metacheck")

  # Detect Git LFS pointers among local files (metacheck excludes them from reads)
  is_lfs <- rep(FALSE, nrow(cfiles))
  if (any(has_local) && exists(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)) {
    lfs_sz <- tryCatch(
      get(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)(cfiles$location[has_local]),
      error = function(e) rep(NA_real_, sum(has_local))
    )
    is_lfs[has_local] <- !is.na(lfs_sz)
  }
  is_lfs_files <- rep(FALSE, nrow(files))
  if (any(has_local_files) && exists(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)) {
    lfs_sz_f <- tryCatch(
      get(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)(files$location[has_local_files]),
      error = function(e) rep(NA_real_, sum(has_local_files))
    )
    is_lfs_files[has_local_files] <- !is.na(lfs_sz_f)
  }

  is_tab <- .tdc_is_tabular_data(cfiles)
  # Match code_check's own checked language set (R, Python, SAS, SPSS, Stata,
  # Mplus, MATLAB; excluding JASP, jamovi, Julia, NetLogo, renv/, and vendored
  # third-party code folders) so unsupported languages never produce false
  # missing-code warnings.
  checked_langs <- c("R", "Python", "SAS", "SPSS", "Stata", "Mplus", "MATLAB")
  is_code <- if (nrow(cfiles) && exists("code_lang", envir = mc_ns, inherits = FALSE)) {
    lang <- get("code_lang", envir = mc_ns, inherits = FALSE)(cfiles$name)
    cand <- lang %in% checked_langs & !grepl("(^|/)renv/", cfiles$path, ignore.case = TRUE)
    if (any(cand) && exists(".is_others_code_path", envir = mc_ns, inherits = FALSE)) {
      others <- get(".is_others_code_path", envir = mc_ns, inherits = FALSE)(
        cfiles$path, is_code = cand, group = cfiles$repo_url
      )
      cand <- cand & !others
    }
    cand
  } else {
    cfiles$data_type %in% "code"
  }

  remote_arch_tbl <- .tdc_remote_archive_table(files)
  all_in_one <- isTRUE(pkg$remote) && nrow(remote_arch_tbl) == 1L && nrow(files) > 0L &&
    "archive_url" %in% names(files) && all(!is.na(files$archive_url) & nzchar(files$archive_url))

  dc_dl_failed <- if (!is.null(dc) && is.data.frame(dc[["download_failed"]])) dc[["download_failed"]] else NULL
  cc_dl_failed <- if (!is.null(cc) && is.data.frame(cc[["download_failed"]])) cc[["download_failed"]] else NULL
  dc_over <- if (!is.null(dc) && is.data.frame(dc[["download_oversize"]])) dc[["download_oversize"]] else NULL
  failed_names <- unique(c(if (!is.null(dc_dl_failed)) as.character(dc_dl_failed$file_name),
                           if (!is.null(cc_dl_failed)) as.character(cc_dl_failed$file_name),
                           as.character(attr(files, "aux_failed") %||% character(0))))
  oversize_names <- unique(c(if (!is.null(dc_over)) as.character(dc_over$file_name) else character(0),
                             as.character(attr(files, "aux_oversize") %||% character(0))))
  lfs_names <- unique(as.character(cfiles$path[is_lfs]))

  partial_repos <- if (!is.null(rc) && is.data.frame(rc[["partial_repos"]]) && nrow(rc[["partial_repos"]])) rc[["partial_repos"]] else NULL
  gated_repos <- if (!is.null(rc) && is.data.frame(rc[["gated_repos"]]) && nrow(rc[["gated_repos"]])) rc[["gated_repos"]] else NULL
  count_refused <- if (!is.null(dc) && is.data.frame(dc[["count_refused"]]) && nrow(dc[["count_refused"]])) dc[["count_refused"]] else NULL
  if (is.null(count_refused) && !is.null(cc) && is.data.frame(cc[["count_refused"]]) && nrow(cc[["count_refused"]])) {
    count_refused <- cc[["count_refused"]]
  }
  listing_incomplete <- !is.null(partial_repos) || !is.null(gated_repos) || !is.null(count_refused)

  extract_df_files <- function(x) {
    if (is.null(x)) return(character(0))
    if (is.data.frame(x)) {
      if (!nrow(x)) return(character(0))
      col <- if ("source_file" %in% names(x)) x$source_file
             else if ("file_name" %in% names(x)) x$file_name
             else x[[1]]
      out <- unique(as.character(col))
      return(out[!is.na(out) & nzchar(out)])
    }
    if (is.character(x)) {
      out <- unique(x)
      return(out[!is.na(out) & nzchar(out)])
    }
    character(0)
  }
  mem_stopped <- if (!is.null(dc)) extract_df_files(dc[["memory_stopped"]]) else character(0)
  prev_partial <- if (!is.null(dc)) extract_df_files(dc[["previews_partial"]]) else character(0)
  dc_failed <- !is.null(dc_error)
  unreadable_files <- unique(sub(":.*$", "", as.character(unreadable)))
  unreadable_files <- unreadable_files[!is.na(unreadable_files) & nzchar(unreadable_files)]

  tab_idx <- which(is_tab)
  needs_acq <- (mode == "remote") | is_arch_member
  if (dc_failed) {
    n_data_unfetched <- sum(is_tab & needs_acq & !has_local)
    n_data_lfs <- sum(is_tab & is_lfs)
    n_data_unreadable <- as.integer(sum(is_tab & (!needs_acq | has_local) & !is_lfs))
    n_data_not_acquired <- as.integer(n_data_unfetched + n_data_lfs)
    n_data_missing <- as.integer(length(tab_idx))
    silent_unread_files <- character(0)
  } else {
    unfetched_i <- needs_acq[tab_idx] & !has_local[tab_idx]
    lfs_i <- is_lfs[tab_idx]
    src_key_i <- rep(NA_character_, length(tab_idx))
    explicitly_non_tab_i <- rep(FALSE, length(tab_idx))
    dc_struct <- if (is.list(dc)) dc[["structure"]] else NULL
    if (length(tab_idx) && is.data.frame(dc_struct) && nrow(dc_struct)) {
      m_dc <- .tdc_match_file_rows(cfiles, dc_struct)
      dc_idx <- m_dc[tab_idx]
      ok_m <- !is.na(dc_idx)
      if (any(ok_m) && "source_file" %in% names(dc_struct)) {
        src_key_i[ok_m] <- as.character(dc_struct$source_file[dc_idx[ok_m]])
      }
      dc_docs <- dc[["doc_sheets"]]
      doc_sheet_keys <- if (is.data.frame(dc_docs) && "source_file" %in% names(dc_docs)) {
        unique(as.character(dc_docs$source_file))
      } else character(0)
      tu_false <- if ("tabular_usable" %in% names(dc_struct)) {
        v <- rep(FALSE, length(tab_idx))
        v[ok_m] <- dc_struct$tabular_usable[dc_idx[ok_m]] %in% FALSE
        v
      } else rep(FALSE, length(tab_idx))
      demoted_doc <- if ("data_type" %in% names(dc_struct)) {
        v <- rep(FALSE, length(tab_idx))
        v[ok_m] <- dc_struct$data_type[dc_idx[ok_m]] %in% "documentation"
        v
      } else rep(FALSE, length(tab_idx))
      explicitly_non_tab_i <- ok_m & (tu_false | demoted_doc | (!is.na(src_key_i) & src_key_i %in% doc_sheet_keys))
    }
    in_set <- function(s) {
      if (!length(s) || !length(tab_idx)) return(rep(FALSE, length(tab_idx)))
      (!is.na(src_key_i) & src_key_i %in% s) | cfiles$name[tab_idx] %in% s | cfiles$path[tab_idx] %in% s
    }
    mem_i <- in_set(mem_stopped)
    unr_i <- in_set(unreadable_files)
    dc_prev <- if (is.list(dc)) dc[["previews"]] else NULL
    dc_tbl <- if (is.list(dc)) dc[["table"]] else NULL
    has_prev <- is.list(dc_prev) && !is.data.frame(dc_prev)
    has_dc_inspect <- has_prev || is.data.frame(dc_tbl)
    preview_bases <- if (has_prev) {
      unique(sub(" \\[[^\\]]+\\]$", "", names(dc_prev)))
    } else character(0)
    table_bases <- if (is.data.frame(dc_tbl) && "source_file" %in% names(dc_tbl)) {
      unique(sub(" \\[[^\\]]+\\]$", "", as.character(dc_tbl$source_file)))
    } else character(0)
    inspected_keys <- unique(c(preview_bases, table_bases))
    inspected_i <- in_set(inspected_keys)
    silent_i <- !unfetched_i & !lfs_i & !explicitly_non_tab_i & !mem_i & !unr_i & has_dc_inspect & !inspected_i
    read_fail_i <- !unfetched_i & !lfs_i & !explicitly_non_tab_i & (unr_i | mem_i | silent_i)

    known_tab_keys <- unique(stats::na.omit(c(cfiles$name[tab_idx], cfiles$path[tab_idx], src_key_i)))
    extra_unr <- setdiff(unreadable_files, known_tab_keys)
    extra_mem <- setdiff(mem_stopped, c(known_tab_keys, unreadable_files))

    n_data_unfetched <- as.integer(sum(unfetched_i))
    n_data_lfs <- as.integer(sum(lfs_i))
    n_data_unreadable <- as.integer(sum(read_fail_i) + length(extra_unr) + length(extra_mem))
    n_data_not_acquired <- as.integer(n_data_unfetched + n_data_lfs + sum(!unfetched_i & !lfs_i & mem_i) + length(extra_mem))
    n_data_missing <- as.integer(sum(unfetched_i | lfs_i | read_fail_i) + length(extra_unr) + length(extra_mem))
    silent_unread_files <- unique(as.character(cfiles$path[tab_idx][silent_i]))
  }

  n_code_unfetched <- as.integer(sum(is_code & needs_acq & !has_local))
  n_code_missing <- as.integer(n_code_unfetched + sum(is_code & is_lfs))
  is_cb <- cfiles$doc_role %in% "codebook"
  n_codebook_missing <- as.integer(sum(is_cb & ((needs_acq & !has_local) | is_lfs)))
  is_readme <- cfiles$doc_role %in% "readme" | grepl("^read[ _.-]?me(\\.|$)", cfiles$name, ignore.case = TRUE)
  n_readme_missing <- as.integer(sum(is_readme & ((needs_acq & !has_local) | is_lfs)))

  sz_info <- .tdc_size_info(files)

  list(
    mode = mode,
    url = pkg$url,
    dc_failed = dc_failed,
    n_listed = nrow(files),
    n_downloaded = sum(has_local_files & !is_lfs_files),
    n_data_listed = sum(is_tab),
    n_data_downloaded = sum(is_tab & has_local & !is_lfs),
    n_data_unfetched = as.integer(n_data_unfetched),
    n_data_unreadable = as.integer(n_data_unreadable),
    n_data_not_acquired = as.integer(n_data_not_acquired),
    n_data_missing = as.integer(n_data_missing),
    n_data_lfs = as.integer(n_data_lfs),
    silent_unread_files = silent_unread_files,
    lfs_files = lfs_names[!is.na(lfs_names) & nzchar(lfs_names)],
    memory_stopped = mem_stopped,
    previews_partial = prev_partial,
    n_code_listed = sum(is_code),
    n_code_downloaded = sum(is_code & has_local & !is_lfs),
    n_code_missing = n_code_missing,
    n_codebook_missing = as.integer(n_codebook_missing),
    n_readme_missing = as.integer(n_readme_missing),
    failed = failed_names[!is.na(failed_names) & nzchar(failed_names)],
    oversize = oversize_names[!is.na(oversize_names) & nzchar(oversize_names)],
    partial_repos = partial_repos,
    gated_repos = gated_repos,
    count_refused = count_refused,
    listing_incomplete = listing_incomplete,
    opaque_archives = opaque_archives,
    remote_archives = remote_arch_tbl$name,
    remote_archive_table = remote_arch_tbl,
    all_in_one_archive = all_in_one,
    total_bytes = sz_info$bytes,
    has_unknown_size = sz_info$unknown,
    n_unknown_size = sz_info$n_unknown,
    unpacked_unknown_bytes = sz_info$unpacked_unknown_bytes
  )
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
