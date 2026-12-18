# Section 2 of the RDLC document: file checks (SPECIFICATION.md, section 2).
#
# 1. Non-preferred and proprietary formats: each file's extension against
#    TU/e's table of preferred formats (data/formats.json), files inside zips
#    too; for PDF, MATLAB, SVG and HTML files also what is inside them.

# -- files inside zips --------------------------------------------------------

# The files inside the package's local zips, as rows like `files`: path
# "<zip path>/<member>", name, ext, data_type, doc_role, size, location NA,
# plus `zip` (the zip's local path) and `member` (the name inside it). Folders,
# junk files, and unsafe traversal paths inside are left out.
.tdc_zip_members <- function(files, extra_zips = NULL) {
  none <- data.frame(path = character(0), name = character(0), ext = character(0),
                     data_type = character(0), doc_role = character(0), size = numeric(0),
                     location = character(0), repo_url = character(0),
                     zip = character(0), member = character(0), container = character(0))
  attr(none, "listed_zips") <- character(0)
  attr(none, "unreadable_zips") <- character(0)
  zips <- files[files$ext == "zip" & .tdc_has_local(files$location), intersect(c("path", "location", "repo_url"), names(files)), drop = FALSE]
  if (!"repo_url" %in% names(zips)) zips$repo_url <- rep(NA_character_, nrow(zips))
  if (is.data.frame(extra_zips) && nrow(extra_zips) && all(c("path", "location") %in% names(extra_zips))) {
    ez <- extra_zips[.tdc_has_local(extra_zips$location), intersect(c("path", "location", "repo_url"), names(extra_zips)), drop = FALSE]
    if (!"repo_url" %in% names(ez)) ez$repo_url <- rep(NA_character_, nrow(ez))
    if (nrow(ez)) zips <- rbind(zips, ez[, c("path", "location", "repo_url"), drop = FALSE])
  }
  if (nrow(zips)) {
    zkey <- paste(ifelse(is.na(zips$repo_url), "", zips$repo_url), zips$path, sep = "\r")
    zips <- zips[!duplicated(zkey), , drop = FALSE]
  }
  if (!nrow(zips)) return(none)
  mc_ns <- asNamespace("metacheck")
  is_rd_fn <- if (exists(".is_readme_name", envir = mc_ns, inherits = FALSE)) {
    get(".is_readme_name", envir = mc_ns, inherits = FALSE)
  } else {
    function(x) grepl("read[ _-]?me", x, ignore.case = TRUE) |
      grepl("(^|[^A-Za-z])read\\.me([^A-Za-z]|$)", x, ignore.case = TRUE, perl = TRUE)
  }
  has_cls <- exists("data_classify_files", envir = mc_ns, inherits = FALSE)
  has_role <- exists(".data_doc_role", envir = mc_ns, inherits = FALSE)
  listed_zips <- character(0)
  unreadable_zips <- character(0)
  rows <- lapply(seq_len(nrow(zips)), function(i) {
    warns <- character(0)
    lst <- tryCatch(
      withCallingHandlers(
        utils::unzip(zips$location[[i]], list = TRUE),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )
    if (is.null(lst) || !is.data.frame(lst) || length(warns)) {
      unreadable_zips <<- c(unreadable_zips, zips$path[[i]])
      return(NULL)
    }
    listed_zips <<- c(listed_zips, zips$path[[i]])
    if (!nrow(lst)) return(NULL)
    keep <- !grepl("/$", lst$Name) &
      !metacheck:::.is_useless_file(lst$Name) & !grepl("(^|/)__MACOSX/", lst$Name) &
      !grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", lst$Name) & !grepl("^([/\\\\]|[A-Za-z]:)", lst$Name)
    if (!any(keep)) return(NULL)
    m <- lst$Name[keep]
    sz <- if ("Length" %in% names(lst)) suppressWarnings(as.numeric(lst$Length[keep])) else rep(NA_real_, length(m))
    p <- paste0(zips$path[[i]], "/", m)
    nm <- basename(m)
    dt <- if (has_cls) {
      tryCatch(get("data_classify_files", envir = mc_ns, inherits = FALSE)(nm, p),
               error = function(e) rep(NA_character_, length(nm)))
    } else rep(NA_character_, length(nm))
    dr <- if (has_role) {
      tryCatch(get(".data_doc_role", envir = mc_ns, inherits = FALSE)(nm, dt),
               error = function(e) rep(NA_character_, length(nm)))
    } else rep(NA_character_, length(nm))
    is_rd <- (dr %in% "readme" | is_rd_fn(nm) | grepl("^lees[ _.-]?mij(?:\\.|$)", nm, ignore.case = TRUE, perl = TRUE))
    dr[is_rd & !(sz %in% 0)] <- "readme"
    dr[is_rd & (sz %in% 0)] <- NA_character_
    data.frame(path = p, name = nm,
               ext = tolower(tools::file_ext(m)), data_type = as.character(dt),
               doc_role = as.character(dr), size = sz,
               location = rep(NA_character_, length(m)),
               repo_url = rep(as.character(zips$repo_url[[i]]), length(m)),
               zip = rep(zips$location[[i]], length(m)), member = m,
               container = rep(zips$path[[i]], length(m)))
  })
  rows <- Filter(Negate(is.null), rows)
  res <- if (!length(rows)) none else do.call(rbind, rows)
  attr(res, "listed_zips") <- unique(listed_zips)
  attr(res, "unreadable_zips") <- unique(unreadable_zips)
  res
}

# Archive containers whose contents could not be listed completely (unexpanded
# non-zip or remote archives, unreadable local zips, local archives gated from
# upstream extraction due to budget/nesting/unbounded format, or remote archives
# expanded only through data_check's filtered extractor without a full zip listing).
.tdc_opaque_archives <- function(listed_files, files, members, gated_archives = character(0)) {
  listed_zips <- attr(members, "listed_zips") %||% character(0)
  unreadable_zips <- attr(members, "unreadable_zips") %||% character(0)
  partial_exp <- attr(files, "partially_expanded_archives") %||% character(0)
  still_opaque <- if (nrow(files)) {
    is_op <- files$ext %in% .tdc_archive_exts & (is.na(files$archive_url) | !nzchar(files$archive_url))
    files$path[is_op]
  } else character(0)
  out <- unique(c(setdiff(still_opaque, listed_zips),
                  unreadable_zips,
                  as.character(gated_archives),
                  setdiff(partial_exp, listed_zips)))
  out[!is.na(out) & nzchar(out)]
}

# Shared cumulative extraction budget for local zip member reads, tracking all
# temporary extraction directories for deterministic cleanup on exit.
.tdc_extract_budget <- function(max_bytes = 1e8) {
  e <- new.env(parent = emptyenv())
  e$remaining <- as.numeric(max_bytes)
  e$dirs <- character(0)
  e
}

.tdc_cleanup_budget <- function(budget) {
  if (is.environment(budget) && length(budget$dirs)) {
    for (d in unique(budget$dirs)) {
      if (!is.na(d) && nzchar(d) && dir.exists(d)) unlink(d, recursive = TRUE)
    }
    budget$dirs <- character(0)
  }
  invisible(NULL)
}

# Pre-flight gating of local archives before calling metacheck's data_check()
# (whose local archive expansion runs with max_total = Inf across up to 3
# nested levels and expands .tar/.gz/.bz2/.xz even when peek_zips = FALSE).
# Returns list(rc, gated):
#   - Single-level local .zip archives whose listing succeeds cleanly, contain
#     no nested archive entries, have finite non-negative member lengths, and
#     fit within the shared `max_total_bytes` aggregate cap are allowed through.
#   - Any local .zip failing those checks (corrupt, unresolved sizes, nested
#     archive-in-archive, or exceeding aggregate budget) and any non-zip local
#     archive (.tar, .tar.gz, .tgz, .gz, .bz2, .xz, .7z, .rar) whose unpacked
#     size cannot be verified before decompression has its file_location/file_url
#     cleared in `rc$table` so data_check never extracts it, and is reported in
#     `gated` so downstream coverage accounting marks its contents unknown.
.tdc_gate_local_archives <- function(rc, files, max_total_bytes = 5e8) {
  if (!is.data.frame(files) || !nrow(files)) return(list(rc = rc, gated = character(0)))
  arch_idx <- which(files$ext %in% .tdc_archive_exts & .tdc_has_local(files$location))
  if (!length(arch_idx)) return(list(rc = rc, gated = character(0)))
  total <- 0
  gated_idx <- integer(0)
  for (i in arch_idx) {
    if (!identical(files$ext[[i]], "zip")) {
      gated_idx <- c(gated_idx, i)
      next
    }
    warns <- character(0)
    lst <- tryCatch(
      withCallingHandlers(
        utils::unzip(files$location[[i]], list = TRUE),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )
    if (is.null(lst) || !is.data.frame(lst) || length(warns)) {
      gated_idx <- c(gated_idx, i)
      next
    }
    if (!nrow(lst)) next
    non_dir <- !grepl("/$", lst$Name)
    if (!any(non_dir)) next
    inner_exts <- tolower(tools::file_ext(lst$Name[non_dir]))
    if (any(inner_exts %in% .tdc_archive_exts)) {
      gated_idx <- c(gated_idx, i)
      next
    }
    if (!"Length" %in% names(lst)) {
      gated_idx <- c(gated_idx, i)
      next
    }
    lens <- suppressWarnings(as.numeric(lst$Length[non_dir]))
    if (any(is.na(lens) | !is.finite(lens) | lens < 0)) {
      gated_idx <- c(gated_idx, i)
      next
    }
    arch_sum <- sum(lens)
    if (total + arch_sum > max_total_bytes) {
      gated_idx <- c(gated_idx, i)
      next
    }
    total <- total + arch_sum
  }
  gated_paths <- unique(as.character(files$path[gated_idx]))
  rc_out <- rc
  if (length(gated_idx) && is.list(rc_out) && is.data.frame(rc_out$table) && nrow(rc_out$table)) {
    tbl <- rc_out$table
    h <- .tdc_match_file_rows(files[gated_idx, , drop = FALSE], tbl)
    hit <- unique(h[!is.na(h)])
    if (length(hit)) {
      if ("file_location" %in% names(tbl)) tbl$file_location[hit] <- NA_character_
      if ("file_url" %in% names(tbl)) tbl$file_url[hit] <- NA_character_
    }
    rc_out$table <- tbl
  }
  list(rc = rc_out, gated = gated_paths[!is.na(gated_paths) & nzchar(gated_paths)])
}

# TRUE when all local archives in `files` pass the single-level aggregate budget
# check without gating (no nested archive-in-archive, no unbounded non-zip
# archives, and total uncompressed zip bytes <= `max_total_bytes`).
.tdc_local_archives_within_budget <- function(files, max_total_bytes = 5e8) {
  length(.tdc_gate_local_archives(NULL, files, max_total_bytes = max_total_bytes)$gated) == 0L
}

# A local copy of a file to look inside: its own location, or a zip member
# unpacked into a unique temporary folder (refusing escaping paths, unresolved
# NA member sizes, members larger than `max_bytes`, or exceeding the shared
# cumulative `budget`). NULL when unavailable or over the cap.
.tdc_local_copy <- function(f, max_bytes = 5e7, budget = NULL) {
  if (!is.na(f$location) && nzchar(f$location) && file.exists(f$location)) return(f$location)
  if (is.null(f$zip) || is.na(f$zip) || !file.exists(f$zip)) return(NULL)
  if (grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", f$member) || grepl("^([/\\\\]|[A-Za-z]:)", f$member)) return(NULL)
  sz <- if ("size" %in% names(f)) suppressWarnings(as.numeric(f$size[[1]])) else NA_real_
  if (is.na(sz)) {
    warns <- character(0)
    lst <- tryCatch(
      withCallingHandlers(
        utils::unzip(f$zip, list = TRUE),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )
    if (length(warns) || !is.data.frame(lst) || !"Length" %in% names(lst)) return(NULL)
    hit <- match(f$member, lst$Name)
    if (!is.na(hit)) sz <- suppressWarnings(as.numeric(lst$Length[[hit]]))
  }
  if (is.na(sz) || !is.finite(sz) || sz < 0 || sz > max_bytes) return(NULL)
  if (is.environment(budget) && sz > budget$remaining) return(NULL)
  dest <- tempfile("tdc_zipm_")
  if (!dir.create(dest, recursive = TRUE, showWarnings = FALSE)) return(NULL)
  warns <- character(0)
  out <- tryCatch(
    withCallingHandlers(
      utils::unzip(f$zip, files = f$member, exdir = dest, junkpaths = FALSE),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) character(0)
  )
  if (length(warns) || !length(out) || !file.exists(out[[1]]) || dir.exists(out[[1]])) {
    unlink(dest, recursive = TRUE)
    return(NULL)
  }
  lnk <- Sys.readlink(out[[1]])
  if (!is.na(lnk) && nzchar(lnk)) {
    unlink(dest, recursive = TRUE)
    return(NULL)
  }
  actual_sz <- suppressWarnings(as.numeric(file.info(out[[1]])$size))
  if (is.na(actual_sz) || !is.finite(actual_sz) || actual_sz > max_bytes ||
      (is.environment(budget) && actual_sz > budget$remaining)) {
    unlink(dest, recursive = TRUE)
    return(NULL)
  }
  if (is.environment(budget)) {
    budget$remaining <- budget$remaining - max(sz, actual_sz)
    budget$dirs <- c(budget$dirs, dest)
  }
  out[[1]]
}

# -- what is inside a file ----------------------------------------------------

# The bytes of a file: all of it up to `max_bytes`, else its first and last
# `max_bytes / 2` bytes.
.tdc_bytes <- function(path, max_bytes = 5e7) {
  size <- file.size(path)
  con <- file(path, "rb")
  on.exit(close(con))
  if (is.na(size) || size <= max_bytes) return(readBin(con, "raw", n = max(size, 0, na.rm = TRUE)))
  head <- readBin(con, "raw", n = max_bytes / 2)
  seek(con, size - max_bytes / 2)
  c(head, readBin(con, "raw", n = max_bytes / 2))
}

# Whether a file meets the requirement `req` of its format (formats.json):
# TRUE, FALSE, or NA when it could not be checked.
#   pdfa                 a PDF with a PDF/A identification in its metadata
#                        (pdfaid:part, which PDF/A requires uncompressed)
#   mat-v7.3             a MATLAB file whose header says version 7.3
#   svg-no-script        an SVG without scripts (<script, javascript:, onload=, ...)
#   html-self-contained  an HTML file that links to or loads no file online
#                        (href or src pointing to http(s)://)
.tdc_requirement_met <- function(req, path) {
  if (is.null(path)) return(NA)
  bytes <- tryCatch(.tdc_bytes(path), error = function(e) NULL)
  if (is.null(bytes)) return(NA)
  if (req == "pdfa") return(length(grepRaw("pdfaid:part", bytes, fixed = TRUE)) > 0)
  if (req == "mat-v7.3") {
    header <- rawToChar(bytes[seq_len(min(length(bytes), 116))][bytes[seq_len(min(length(bytes), 116))] != as.raw(0)])
    return(grepl("^MATLAB 7\\.3 MAT-file", header))
  }
  text <- rawToChar(bytes[bytes != as.raw(0)])
  Encoding(text) <- "UTF-8"
  text <- iconv(text, "UTF-8", "UTF-8", sub = "")
  if (req == "svg-no-script") {
    return(!grepl("<script|javascript:|\\son[a-z]+\\s*=", text, ignore.case = TRUE, perl = TRUE))
  }
  if (req == "html-self-contained") {
    return(!grepl("(?:href|src)\\s*=\\s*[\"']?\\s*https?://", text, ignore.case = TRUE, perl = TRUE))
  }
  NA
}

# -- 2.1 formats --------------------------------------------------------------

# Archives: their files are checked instead (zip), and a package should hold
# no archives at all (the zipped-package check).
.tdc_archive_exts <- c("zip", "tar", "gz", "tgz", "bz2", "tbz", "tbz2", "xz", "txz", "7z", "rar")

# One row per file with an extension (files inside zips too): its result and
# what to do, from TU/e's table. Files without an extension and archives are
# skipped.
.tdc_format_findings <- function(files, members, rules, budget = NULL) {
  own_budget <- is.null(budget)
  if (own_budget) {
    budget <- .tdc_extract_budget(1e8)
    on.exit(.tdc_cleanup_budget(budget), add = TRUE)
  }
  cols <- c("path", "name", "ext", "data_type", "location")
  keep_a <- nzchar(files$ext) & !files$ext %in% .tdc_archive_exts
  all <- files[keep_a, cols, drop = FALSE]
  all$repo_url <- if ("repo_url" %in% names(files)) as.character(files$repo_url[keep_a]) else rep(NA_character_, nrow(all))
  all$size <- if ("size" %in% names(files)) files$size[keep_a] else rep(NA_real_, nrow(all))
  all$zip <- rep(NA_character_, nrow(all))
  all$member <- rep(NA_character_, nrow(all))
  if (nrow(members)) {
    keep_m <- nzchar(members$ext) & !members$ext %in% .tdc_archive_exts
    m_sub <- members[keep_m, c(cols, "zip", "member"), drop = FALSE]
    m_sub$repo_url <- if ("repo_url" %in% names(members)) as.character(members$repo_url[keep_m]) else rep(NA_character_, nrow(m_sub))
    m_sub$size <- if ("size" %in% names(members)) members$size[keep_m] else rep(NA_real_, nrow(m_sub))
    if (nrow(m_sub)) {
      # Attach zip/member onto already-present expanded rows missing a local copy,
      # matching on (repo_url, path) when repo_url is known on both sides so
      # same-path files across distinct repositories never collide.
      if (nrow(all)) {
        dup <- .tdc_match_file_rows(m_sub, all)
        has_dup <- !is.na(dup)
        if (any(has_dup)) {
          idx_a <- dup[has_dup]
          idx_m <- which(has_dup)
          need_zip <- !.tdc_has_local(all$location[idx_a])
          if (any(need_zip)) {
            all$zip[idx_a[need_zip]] <- m_sub$zip[idx_m[need_zip]]
            all$member[idx_a[need_zip]] <- m_sub$member[idx_m[need_zip]]
            if ("size" %in% names(all)) {
              na_s <- is.na(all$size[idx_a[need_zip]])
              all$size[idx_a[need_zip]][na_s] <- m_sub$size[idx_m[need_zip]][na_s]
            }
          }
        }
        m_sub <- m_sub[!has_dup, , drop = FALSE]
      }
      if (nrow(m_sub)) all <- rbind(all, m_sub[, names(all), drop = FALSE])
    }
  }
  if (!nrow(all)) {
    return(data.frame(path = character(0), ext = character(0), label = character(0),
                      status = character(0), todo = character(0)))
  }
  rows <- lapply(seq_len(nrow(all)), function(i) {
    f <- all[i, ]
    fmt <- rules$formats[[f$ext]]
    if (is.null(fmt)) {
      if (f$ext %in% rules$open_formats || f$data_type %in% "code") {
        return(c("Open format (code or plain text)", "pass", ""))
      }
      return(c("Not on TU/e's list", .tdc_sev(rules, "format-not-listed"),
               "Check that this is an open, well-documented format; if not, convert it to one of TU/e's preferred formats."))
    }
    if (fmt$level == "non-preferred") {
      return(c(fmt$label, .tdc_sev(rules, "format-not-preferred"),
               sprintf("Convert to %s.", fmt$alternative)))
    }
    if (is.null(fmt$requires)) return(c(fmt$label, "pass", ""))
    met <- .tdc_requirement_met(fmt$requires, .tdc_local_copy(f, budget = budget))
    if (is.na(met)) return(c(fmt$label, "manual", "Not checked inside: the file was not downloaded, or is too large to be unpacked here. Check it locally."))
    if (met) return(c(fmt$label, "pass", ""))
    c(fmt$unmet_label, .tdc_sev(rules, "format-requirement-unmet"), sprintf("Save it as %s.", fmt$alternative))
  })
  m <- do.call(rbind, rows)
  data.frame(path = all$path, ext = all$ext, label = m[, 1], status = m[, 2], todo = m[, 3])
}

# The checklist row and the report table (one row per extension and result:
# Extension | Files | Result | What to do, with the first 3 file names).
.tdc_check_formats <- function(files, members, rules, listing_incomplete = FALSE,
                               opaque_archives = character(0), budget = NULL) {
  fnd <- .tdc_format_findings(files, members, rules, budget = budget)
  title <- "File formats"
  opaque_archives <- unique(opaque_archives[!is.na(opaque_archives) & nzchar(opaque_archives)])
  incomplete_cov <- isTRUE(listing_incomplete) || length(opaque_archives) > 0L
  cov_notes <- c(
    if (length(opaque_archives)) sprintf("Contents of %d archive%s could not be listed completely: %s.",
                                         length(opaque_archives), if (length(opaque_archives) == 1L) "" else "s",
                                         .tdc_list(.tdc_inline_code(opaque_archives), 5)),
    if (isTRUE(listing_incomplete)) "The repository listing is incomplete, so other files may exist."
  )
  if (!nrow(fnd)) {
    if (incomplete_cov) {
      return(list(item = .tdc_item("formats", "2", title, "manual",
                                   c("No files with an extension were listed outside uninspected archives.", cov_notes),
                                   "Check the full unpacked package locally against TU/e's preferred formats."),
                  table = NULL, findings = fnd))
    }
    return(list(item = .tdc_item("formats", "2", title, "na", "The package has no files with an extension."),
                table = NULL, findings = fnd))
  }
  key <- paste(fnd$ext, fnd$label, fnd$status)
  groups <- split(fnd, factor(key, unique(key)))
  tbl <- do.call(rbind, lapply(groups, function(g) {
    data.frame(Extension = paste0(".", g$ext[[1]]), Format = g$label[[1]],
               Files = sprintf("%s: %s", format(nrow(g), big.mark = ","),
                               .tdc_list(.tdc_inline_code(g$path), 3)),
               Result = .tdc_result_words[[g$status[[1]]]], status = g$status[[1]],
               `What to do` = g$todo[[1]], check.names = FALSE)
  }))
  tbl <- tbl[order(match(tbl$status, .tdc_status_levels), tbl$Extension), , drop = FALSE]
  rownames(tbl) <- NULL
  n <- table(factor(fnd$status, .tdc_status_levels))
  n_ext <- length(unique(fnd$ext))
  in_zip <- if (nrow(members)) sprintf(" (%s inside zips)", format(nrow(members), big.mark = ",")) else ""
  # per result: "9 `.npy`, 6 `.pdf`"; and what to do, per advice: "`.npy`, `.npz`: Convert ..."
  by_ext_sub <- function(f) {
    k <- table(factor(f$ext, unique(f$ext)))
    paste(sprintf("%s %s", format(as.integer(k), big.mark = ",", trim = TRUE),
                  .tdc_inline_code(paste0(".", names(k)))), collapse = ", ")
  }
  flagged <- tbl[tbl$status %in% c("warn", "manual") & nzchar(tbl$`What to do`), , drop = FALSE]
  advice <- split(flagged$Extension, factor(flagged$`What to do`, unique(flagged$`What to do`)))
  todo <- sprintf("%s: %s", vapply(advice, function(e) paste(.tdc_inline_code(unique(e)), collapse = ", "), character(1)), names(advice))
  f_warn <- fnd[fnd$status == "warn", , drop = FALSE]
  f_unlisted <- fnd[fnd$status == "manual" & fnd$label == "Not on TU/e's list", , drop = FALSE]
  f_uninspected <- fnd[fnd$status == "manual" & fnd$label != "Not on TU/e's list", , drop = FALSE]
  status <- .tdc_worst(fnd$status)
  if (status == "pass" && incomplete_cov) {
    status <- "manual"
    todo <- c(todo, "Check the remaining files locally against TU/e's preferred formats.")
  }
  if (length(todo) > 1) todo <- paste0("- ", todo)
  found <- c(sprintf("%s files%s in %d formats were checked against TU/e's preferred formats.",
                     format(nrow(fnd), big.mark = ","), in_zip, n_ext),
             if (nrow(f_warn)) sprintf("- %s in a format to improve: %s.", format(nrow(f_warn), big.mark = ","), by_ext_sub(f_warn)),
             if (nrow(f_unlisted)) sprintf("- %s in a format not on TU/e's list, to decide by hand: %s.", format(nrow(f_unlisted), big.mark = ","), by_ext_sub(f_unlisted)),
             if (nrow(f_uninspected)) sprintf("- %s could not be inspected inside (not downloaded, or too large to be unpacked here), to decide by hand: %s.", format(nrow(f_uninspected), big.mark = ","), by_ext_sub(f_uninspected)),
             if (!nrow(f_warn) && !nrow(f_unlisted) && !nrow(f_uninspected) && !incomplete_cov) "All are in preferred or open formats.",
             if (!nrow(f_warn) && !nrow(f_unlisted) && !nrow(f_uninspected) && incomplete_cov) "All listed files are in preferred or open formats, but not all package files could be checked.",
             cov_notes)
  list(item = .tdc_item("formats", "2", title, status, found, todo),
       table = tbl[, setdiff(names(tbl), "status")], findings = fnd)
}

# -- 2.2 forbidden and special characters, spaces -------------------------------

# The characters TU/e's guidelines say not to use in a name ("Do not use").
.tdc_forbidden_re <- "[~!@#$%^&*:?]"

# Every file and folder name of the package: path, kind ("file"/"folder"),
# name. Folder paths end in "/".
.tdc_names <- function(files, folders) {
  # paste0() gives "/" for no folders at all, hence the if
  data.frame(path = c(if (length(folders)) paste0(folders, "/"), files$path),
             kind = c(rep("folder", length(folders)), rep("file", nrow(files))),
             name = c(basename(folders), basename(files$path)))
}

# The rules of metacheck's naming check that one name breaks ("spaces",
# "special-characters", "diacritics"). metacheck replaced
# .file_naming_check_one() by .file_naming_check_names(), which checks many
# names at once with the same rules, on 5 December 2026 (version 0.5.2); the
# older one is used with an older metacheck. `ns`: where to find them (a
# test gives the older one only).
.tdc_naming_rules <- function(name, ns = asNamespace("metacheck")) {
  if (exists(".file_naming_check_names", envir = ns, inherits = FALSE)) {
    get(".file_naming_check_names", envir = ns)(name)$rule
  } else {
    get(".file_naming_check_one", envir = ns)(name)$rule
  }
}

# A space or a forbidden character fails; any other character metacheck's
# naming check flags (outside letters, digits, "_", "-" and "."; accented
# letters among them) is a warn.
.tdc_check_name_characters <- function(files, folders, rules, listing_incomplete = FALSE) {
  nm <- .tdc_names(files, folders)
  title <- "No spaces or special characters in names"
  rows <- lapply(seq_len(nrow(nm)), function(i) {
    name <- nm$name[[i]]
    flagged <- .tdc_naming_rules(name)
    if (!length(flagged)) return(NULL)
    chars <- unique(strsplit(gsub("[A-Za-z0-9._ -]", "", name), "")[[1]])
    forbidden <- chars[grepl(.tdc_forbidden_re, chars)]
    other <- setdiff(chars, forbidden)
    problems <- c(if ("spaces" %in% flagged) "a space",
                  if (length(forbidden)) sprintf("forbidden character%s %s", if (length(forbidden) > 1) "s" else "",
                                                 paste(.tdc_inline_code(forbidden), collapse = " ")),
                  if (length(other)) sprintf("other special character%s %s", if (length(other) > 1) "s" else "",
                                             paste(.tdc_inline_code(other), collapse = " ")))
    status <- .tdc_worst(c(if ("spaces" %in% flagged) .tdc_sev(rules, "name-spaces"),
                           if (length(forbidden)) .tdc_sev(rules, "name-special-characters"),
                           if (length(other)) .tdc_sev(rules, "name-other-characters")))
    data.frame(path = nm$path[[i]], problem = paste(problems, collapse = "; "), status = status)
  })
  fnd <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(fnd)) {
    if (isTRUE(listing_incomplete)) {
      return(list(item = .tdc_item("name_characters", "2", title, "manual",
                                   sprintf("None of the %s listed file and folder names has a space or a special character, but the repository listing is incomplete.",
                                           format(nrow(nm), big.mark = ",")),
                                   "Check the full repository locally for spaces or special characters in names."),
                  table = NULL, findings = fnd))
    }
    return(list(item = .tdc_item("name_characters", "2", title, "pass",
                                 sprintf("None of the %s file and folder names has a space or a special character.",
                                         format(nrow(nm), big.mark = ","))),
                table = NULL, findings = fnd))
  }
  n_fail <- sum(fnd$status == "fail")
  n_warn <- sum(fnd$status == "warn")
  found <- c(if (n_fail) sprintf("%s name%s with a space or a character TU/e says not to use (~ ! @ # $ %% ^ & * : ?).",
                                 format(n_fail, big.mark = ","), if (n_fail == 1) "" else "s"),
             if (n_warn) sprintf("%s name%s with another special character (such as an accented letter or a bracket).",
                                 format(n_warn, big.mark = ","), if (n_warn == 1) "" else "s"))
  todo <- "Use only letters, digits, underscores and dashes, for example `raw_data` instead of `Raw data`."
  tbl <- data.frame(Name = .tdc_inline_code(fnd$path), Problem = fnd$problem,
                    Result = unname(.tdc_result_words[fnd$status]))
  list(item = .tdc_item("name_characters", "2", title, .tdc_worst(fnd$status), found, todo),
       table = tbl, findings = fnd)
}

# -- 2.3 naming conventions -----------------------------------------------------

# Dates in a name that are not written as YYYY-MM-DD, and the date
# placeholders of templates (YYYYMMDD, DD-MM-YYYY).
.tdc_date_patterns <- c(
  "YYYYMMDD" = "(?<![0-9])(?:19|20)[0-9]{2}(?:0[1-9]|1[0-2])(?:0[1-9]|[12][0-9]|3[01])(?![0-9])",
  "YYYY_MM_DD or YYYY.MM.DD" = "(?<![0-9])(?:19|20)[0-9]{2}[_.](?:0[1-9]|1[0-2])[_.](?:0[1-9]|[12][0-9]|3[01])(?![0-9])",
  "DD-MM-YYYY" = "(?<![0-9])(?:0[1-9]|[12][0-9]|3[01])[-_.](?:0[1-9]|1[0-2])[-_.](?:19|20)[0-9]{2}(?![0-9])",
  "placeholder" = "(?<![A-Za-z])(?:YYYYMMDD|DDMMYYYY|MMDDYYYY|YYYY_MM_DD|DD-MM-YYYY|MM-DD-YYYY)(?![A-Za-z])")

# The naming styles a name uses: snake_case ("_"), kebab-case ("-") and
# camelCase/PascalCase (a capital after a small letter). A leading number
# ("01_"), leading and trailing underscores ("__init__") and dates (in any
# format; a date not written as YYYY-MM-DD is reported on its own) do not
# count.
.tdc_name_styles <- function(name) {
  stem <- tools::file_path_sans_ext(name)
  for (p in c("(?:19|20)[0-9]{2}-[0-9]{2}-[0-9]{2}", .tdc_date_patterns[names(.tdc_date_patterns) != "placeholder"])) {
    stem <- gsub(p, "", stem, perl = TRUE)
  }
  stem <- sub("^[0-9]+[ _.-]+", "", stem)
  stem <- gsub("^_+|_+$", "", stem)
  c(if (grepl("_", stem, fixed = TRUE)) "snake_case",
    if (grepl("-", stem, fixed = TRUE)) "kebab-case",
    if (grepl("[a-z][A-Z]", stem)) "camelCase/PascalCase")
}

# Dates not as YYYY-MM-DD (file and folder names), numbered files without
# leading zeros (metacheck's padding check), and folders whose names mix
# naming styles: each a warn.
.tdc_check_name_conventions <- function(files, folders, rules, listing_incomplete = FALSE) {
  nm <- .tdc_names(files, folders)
  title <- "Naming conventions (dates, numbering, one style per folder)"
  # dates
  date_problem <- vapply(nm$name, function(n) {
    for (k in names(.tdc_date_patterns)) {
      m <- regmatches(n, regexpr(.tdc_date_patterns[[k]], n, perl = TRUE))
      if (length(m)) {
        return(if (k == "placeholder") sprintf("date placeholder %s; write YYYY-MM-DD", .tdc_inline_code(m))
               else sprintf("date %s written as %s; write YYYY-MM-DD", .tdc_inline_code(m), k))
      }
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
  has_date <- !is.na(date_problem)
  dates <- data.frame(path = nm$path[has_date], problem = date_problem[has_date],
                      status = rep(.tdc_sev(rules, "name-date-format"), sum(has_date)))
  # zero padding (metacheck)
  pad <- metacheck:::.file_naming_check_padding(files$path)
  pad <- data.frame(path = pad$file_name, problem = pad$detail,
                    status = rep(.tdc_sev(rules, "name-zero-padding"), nrow(pad)))
  # styles per folder
  bare <- sub("/$", "", nm$path)
  parent <- ifelse(grepl("/", bare), dirname(bare), "")
  styles <- lapply(nm$name, .tdc_name_styles)
  mixed <- do.call(rbind, lapply(split(seq_len(nrow(nm)), factor(parent, unique(parent))), function(idx) {
    used <- unique(unlist(styles[idx]))
    if (length(used) < 2) return(NULL)
    examples <- unique(vapply(used, function(s) {
      nm$name[idx][vapply(styles[idx], function(x) s %in% x, logical(1))][[1]]
    }, character(1)))
    problem <- if (length(examples) == 1) {
      sprintf("%s mixes %s", .tdc_inline_code(examples), paste(used, collapse = " and "))
    } else {
      sprintf("names mix %s (for example %s)", paste(used, collapse = ", "),
              paste(.tdc_inline_code(examples), collapse = ", "))
    }
    data.frame(path = if (nzchar(parent[idx[[1]]])) paste0(parent[idx[[1]]], "/") else "(top of the package)",
               problem = problem, status = .tdc_sev(rules, "name-style-mixed"))
  }))
  if (!is.null(mixed)) rownames(mixed) <- NULL
  fnd <- rbind(dates, pad, mixed)
  if (is.null(fnd) || !nrow(fnd)) {
    if (isTRUE(listing_incomplete)) {
      return(list(item = .tdc_item("name_conventions", "2", title, "manual",
                                   "All listed names follow the naming conventions, but the repository listing is incomplete.",
                                   "Check the full repository locally for naming conventions."),
                  table = NULL, findings = fnd))
    }
    return(list(item = .tdc_item("name_conventions", "2", title, "pass",
                                 "Dates are written as YYYY-MM-DD, numbered files have leading zeros, and each folder uses one naming style."),
                table = NULL, findings = fnd))
  }
  n_mixed <- if (is.null(mixed)) 0 else nrow(mixed)
  found <- c(if (nrow(dates)) sprintf("%s name%s with a date not written as YYYY-MM-DD.", format(nrow(dates), big.mark = ","), if (nrow(dates) == 1) "" else "s"),
             if (nrow(pad)) sprintf("%s numbered file%s without leading zeros (so they do not sort in order).", format(nrow(pad), big.mark = ","), if (nrow(pad) == 1) "" else "s"),
             if (n_mixed) sprintf("%s folder%s whose names mix snake_case, kebab-case and camelCase.", format(n_mixed, big.mark = ","), if (n_mixed == 1) "" else "s"))
  todo <- c(if (nrow(dates)) "Write dates as YYYY-MM-DD.",
            if (nrow(pad)) "Number files with leading zeros (01, 02, ..., 10).",
            if (n_mixed) "Use one naming style per folder.")
  shown <- ifelse(fnd$path == "(top of the package)", fnd$path, .tdc_inline_code(fnd$path))
  tbl <- data.frame(`Name or folder` = shown, Problem = fnd$problem,
                    Result = unname(.tdc_result_words[fnd$status]), check.names = FALSE)
  list(item = .tdc_item("name_conventions", "2", title, .tdc_worst(fnd$status), found, todo),
       table = tbl, findings = fnd)
}

# -- 2.5 personal data ------------------------------------------------------------

# The Dutch "11-test" of a citizen service number (BSN): 8 or 9 digits (8
# with a leading zero added), 9*d1 + 8*d2 + ... + 2*d8 - d9 divisible by 11.
.tdc_elfproef <- function(x) {
  x <- ifelse(nchar(x) == 8, paste0("0", x), x)
  vapply(x, function(s) {
    if (!grepl("^[0-9]{9}$", s) || s == "000000000") return(FALSE)
    d <- as.integer(strsplit(s, "")[[1]])
    sum(d * c(9:2, -1)) %% 11 == 0
  }, logical(1), USE.NAMES = FALSE)
}

# A column's values that match a value pattern of personal_data.json (BSN,
# phone numbers, TU/e numbers): TRUE when at least `min_share` of its
# non-empty values match.
.tdc_column_matches <- function(values, pat) {
  v <- trimws(as.character(values))
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v) < 3) return(FALSE)
  hit <- grepl(pat$pattern, v, perl = TRUE)
  if (identical(pat$validate, "elfproef")) hit[hit] <- .tdc_elfproef(v[hit])
  mean(hit) >= (pat$min_share %||% 0.5)
}

# Personal data in the package: data_check's findings (values, column
# names, free text, coordinates), the module's value patterns (BSN, phone
# numbers, TU/e numbers) on the tables data_check read, and files named as
# pseudonymisation keys. data.frame(path, column, kind, status).
.tdc_personal_data <- function(dc, files, rules) {
  out <- list()
  f <- dc$findings
  pii_checks <- c("Personal info (values)" = "values that look like personal information",
                  "Personal info (column name)" = "a column name that suggests personal information",
                  "Free-text (may hold PII)" = "free text that may hold personal details",
                  "Geographic coordinates" = "geographic coordinates")
  if (!is.null(f) && nrow(f) && all(c("check", "source_file", "column") %in% names(f))) {
    f <- f[f$check %in% names(pii_checks), , drop = FALSE]
    if (nrow(f)) out[[1]] <- data.frame(path = f$source_file, column = f$column,
                                        kind = unname(pii_checks[f$check]),
                                        status = .tdc_sev(rules, "personal-data"))
  }
  pats <- c(rules$personal$value_patterns, rules$personal$tue_id_patterns)
  previews <- dc[["previews"]] %||% list()
  for (file in names(previews)) {
    df <- previews[[file]]
    if (!is.data.frame(df)) next
    for (col in names(df)) {
      for (p in pats) {
        if (.tdc_column_matches(df[[col]], p)) {
          out[[length(out) + 1]] <- data.frame(path = file, column = col, kind = p$label,
                                               status = .tdc_sev(rules, "personal-data"))
        }
      }
    }
  }
  keys <- files$path[.tdc_match_any(tolower(basename(files$path)), rules$personal$key_file_names)]
  if (length(keys)) {
    out[[length(out) + 1]] <- data.frame(path = keys, column = "", kind = "a pseudonymisation key file",
                                         status = .tdc_sev(rules, "key-file"))
  }
  res <- do.call(rbind, out)
  if (is.null(res)) res <- data.frame(path = character(0), column = character(0),
                                      kind = character(0), status = character(0))
  res <- res[!duplicated(res[c("path", "column", "kind")]), , drop = FALSE]
  rownames(res) <- NULL
  res
}

.tdc_check_personal_data <- function(pd, n_tables, acq = NULL) {
  title <- "No personal data"
  dc_failed <- isTRUE(!is.null(acq) && isTRUE(acq$dc_failed))
  n_miss <- if (!is.null(acq)) acq$n_data_missing %||% 0L else 0L
  n_list <- if (!is.null(acq)) acq$n_data_listed %||% n_tables else n_tables
  partial_prev <- if (!is.null(acq)) length(acq$previews_partial %||% character(0)) else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  if (!nrow(pd)) {
    if (dc_failed || n_miss > 0L || partial_prev > 0L || incomplete_list || length(opaque_arch) > 0L) {
      reasons <- c(
        if (dc_failed) "metacheck's data_check could not complete",
        if (!dc_failed && n_miss > 0L) sprintf("%d of %d data file%s could not be downloaded or read", n_miss, n_list, if (n_list == 1) "" else "s"),
        if (partial_prev > 0L) sprintf("%d large table%s %s read only in part", partial_prev, if (partial_prev == 1L) "" else "s", if (partial_prev == 1L) "was" else "were"),
        if (length(opaque_arch) > 0L) sprintf("contents of %d archive%s could not be listed completely (%s)",
                                              length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                                              .tdc_list(.tdc_inline_code(opaque_arch), 3)),
        if (incomplete_list) "the repository listing is incomplete"
      )
      return(list(item = .tdc_item("personal_data", "2", title, "manual",
                                   sprintf("No personal data was found in the %d table%s read, but %s.",
                                           n_tables, if (n_tables == 1) "" else "s", paste(reasons, collapse = "; ")),
                                   "Check the remaining files for personal data locally."),
                  table = NULL, findings = pd))
    }
    return(list(item = .tdc_item("personal_data", "2", title, "pass",
                                 sprintf("No personal data was found in the %d table%s read, and no file is named as a pseudonymisation key.",
                                         n_tables, if (n_tables == 1) "" else "s"),
                                 note = "The check looks for patterns (e-mail addresses, names, BSN and phone numbers, free text, coordinates); it cannot rule out personal data."),
                table = NULL, findings = pd))
  }
  keys <- pd$path[pd$kind == "a pseudonymisation key file"]
  cols <- pd[pd$kind != "a pseudonymisation key file", , drop = FALSE]
  n_cols <- nrow(unique(cols[c("path", "column")]))
  found <- c(if (n_cols) sprintf("%d column%s may hold personal data (see the table).", n_cols, if (n_cols == 1) "" else "s"),
             if (length(keys)) sprintf("%s look%s like a pseudonymisation key.",
                                       .tdc_list(.tdc_inline_code(keys), 5), if (length(keys) == 1) "s" else ""))
  todo <- c(if (n_cols) "Remove direct identifiers or replace them by pseudonyms before archiving, as TU/e's de-identification guidelines describe.",
            if (length(keys)) "Never archive a pseudonymisation key with the data: keep keys encrypted and apart from the data, and delete them when they are no longer needed.")
  # one row per column (or key file), with everything found in it
  key <- paste(pd$path, pd$column, sep = "\r")
  tbl <- do.call(rbind, lapply(split(pd, factor(key, unique(key))), function(g) {
    data.frame(File = .tdc_inline_code(g$path[[1]]),
               Column = if (nzchar(g$column[[1]])) .tdc_inline_code(g$column[[1]]) else "",
               `What was found` = paste(unique(g$kind), collapse = "; "),
               Result = .tdc_result_words[[.tdc_worst(g$status)]], check.names = FALSE)
  }))
  rownames(tbl) <- NULL
  note <- c(
    if (dc_failed) "metacheck's data_check could not complete, so data tables could not be checked for personal data.",
    if (!dc_failed && n_miss > 0L) sprintf("%d of %d data file%s could not be downloaded or read and %s not checked for personal data.",
                                           n_miss, n_list, if (n_list == 1) "" else "s", if (n_miss == 1) "was" else "were"),
    if (length(opaque_arch) > 0L) sprintf("Contents of %d archive%s could not be listed completely (%s).",
                                          length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                                          .tdc_list(.tdc_inline_code(opaque_arch), 3))
  )
  list(item = .tdc_item("personal_data", "2", title, .tdc_worst(pd$status), found, todo, note = if (length(note)) note else NULL),
       table = tbl, findings = pd)
}

# -- data files that cannot be opened -------------------------------------------

# Why a data file could not be opened, in plain words, from data_check's
# warning (`reason`, which can hold the file's path on this computer) and the
# file's first bytes: a text file saved with a spreadsheet's extension (as
# ImageJ saves its Results.xls), or a spreadsheet that is damaged.
.tdc_unreadable_reason <- function(name, location, reason) {
  ext <- tolower(tools::file_ext(name))
  # an empty file has nothing to open, whatever the reader said ("Unable to
  # read from file") (scienceverse/surf-research-cloud#10)
  if (!is.na(location) && file.exists(location) && isTRUE(file.size(location) == 0)) {
    return("The file is empty (0 bytes).")
  }
  head <- if (!is.na(location) && file.exists(location)) {
    tryCatch(readBin(location, "raw", 4096), error = function(e) raw(0))
  } else raw(0)
  # an Excel or OpenDocument file always has zero bytes near its start
  is_text <- length(head) > 0 && !any(head == as.raw(0))
  if (ext %in% c("xls", "xlsx", "xlsm", "ods") && is_text) {
    first <- strsplit(rawToChar(head), "\r?\n")[[1]][1]
    if (is.na(first)) first <- ""
    sep <- if (grepl("\t", first)) "tsv" else if (grepl("[,;]", first)) "csv" else "txt"
    what <- c(tsv = "tab-separated values", csv = "comma-separated values", txt = "plain text")[[sep]]
    return(sprintf("It is a text file (%s) with the extension .%s, not a spreadsheet; rename it to .%s.", what, ext, sep))
  }
  if (ext %in% c("xlsx", "xlsm") && grepl("zip file .* cannot be opened", reason)) {
    return(sprintf("It is not a valid .%s file: it may be damaged, or another kind of file with this extension.", ext))
  }
  # an R data file that needs a package the check does not have: anyone
  # without that package cannot open it either (#4, item 8a)
  pkg <- regmatches(reason, regexec("(?:unable to load required package|there is no package called) ['\u2018\"]?([A-Za-z0-9.]+)", reason, perl = TRUE))[[1]]
  if (length(pkg) == 2) {
    return(sprintf("It needs the R package '%s' to be opened, which is not installed where this check runs, so it was not checked. Anyone without that package cannot open it either.", pkg[[2]]))
  }
  if (ext == "xls" && grepl("libxls error", reason)) {
    return("It is not a valid .xls file: it may be damaged or password-protected, or another kind of file with this extension.")
  }
  # data_check's own words, without paths on this computer
  reason <- gsub("[[:space:]]+", " ", reason)
  reason <- gsub("filepath: [^ ]+", "", reason)
  if (!is.na(location)) reason <- gsub(location, name, reason, fixed = TRUE)
  # any other path, on Linux (/tmp/x/a.csv) or Windows (C:\Users\x\a.csv)
  reason <- gsub("'?(?:[A-Za-z]:)?[\\\\/][^ ']*[\\\\/]([^\\\\/ ']+)'?", "\\1", reason, perl = TRUE)
  reason <- trimws(reason)
  # shown in a table whose cells are escaped (report.R), so not escaped here
  if (!nzchar(reason)) "The reader gave no reason." else reason
}

# The data files data_check could not open: `unreadable` holds data_check's
# own warnings for them ("<file name>: <reason>"), `dc_error` the error when
# data_check itself stopped; `files` is the package's file table, to look
# inside each file. A file that cannot be opened here may also not open for
# whoever reuses the data (damaged, empty, password-protected, or text with a
# spreadsheet's extension), so a person must look: manual.
.tdc_check_data_readable <- function(unreadable, dc_error, rules, files = NULL, columns = NULL,
                                     dc_findings = NULL, acq = NULL) {
  title <- "Data files can be opened"
  if (!is.null(dc_error)) {
    return(list(item = .tdc_check_failed("data_readable", "2", title, dc_error,
                                         what = "Reading the data files (metacheck's data_check)"),
                table = NULL, findings = NULL))
  }
  # data_check names a file by its name only (its path where several files
  # share a name); prefer exact path match, else unique basename match
  idx_of <- function(file) {
    if (is.null(files) || !nrow(files)) return(rep(NA_integer_, length(file)))
    vapply(file, function(f) {
      hp <- which(files$path == f)
      if (length(hp) == 1L) return(hp[[1]])
      hn <- which(files$name == f)
      if (length(hn) == 1L) return(hn[[1]])
      if (length(hp)) return(hp[[1]])
      NA_integer_
    }, integer(1), USE.NAMES = FALSE)
  }
  path_of <- function(file) {
    at <- idx_of(file)
    ifelse(is.na(at), file, files$path[at])
  }
  # columns metacheck could read only as their plain stored numbers, because
  # their values need an R package, such as lubridate's periods (#4, item 8a)
  needs <- if (!is.null(columns) && all(c("source_file", "column_name", "needs_package") %in% names(columns))) {
    columns[!is.na(columns$needs_package) & nzchar(columns$needs_package), , drop = FALSE]
  }
  # .rds files made with save(), which readRDS() cannot open (#5, item 3)
  ws_rds <- if (!is.null(dc_findings) && all(c("check", "source_file") %in% names(dc_findings))) {
    unique(dc_findings$source_file[dc_findings$check %in% "R workspace named .rds"])
  }
  n_not_acq <- if (!is.null(acq)) acq$n_data_not_acquired %||% acq$n_data_missing %||% 0L else 0L
  n_list <- if (!is.null(acq)) acq$n_data_listed %||% 0L else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  unr_names <- sub(":.*$", "", unreadable)
  already_reported <- unique(c(unr_names, path_of(unr_names), ws_rds, path_of(ws_rds)))
  silent_unread <- if (!is.null(acq)) setdiff(acq$silent_unread_files %||% character(0), already_reported) else character(0)
  if (!length(unreadable) && !NROW(needs) && !length(ws_rds) && !length(silent_unread) &&
      n_not_acq == 0L && !incomplete_list && !length(opaque_arch)) {
    return(list(item = .tdc_item("data_readable", "2", title, "pass",
                                 "Every data file the check reads (tables, spreadsheets, statistics files) could be opened."),
                table = NULL, findings = NULL))
  }
  found <- todo <- status <- character(0)
  tbl <- NULL
  fnd <- data.frame(path = character(0), problem = character(0))
  if (length(unreadable)) {
    file <- sub(":.*$", "", unreadable)
    why <- trimws(sub("^[^:]*:", "", unreadable))
    at <- idx_of(file)
    location <- if (!is.null(files)) files$location[at] else rep(NA_character_, length(file))
    why <- vapply(seq_along(file), function(i) .tdc_unreadable_reason(file[[i]], location[[i]], why[[i]]), character(1))
    file <- path_of(file)
    text_file <- grepl("^It is a text file", why)
    needs_pkg <- grepl("^It needs the R package", why)
    tbl <- data.frame(File = .tdc_inline_code(file), `Why it could not be opened` = why, check.names = FALSE)
    found <- sprintf("%d data file%s could not be opened: %s (see the table). %s not checked for personal data, missing values or the codebook.",
                     length(file), if (length(file) == 1) "" else "s", .tdc_list(.tdc_inline_code(file), 5),
                     if (length(file) == 1) "It was" else "They were")
    todo <- c(if (any(text_file)) "Give text files the extension of what they hold (.tsv, .csv or .txt).",
              if (any(needs_pkg)) "Share files that need an R package to be opened in an open format such as CSV.",
              if (!all(text_file | needs_pkg)) sprintf("Open %s yourself. If it is damaged, empty or password-protected, replace it with a working copy, preferably in an open format such as CSV.",
                                                       if (any(text_file | needs_pkg)) "the other files" else if (length(file) == 1) "the file" else "each file"))
    status <- .tdc_sev(rules, "data-unreadable")
    fnd <- data.frame(path = file, problem = why)
  }
  if (NROW(needs)) {
    needs$path <- path_of(needs$source_file)
    by_file <- split(needs, factor(needs$path, levels = unique(needs$path)))
    desc <- vapply(names(by_file), function(p) {
      g <- by_file[[p]]
      sprintf("%s (%s)", .tdc_inline_code(p),
              paste(sprintf("column %s: %s", .tdc_inline_code(g$column_name), g$needs_package), collapse = "; "))
    }, character(1))
    found <- c(found, sprintf("%d data file%s could be read only by using the plain stored numbers of columns whose values need an R package: %s. Without that package, %s cannot be opened.",
                              length(by_file), if (length(by_file) == 1) "" else "s", paste(desc, collapse = ", "),
                              if (length(by_file) == 1) "the file" else "these files"))
    todo <- c(todo, "Share the data in an open format such as CSV, with these columns as plain numbers or text.")
    status <- c(status, .tdc_sev(rules, "data-needs-package"))
    fnd <- rbind(fnd, data.frame(path = names(by_file), problem = "values that need an R package"))
  }
  if (length(ws_rds)) {
    ws_path <- path_of(ws_rds)
    found <- c(found, sprintf("%d .rds file%s %s saved with save() instead of saveRDS(), so readRDS() cannot open %s: %s.",
                              length(ws_path), if (length(ws_path) == 1) "" else "s",
                              if (length(ws_path) == 1) "was" else "were", if (length(ws_path) == 1) "it" else "them",
                              .tdc_list(.tdc_inline_code(ws_path), 5)))
    todo <- c(todo, "Rename .rds files made with save() to .RData, or save them with saveRDS(); better still, share the data in an open format such as CSV.")
    status <- c(status, .tdc_sev(rules, "data-rds-workspace"))
    fnd <- rbind(fnd, data.frame(path = ws_path, problem = "an R workspace (made with save()) with the extension .rds"))
  }
  if (length(silent_unread)) {
    found <- c(found, sprintf("%d data file%s yielded no readable table: %s. %s not checked for personal data, missing values or the codebook.",
                              length(silent_unread), if (length(silent_unread) == 1L) "" else "s",
                              .tdc_list(.tdc_inline_code(silent_unread), 5),
                              if (length(silent_unread) == 1L) "It was" else "They were"))
    todo <- c(todo, "Open these data files locally to verify they are valid, non-empty tables.")
    status <- c(status, "manual")
    fnd <- rbind(fnd, data.frame(path = silent_unread, problem = "no readable table was extracted"))
  }
  if (n_not_acq > 0L) {
    found <- c(found, sprintf("%d of %d data file%s could not be downloaded or read (exceeded limits, Git LFS pointer, or unavailable), so %s could not be opened here.",
                              n_not_acq, n_list, if (n_list == 1) "" else "s", if (n_not_acq == 1) "it" else "they"))
    todo <- c(todo, "Download the remaining data files and check locally that they open cleanly.")
    status <- c(status, "manual")
  }
  if (incomplete_list) {
    found <- c(found, "The repository listing is incomplete, so other data files may exist that were not checked.")
    todo <- c(todo, "Check the full repository locally to verify all data files open cleanly.")
    status <- c(status, "manual")
  }
  if (length(opaque_arch)) {
    found <- c(found, sprintf("Contents of %d archive%s could not be listed completely (%s), so any data files inside could not be checked.",
                              length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                              .tdc_list(.tdc_inline_code(opaque_arch), 3)))
    todo <- c(todo, "Unpack these archives and check locally that any data files inside open cleanly.")
    status <- c(status, "manual")
  }
  if (length(todo) > 1) todo <- paste0("- ", todo)
  list(item = .tdc_item("data_readable", "2", title, .tdc_worst(status), found, todo),
       table = tbl, findings = fnd)
}

# -- 2.6 columns against the codebook -------------------------------------------

# codebook_check's matching: every column of a table that no codebook or
# README variable list describes is a warn; without any codebook, not
# applicable (the components table says whether there is one).
.tdc_check_codebook_columns <- function(cb, rules, acq = NULL) {
  title <- "Columns are described in the codebook"
  dc_failed <- isTRUE(!is.null(acq) && isTRUE(acq$dc_failed))
  n_miss <- if (!is.null(acq)) acq$n_data_missing %||% 0L else 0L
  n_list <- if (!is.null(acq)) acq$n_data_listed %||% 0L else 0L
  n_cb_miss <- if (!is.null(acq)) acq$n_codebook_missing %||% 0L else 0L
  n_rd_miss <- if (!is.null(acq)) acq$n_readme_missing %||% 0L else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  n_vars <- cb$summary_table$codebook_var_n %||% 0
  tbl_cb <- cb$table
  if (is.null(cb) || !sum(n_vars, na.rm = TRUE) || is.null(tbl_cb) || !nrow(tbl_cb)) {
    if (dc_failed) {
      return(list(item = .tdc_item("codebook_columns", "2", title, "manual",
                                   "metacheck's data_check could not complete, so columns could not be compared with the codebook.",
                                   "Check the data files and codebook locally."),
                  table = NULL, findings = NULL))
    }
    if (n_cb_miss > 0L || n_rd_miss > 0L) {
      parts <- c(
        if (n_cb_miss > 0L) sprintf("%d codebook file%s", n_cb_miss, if (n_cb_miss == 1L) "" else "s"),
        if (n_rd_miss > 0L) sprintf("%d README file%s (which may contain a variable list)", n_rd_miss, if (n_rd_miss == 1L) "" else "s")
      )
      return(list(item = .tdc_item("codebook_columns", "2", title, "manual",
                                   sprintf("%s could not be downloaded or read, so columns could not be compared with the codebook.",
                                           paste(parts, collapse = " and ")),
                                   "Download the codebook, README and data files and check them locally."),
                  table = NULL, findings = NULL))
    }
    if (n_miss > 0L || incomplete_list || length(opaque_arch) > 0L) {
      msg <- if (n_miss > 0L) {
        sprintf("%d of %d data file%s could not be downloaded or read, so columns could not be compared with the codebook.",
                n_miss, n_list, if (n_list == 1) "" else "s")
      } else if (length(opaque_arch) > 0L) {
        sprintf("Contents of %d archive%s could not be listed completely (%s), so it is unclear whether a codebook and all data files were checked.",
                length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s", .tdc_list(.tdc_inline_code(opaque_arch), 3))
      } else {
        "The repository listing is incomplete, so it is unclear whether a codebook and all data files were checked."
      }
      return(list(item = .tdc_item("codebook_columns", "2", title, "manual", msg,
                                   "Download the package and check its columns against the codebook locally."),
                  table = NULL, findings = NULL))
    }
    return(list(item = .tdc_item("codebook_columns", "2", title, "na",
                                 "No codebook or variable list was found to compare the columns with (see \"Data dictionary or codebook\" in the components table)."),
                table = NULL, findings = NULL))
  }
  undescribed <- tbl_cb[!tbl_cb$label_status %in% c("labelled", "conflicted"), , drop = FALSE]
  if (!nrow(undescribed)) {
    if (dc_failed || n_miss > 0L || n_cb_miss > 0L || n_rd_miss > 0L || incomplete_list || length(opaque_arch) > 0L) {
      return(list(item = .tdc_item("codebook_columns", "2", title, "manual",
                                   sprintf("All %d columns read are described in %s, but not all package files could be listed, downloaded or read.",
                                           nrow(tbl_cb),
                                           .tdc_list(.tdc_inline_code(unique(stats::na.omit(tbl_cb$label_source))), 3)),
                                   "Check the remaining data files against the codebook locally."),
                  table = NULL, findings = undescribed))
    }
    return(list(item = .tdc_item("codebook_columns", "2", title, "pass",
                                 sprintf("All %d columns are described in %s.", nrow(tbl_cb),
                                         .tdc_list(.tdc_inline_code(unique(stats::na.omit(tbl_cb$label_source))), 3))),
                table = NULL, findings = undescribed))
  }
  by_file <- split(undescribed$column_name, factor(undescribed$source_file, unique(undescribed$source_file)))
  tbl <- data.frame(File = .tdc_inline_code(names(by_file)),
                    `Columns not described` = vapply(by_file, function(x) .tdc_list(.tdc_inline_code(x), 12), character(1)),
                    check.names = FALSE)
  rownames(tbl) <- NULL
  docs_uncertain <- n_cb_miss > 0L || n_rd_miss > 0L || incomplete_list || length(opaque_arch) > 0L
  note <- c(
    if (n_miss > 0L) sprintf("%d of %d data file%s could not be downloaded or read and %s not compared with the codebook.",
                             n_miss, n_list, if (n_list == 1) "" else "s", if (n_miss == 1) "was" else "were"),
    if (docs_uncertain) "Some documentation files (codebook, README, or unlisted/archived files) could not be read, so these columns may be described elsewhere."
  )
  status <- if (docs_uncertain) "manual" else .tdc_sev(rules, "codebook-columns-undocumented")
  todo <- if (docs_uncertain) {
    "Check the unread codebook, README or archived documentation locally; if these columns are not described there, add them."
  } else {
    "Describe these columns in the codebook or the README."
  }
  list(item = .tdc_item("codebook_columns", "2", title, status,
                        sprintf("%d of the %d columns are not described in the codebook or the README's variable list%s (see the table).",
                                nrow(undescribed), nrow(tbl_cb), if (docs_uncertain) " read here" else ""),
                        todo, note = if (length(note)) note else NULL),
       table = tbl, findings = undescribed[, c("source_file", "column_name")])
}

# -- 2.7 missing values and units -------------------------------------------------

# The notations for a missing value a column uses: empty cells, NA, NaN, NULL,
# N/A, "." and "-" as written, and the codes -9, -99, -999 and -9999 in a
# numeric column whose other values are all zero or more (so a real negative
# measurement is not taken for a code).
.tdc_missing_notations <- function(x) {
  # the values without their SPSS/Stata labels: as.numeric() on a labelled
  # text column stopped ("Can't convert vec_data(x) <character> to <double>")
  if (inherits(x, "haven_labelled")) x <- as.vector(unclass(x))
  v <- if (is.character(x)) trimws(x) else ifelse(is.na(x), NA, trimws(format(x, scientific = FALSE, trim = TRUE)))
  found <- character(0)
  if (any(is.na(v) | v == "")) found <- c(found, "empty cells")
  up <- toupper(v)
  words <- c("NA" = "NA", "NAN" = "NaN", "NULL" = "NULL", "N/A" = "N/A", "." = ".", "-" = "-")
  found <- c(found, unname(words[names(words) %in% up]))
  rest <- v[!is.na(v) & v != "" & !up %in% names(words)]
  num <- suppressWarnings(as.numeric(rest))
  if (length(rest) && all(!is.na(num))) {
    codes <- c(-9, -99, -999, -9999)
    used <- codes[codes %in% num]
    if (length(used) && all(num[!num %in% codes] >= 0)) found <- c(found, as.character(used))
  }
  found
}

# A table as text, every cell as written: CSV and TSV read again from the
# file (data_check's tables turn "NA" and empty cells into the same missing
# value), other tables from data_check's copy.
.tdc_raw_table <- function(file_row, preview, max_rows = 100000L) {
  loc <- file_row$location
  if (!is.na(loc) && file.exists(loc) && file_row$ext %in% c("csv", "tsv")) {
    sep <- if (file_row$ext == "tsv") "\t" else ","
    first <- tryCatch(readLines(loc, n = 1, warn = FALSE), error = function(e) "")
    if (file_row$ext == "csv" && length(first) && lengths(regmatches(first, gregexpr(";", first))) >
        lengths(regmatches(first, gregexpr(",", first)))) sep <- ";"
    raw <- tryCatch(utils::read.table(loc, sep = sep, header = TRUE, colClasses = "character",
                                      na.strings = character(0), quote = "\"", comment.char = "",
                                      check.names = FALSE, nrows = as.integer(max_rows) + 1L,
                                      fill = TRUE, encoding = "UTF-8"),
                    error = function(e) NULL)
    if (!is.null(raw)) {
      truncated <- nrow(raw) > as.integer(max_rows)
      if (truncated) raw <- raw[seq_len(as.integer(max_rows)), , drop = FALSE]
      # a file in the older Windows encoding (as Excel often saves CSV) is
      # not valid UTF-8, which text functions such as trimws() refuse;
      # read as Latin-1 instead, as .tdc_read_text() does
      to_utf8 <- function(x) {
        bad <- !is.na(x) & !validUTF8(x)
        x[bad] <- iconv(x[bad], "latin1", "UTF-8", sub = "")
        x
      }
      raw[] <- lapply(raw, to_utf8)
      names(raw) <- to_utf8(names(raw))
      if (truncated) attr(raw, "truncated") <- TRUE
      return(raw)
    }
  }
  preview
}

.tdc_unit_tokens <- c("ms", "s", "sec", "secs", "min", "h", "hr", "hz", "khz", "mhz", "ghz", "nm", "um",
                      "mm", "cm", "m", "km", "mg", "g", "kg", "ml", "l", "mv", "v", "kv", "ma", "a", "mw",
                      "w", "kw", "j", "kj", "k", "c", "degc", "pa", "kpa", "hpa", "bar", "db", "px", "deg",
                      "rad", "mol", "mmol", "pct", "percent", "ppm", "lux", "rpm", "bpm", "kcal", "years", "yrs")

# Mixed notations for missing values (a warn per table), and, as information
# only, the numeric columns whose unit is not recognised from the column name
# (data_check's unit, or a unit at the end of the name such as "_cm"), the
# codebook or the README's variable list.
.tdc_check_missing_units <- function(dc, files, doc_text, rules, acq = NULL) {
  title <- "One notation for missing values per table"
  dc_failed <- isTRUE(!is.null(acq) && isTRUE(acq$dc_failed))
  n_miss <- if (!is.null(acq)) acq$n_data_missing %||% 0L else 0L
  n_list <- if (!is.null(acq)) acq$n_data_listed %||% 0L else 0L
  partial_prev <- if (!is.null(acq)) length(acq$previews_partial %||% character(0)) else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  previews <- dc[["previews"]] %||% list()
  dc_struct <- if (is.list(dc) && is.data.frame(dc[["structure"]])) dc[["structure"]] else NULL
  data_files <- files[files$data_type %in% "data", , drop = FALSE]
  resolve_raw_row <- function(file) {
    base_key <- sub(" \\[[^\\]]+\\]$", "", file)
    if (!is.null(dc_struct) && nrow(dc_struct) && "source_file" %in% names(dc_struct)) {
      hit <- which(as.character(dc_struct$source_file) %in% c(file, base_key))
      if (length(hit) == 1L) {
        loc <- if ("file_location" %in% names(dc_struct)) as.character(dc_struct$file_location[[hit]]) else NA_character_
        fn <- if ("file_name" %in% names(dc_struct)) as.character(dc_struct$file_name[[hit]]) else base_key
        if (.tdc_has_local(loc)) return(data.frame(location = loc, ext = tolower(tools::file_ext(fn))))
        m <- .tdc_match_file_rows(dc_struct[hit, , drop = FALSE], data_files)
        if (!is.na(m[[1]])) return(data_files[m[[1]], , drop = FALSE])
        return(data.frame(location = NA_character_, ext = ""))
      }
    }
    fp <- which(data_files$path == base_key)
    if (length(fp) == 1L) return(data_files[fp[[1]], , drop = FALSE])
    fn <- which(data_files$name == base_key)
    if (length(fn) == 1L) return(data_files[fn[[1]], , drop = FALSE])
    data.frame(location = NA_character_, ext = "")
  }
  rows <- list()
  truncated_files <- character(0)
  for (file in names(previews)) {
    fr <- resolve_raw_row(file)
    tbl <- .tdc_raw_table(fr, previews[[file]])
    if (isTRUE(attr(tbl, "truncated"))) truncated_files <- c(truncated_files, file)
    if (!is.data.frame(tbl) || !ncol(tbl)) next
    per_col <- lapply(tbl, .tdc_missing_notations)
    used <- unique(unlist(per_col))
    if (length(used) >= 2) {
      cols <- vapply(used, function(u) .tdc_list(.tdc_inline_code(names(per_col)[vapply(per_col, function(p) u %in% p, logical(1))]), 4), character(1))
      rows[[length(rows) + 1]] <- data.frame(path = file, notations = paste(sprintf("%s (%s)", used, cols), collapse = "; "))
    }
  }
  mixed <- do.call(rbind, rows)
  # units, as information
  ct <- dc$table
  no_unit <- character(0)
  if (!is.null(ct) && nrow(ct)) {
    num <- ct[ct$representation %in% "numeric" & !ct$role %in% "identifier" & is.na(ct$unit), , drop = FALSE]
    suffix <- tolower(sub("^.*[_.-]", "", num$column_name))
    by_name <- grepl("[_.-]", num$column_name) & suffix %in% .tdc_unit_tokens
    doc_lines <- tolower(unlist(strsplit(doc_text %||% "", "\r?\n")))
    unit_re <- paste0("(?<![a-z])(?:unit|", paste(.tdc_unit_tokens, collapse = "|"), ")(?![a-z])|[%°]")
    in_docs <- vapply(tolower(num$column_name), function(cn) {
      l <- doc_lines[grepl(cn, doc_lines, fixed = TRUE)]
      length(l) > 0 && any(grepl(unit_re, l, perl = TRUE))
    }, logical(1))
    left <- num[!by_name & !in_docs, , drop = FALSE]
    no_unit <- sprintf("%s (%s)", .tdc_inline_code(left$column_name), .tdc_inline_code(left$source_file))
  }
  units <- if (length(no_unit)) {
    list(found = sprintf("%d numeric column%s %s no recognisable unit in the column name, the codebook or the README: %s.",
                         length(no_unit), if (length(no_unit) == 1) "" else "s", if (length(no_unit) == 1) "has" else "have", .tdc_list(no_unit, 5)),
         todo = "Where a column has a unit, name it in the codebook or the README.")
  }
  units_note <- if (!is.null(units)) paste("For information:", units$found, units$todo)
  if (!length(previews)) {
    if (dc_failed || n_miss > 0L || incomplete_list || length(opaque_arch) > 0L) {
      msg <- if (dc_failed) {
        "metacheck's data_check could not complete, so missing-value notations could not be checked."
      } else if (n_miss > 0L) {
        sprintf("%d of %d data file%s could not be downloaded or read, so missing-value notations could not be checked.",
                n_miss, n_list, if (n_list == 1) "" else "s")
      } else if (length(opaque_arch) > 0L) {
        sprintf("Contents of %d archive%s could not be listed completely (%s), so missing-value notations could not be verified across the full package.",
                length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s", .tdc_list(.tdc_inline_code(opaque_arch), 3))
      } else {
        "The repository listing is incomplete, so missing-value notations could not be verified across the full package."
      }
      return(list(item = .tdc_item("missing_values", "2", title, "manual", msg,
                                   "Download the data files and check missing-value notations locally."),
                  table = NULL, findings = NULL, note = units_note, units = units))
    }
    return(list(item = .tdc_item("missing_values", "2", title, "na", "No tables were read."),
                table = NULL, findings = NULL, note = units_note, units = units))
  }
  if (is.null(mixed)) {
    if (dc_failed || n_miss > 0L || partial_prev > 0L || length(truncated_files) > 0L || incomplete_list || length(opaque_arch) > 0L) {
      trunc_txt <- if (length(truncated_files)) {
        sprintf(" (%d large CSV/TSV file%s checked only for the first 100,000 rows: %s)",
                length(truncated_files), if (length(truncated_files) == 1L) "" else "s",
                .tdc_list(.tdc_inline_code(truncated_files), 3))
      } else ""
      return(list(item = .tdc_item("missing_values", "2", title, "manual",
                                   sprintf("Each of the %d table%s read uses at most one notation for missing values, but not all data files could be read in full%s.",
                                           length(previews), if (length(previews) == 1) "" else "s", trunc_txt),
                                   "Check the remaining data files for mixed missing-value notations locally."),
                  table = NULL, findings = NULL, note = units_note, units = units))
    }
    return(list(item = .tdc_item("missing_values", "2", title, "pass",
                                 sprintf("Each of the %d table%s read uses at most one notation for missing values.",
                                         length(previews), if (length(previews) == 1) "" else "s")),
                table = NULL, findings = NULL, note = units_note, units = units))
  }
  tbl <- data.frame(File = .tdc_inline_code(mixed$path), `Notations for missing values (columns)` = mixed$notations,
                    check.names = FALSE)
  miss_note <- c(
    if (n_miss > 0L) sprintf("%d of %d data file%s could not be downloaded or read and %s not checked.",
                             n_miss, n_list, if (n_list == 1) "" else "s", if (n_miss == 1) "was" else "were"),
    if (length(opaque_arch) > 0L) sprintf("Contents of %d archive%s could not be listed completely (%s).",
                                          length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                                          .tdc_list(.tdc_inline_code(opaque_arch), 3))
  )
  list(item = .tdc_item("missing_values", "2", title, .tdc_sev(rules, "missing-codes-mixed"),
                        sprintf("%d table%s use%s more than one notation for missing values (for example empty cells and -999).",
                                nrow(mixed), if (nrow(mixed) == 1) "" else "s", if (nrow(mixed) == 1) "s" else ""),
                        "Use one notation per table, and say which in the codebook or the README.",
                        note = if (length(miss_note)) miss_note else NULL),
       table = tbl, findings = mixed, note = units_note, units = units)
}

# -- 2.8 code check ----------------------------------------------------------------

# metacheck's code_check as it is: anything it flags is a warn, never a fail
# (TU/e only wants to experiment with it); its report is shown under the line.
.tdc_check_code <- function(cc, rules, acq = NULL) {
  title <- "Code check (metacheck's code_check)"
  n_code_miss <- if (!is.null(acq)) acq$n_code_missing %||% 0L else 0L
  n_code_list <- if (!is.null(acq)) acq$n_code_listed %||% 0L else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  if (is.null(cc) || identical(cc$traffic_light, "na")) {
    if (n_code_miss > 0L || incomplete_list || length(opaque_arch) > 0L) {
      msg <- if (n_code_miss > 0L) {
        sprintf("%d of %d code file%s could not be downloaded, so code_check could not inspect %s.",
                n_code_miss, n_code_list, if (n_code_list == 1) "" else "s",
                if (n_code_miss == 1) "it" else "them")
      } else if (length(opaque_arch) > 0L) {
        sprintf("No code files were checked outside uninspected archives, and contents of %d archive%s could not be listed completely (%s).",
                length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s", .tdc_list(.tdc_inline_code(opaque_arch), 3))
      } else {
        "No code files were checked in the listed files, but the repository listing is incomplete."
      }
      return(list(item = .tdc_item("code_check", "2", title, "manual", msg,
                                   "Download the code files and check them locally."),
                  table = NULL, note = NULL))
    }
    return(list(item = .tdc_item("code_check", "2", title, "na", "The package has no code files."),
                table = NULL, note = NULL))
  }
  status <- if (cc$traffic_light %in% c("red", "yellow")) .tdc_sev(rules, "code-check-flagged") else "pass"
  fc <- .tdc_code_findings(cc)
  found <- c(fc$files, if (length(fc$found)) paste0("- ", fc$found) else "No problems were found.")
  todo <- if (length(fc$todo) > 1) paste0("- ", fc$todo) else fc$todo
  if (n_code_miss > 0L) {
    if (status == "pass") status <- "manual"
    found <- c(found, sprintf("%d of %d code file%s could not be downloaded and %s not checked.",
                              n_code_miss, n_code_list, if (n_code_list == 1) "" else "s",
                              if (n_code_miss == 1) "was" else "were"))
    if (!length(todo)) todo <- "Download the remaining code files and check them locally."
  }
  if (length(opaque_arch) > 0L) {
    if (status == "pass") status <- "manual"
    found <- c(found, sprintf("Contents of %d archive%s could not be listed completely (%s), so other code files may exist.",
                              length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                              .tdc_list(.tdc_inline_code(opaque_arch), 3)))
    if (!length(todo)) todo <- "Unpack these archives and check any code files locally."
  }
  if (incomplete_list) {
    if (status == "pass") status <- "manual"
    found <- c(found, "The repository listing is incomplete, so other code files may exist that were not checked.")
    if (!length(todo)) todo <- "Check the full repository locally."
  }
  report <- gsub("^(#+) ", "\\1## ", unlist(strsplit(paste(cc$report %||% character(0), collapse = "\n"), "\n")))
  list(item = .tdc_item("code_check", "2", title, status, found, todo),
       table = NULL,
       note = c("::: {.callout-note collapse=\"true\" title=\"code_check's report\"}", report, ":::"))
}

# What code_check found, per kind, from its table of code files (one row per
# file), with what to do about each: list(files, found, todo).
.tdc_code_findings <- function(cc) {
  tbl <- cc$table
  if (!is.data.frame(tbl)) tbl <- data.frame(file_name = character(0))
  col <- function(x) if (x %in% names(tbl)) tbl[[x]] else rep(NA, nrow(tbl))
  shown <- if ("file_path" %in% names(tbl)) ifelse(is.na(tbl$file_path), tbl$file_name, tbl$file_path) else tbl$file_name
  shown <- .tdc_inline_code(shown)
  n <- function(k, one, more) sprintf("%d %s", k, if (k == 1) one else more)
  langs <- table(factor(col("language")))
  files <- if (nrow(tbl)) {
    sprintf("%s: %s.", n(nrow(tbl), "code file", "code files"),
            paste(sprintf("%d %s", as.integer(langs), names(langs)), collapse = ", "))
  }
  found <- todo <- character(0)
  add <- function(f, t) {
    found <<- c(found, f)
    todo <<- c(todo, t)
  }

  abs <- which(col("code_abs_path") > 0)
  if (length(abs)) {
    paths <- vapply(abs, function(i) {
      p <- trimws(strsplit(col("absolute_paths")[[i]] %||% "", ",", fixed = TRUE)[[1]])
      sprintf("%s in %s", .tdc_list(.tdc_inline_code(p[nzchar(p)]), 2), shown[[i]])
    }, character(1))
    add(sprintf("%s absolute paths, which only exist on the author's computer: %s.",
                n(length(abs), "file has", "files have"), paste(paths, collapse = "; ")),
        "Replace the absolute paths with paths relative to the package.")
  }
  miss <- which(col("loaded_files_missing") > 0)
  if (length(miss)) {
    add(sprintf("%s files that are not in the package: %s.", n(length(miss), "file loads", "files load"),
                paste(sprintf("%s (in %s)", .tdc_escape_md_text(col("loaded_files_missing_names")[miss]), shown[miss]), collapse = "; ")),
        "Add the missing files, or correct their names in the code.")
  }
  setwd <- which(col("code_setwd") > 0)
  if (length(setwd)) {
    add(sprintf("%s `setwd()`: %s.", n(length(setwd), "file calls", "files call"), .tdc_list(shown[setwd], 5)),
        "Remove `setwd()`, and use paths relative to the package.")
  }
  inst <- which(col("code_install_packages") > 0)
  if (length(inst)) {
    add(sprintf("%s `install.packages()`: %s.", n(length(inst), "file calls", "files call"), .tdc_list(shown[inst], 5)),
        "Remove `install.packages()`, and list the packages the code needs instead.")
  }
  none <- which(col("percentage_comment") == 0)
  if (length(none)) {
    add(sprintf("%s no comments: %s.", n(length(none), "file has", "files have"), .tdc_list(shown[none], 5)),
        "Add comments that explain what the code does.")
  }
  lib <- which(col("library_max_between") > 3)
  if (length(lib)) {
    add(sprintf("%s libraries in more than one place: %s.", n(length(lib), "file loads", "files load"), .tdc_list(shown[lib], 5)),
        "Load all libraries in one block near the top of each file.")
  }
  parse <- which(col("parse_error") %in% TRUE)
  if (length(parse)) {
    add(sprintf("%s could not be read as R code: %s.", n(length(parse), "file", "files"), .tdc_list(shown[parse], 5)),
        "Correct the code so it can be read.")
  }
  # whether the versions are written down, per language (metacheck 0.4.0
  # checks Python package lists too; before, only R's)
  vp <- cc$version_pin
  lang <- names(langs)
  env_pinned <- if (exists(".code_env_pinned", asNamespace("metacheck"))) {
    metacheck:::.code_env_pinned(vp, lang)
  } else isTRUE(vp$pinned)
  if (!is.null(vp) && !env_pinned) {
    r_missing <- "R" %in% lang && !isTRUE(vp$pinned)
    py_missing <- "Python" %in% lang && !isTRUE(vp$python_pinned)
    add("No list of the package versions the code used was found.",
        c(if (r_missing) "Add an `renv.lock` file or the output of `sessionInfo()`, with the R package versions used.",
          if (py_missing) "Add a `requirements.txt` with the Python package versions used.",
          if (!r_missing && !py_missing) "Write down the software and package versions used in the README."))
  }
  list(files = files, found = found, todo = todo)
}

# -- running the code -----------------------------------------------------------------

# metacheck's reproducibility_check, run on the code (`rp`: its output, an
# error, or NULL when the code was not run): every script that errored, timed
# out or could not be run is a warn, as for the code check; its report is
# shown under the line.
.tdc_check_code_runs <- function(rp, run_code, rules, acq = NULL) {
  title <- "The code runs (metacheck's reproducibility_check)"
  none <- function(status, found, todo = NULL) {
    list(item = .tdc_item("code_runs", "2", title, status, found, todo), table = NULL, note = NULL)
  }
  if (!isTRUE(run_code)) return(none("na", "The code was not run (ask for it with `run_code = TRUE`)."))
  if (inherits(rp, "error") || identical(rp$traffic_light, "fail")) {
    why <- if (inherits(rp, "error")) conditionMessage(rp) else paste(rp$report %||% "", collapse = " ")
    why <- .tdc_short_quote(why, 300)
    return(none(.tdc_sev(rules, "code-run-unclear"), sprintf("The code could not be run: %s", why),
                "Check by hand whether the code runs."))
  }
  rr <- rp$run_results
  n_code_miss <- if (!is.null(acq)) acq$n_code_missing %||% 0L else 0L
  incomplete_list <- isTRUE(!is.null(acq) && isTRUE(acq$listing_incomplete))
  opaque_arch <- if (!is.null(acq)) acq$opaque_archives %||% character(0) else character(0)
  if (is.null(rp) || !is.data.frame(rr) || !nrow(rr) || !"outcome" %in% names(rr)) {
    if (n_code_miss > 0L || incomplete_list || length(opaque_arch) > 0L) {
      msg <- if (n_code_miss > 0L) {
        sprintf("%d code file%s could not be downloaded, so the code could not be run.",
                n_code_miss, if (n_code_miss == 1L) "" else "s")
      } else if (length(opaque_arch) > 0L) {
        sprintf("Contents of %d archive%s could not be listed completely (%s), so it is unclear whether runnable code exists.",
                length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s", .tdc_list(.tdc_inline_code(opaque_arch), 3))
      } else {
        "The repository listing is incomplete, so it is unclear whether runnable code exists."
      }
      return(none("manual", msg, "Download the package and run the code locally."))
    }
    return(none("na", "The package has no R or Python code that could be run."))
  }
  oc <- as.character(rr$outcome)
  names_of <- function(o) .tdc_list(.tdc_inline_code(rr$file_name[oc %in% o]), 5)
  n <- function(o) sum(oc %in% o)
  first_line <- function(x) {
    x <- trimws(strsplit(x %||% "", "\n", fixed = TRUE)[[1]])
    x <- x[nzchar(x)]
    if (length(x)) .tdc_short_quote(x[[length(x)]], 150) else ""
  }
  errors <- vapply(which(oc == "errored"), function(i) {
    e <- if ("error" %in% names(rr)) first_line(rr$error[[i]]) else ""
    sprintf("- %s%s", .tdc_inline_code(rr$file_name[[i]]), if (nzchar(e)) sprintf(": \"%s\"", e) else "")
  }, character(1))
  problem_oc <- c("errored", "timed_out", "skipped_missing_inputs", "not_parsed",
                  "dependency_unavailable", "skipped_time_limit")
  non_script_oc <- c("run_by_import", "run_by_source", "defines_functions", "not_analysis", "empty")
  inconclusive_oc <- c("not_downloaded", "docker_failed", "needs_internet", "needs_a_person",
                       "download_too_large", "out_of_memory", "not_read")
  unknown_oc <- setdiff(unique(oc), c("ran_ok", problem_oc, non_script_oc, inconclusive_oc))
  manual_oc <- c(inconclusive_oc, unknown_oc)
  ran <- n(c("ran_ok", "errored", "timed_out"))
  # files other files import/source or non-analysis helpers are not standalone scripts
  own <- length(oc) - n(non_script_oc)
  summary_line <- if (own == 0L) {
    "No standalone analysis scripts were run (all listed files are helper/imported modules, non-analysis files, or empty)."
  } else {
    sprintf("%d of %d script%s %s run: %d without an error, %d with an error, %d still running at the time limit.",
            ran, own, if (own == 1) "" else "s", if (ran == 1) "was" else "were",
            n("ran_ok"), n("errored"), n("timed_out"))
  }
  found <- c(summary_line,
             if (n("skipped_missing_inputs")) sprintf("Not run, because files they read are not in the package: %s.", names_of("skipped_missing_inputs")),
             if (n("dependency_unavailable")) sprintf("Not run, because a package they need could not be installed: %s.", names_of("dependency_unavailable")),
             if (n("not_parsed")) sprintf("Not run, because the code could not be read: %s.", names_of("not_parsed")),
             if (n("timed_out")) sprintf("Still running at the time limit: %s.", names_of("timed_out")),
             # metacheck's limit for all scripts together (#4, item 6)
             if (n("skipped_time_limit")) sprintf("Not run, because the time for all scripts together had run out: %s.",
                                                  names_of("skipped_time_limit")),
             if (n(manual_oc)) sprintf("Could not be tried here (not downloaded, sandbox/network/memory limit, or interactive): %s.",
                                       names_of(manual_oc)),
             if (n_code_miss > 0L) sprintf("%d additional code file%s could not be downloaded and %s not run.",
                                           n_code_miss, if (n_code_miss == 1L) "" else "s",
                                           if (n_code_miss == 1L) "was" else "were"),
             if (incomplete_list) "The repository listing is incomplete, so other scripts may exist.",
             if (length(opaque_arch) > 0L) sprintf("Contents of %d archive%s could not be listed completely (%s), so other scripts may exist.",
                                                   length(opaque_arch), if (length(opaque_arch) == 1L) "" else "s",
                                                   .tdc_list(.tdc_inline_code(opaque_arch), 3)),
             if (n(c("run_by_import", "run_by_source"))) sprintf("Not run on their own, because other files import or source them: %s.",
                                                                names_of(c("run_by_import", "run_by_source"))),
             if (length(errors)) "The scripts with an error, and the last line of their error:",
             errors)
  todo <- c(if (n("errored")) "Make each script run from the package as it is, and correct the errors.",
            if (n("skipped_missing_inputs")) "Add the files the scripts read, or say in the README where they can be found.",
            if (n("dependency_unavailable")) "List the packages the code needs, with their versions.",
            if (n("not_parsed")) "Correct the code so it can be read.",
            if (n(c("timed_out", "skipped_time_limit"))) "Say in the README how long the scripts take to run.",
            if (n(manual_oc) || n_code_miss > 0L || incomplete_list || length(opaque_arch) > 0L) "Download the package and check locally whether the remaining scripts run.")
  if (length(todo) > 1) todo <- paste0("- ", todo)
  status <- if (n(problem_oc)) {
    .tdc_sev(rules, "code-run-problem")
  } else if (n(manual_oc) || n_code_miss > 0L || incomplete_list || length(opaque_arch) > 0L || (own > 0L && ran == 0L)) {
    "manual"
  } else if (own == 0L || n("ran_ok") == 0L) {
    "na"
  } else "pass"
  report <- gsub("^(#+) ", "\\1## ", unlist(strsplit(paste(rp$report %||% character(0), collapse = "\n"), "\n")))
  list(item = .tdc_item("code_runs", "2", title, status, found, todo,
                        note = "Run by metacheck's reproducibility_check; its report shows the output of each script."),
       table = NULL,
       note = c("::: {.callout-note collapse=\"true\" title=\"reproducibility_check's report\"}", report, ":::"))
}

# -- zipped packages ------------------------------------------------------------------

# "Data packages should not be zipped before submission for RAPS": a package
# handed in as a zip, and archives or compressed files inside the package
# (including remote zip/tar containers peeked by repo_check), fail.
.tdc_check_zipped <- function(pkg, files, rules, listing_incomplete = FALSE) {
  title <- "Not zipped"
  local_arch <- files$path[files$ext %in% .tdc_archive_exts]
  rem_tbl <- .tdc_remote_archive_table(files)
  remote_arch <- rem_tbl$name
  n_arch <- length(local_arch) + nrow(rem_tbl)
  archives <- c(local_arch, remote_arch)
  if (!isTRUE(pkg$zipped) && n_arch == 0L) {
    if (isTRUE(listing_incomplete)) {
      return(list(item = .tdc_item("zipped", "2", title, "manual",
                                   "No archives were found in the listed files, but the repository listing is incomplete.",
                                   "Check the full repository locally to verify it holds no archives."),
                  table = NULL))
    }
    return(list(item = .tdc_item("zipped", "2", title, "pass", "The package is not zipped and holds no archives."),
                table = NULL))
  }
  all_in_one <- isTRUE(pkg$remote) && nrow(rem_tbl) == 1L && !length(local_arch) &&
    nrow(files) > 0L && "archive_url" %in% names(files) &&
    all(!is.na(files$archive_url) & nzchar(files$archive_url))
  is_single_compressed <- length(archives) > 0L &&
    all(grepl("\\.(gz|bz2|xz)$", archives, ignore.case = TRUE) &
          !grepl("\\.tar\\.(gz|bz2|xz)$", archives, ignore.case = TRUE))
  kind_word <- if (is_single_compressed) "compressed file" else "archive"
  one_fmt <- if (all_in_one) {
    fmt <- rem_tbl$format[[1]]
    if (!is.na(fmt) && nzchar(fmt) && fmt %in% c("zip", "tar", "tgz", "7z", "rar")) paste(fmt, "archive") else "archive"
  } else "archive"
  found <- c(
    if (isTRUE(pkg$zipped)) "The package was handed in as a zip.",
    if (all_in_one) sprintf("The repository holds the package as one %s: %s.", one_fmt, .tdc_inline_code(rem_tbl$name[[1]]))
    else if (n_arch > 0L) sprintf("The package holds %d %s%s: %s.", n_arch, kind_word,
                                  if (n_arch == 1L) "" else "s", .tdc_list(.tdc_inline_code(unique(archives)), 5))
  )
  list(item = .tdc_item("zipped", "2", title, .tdc_sev(rules, "package-zipped"), found,
                        "Hand in the folder, with its files unpacked.",
                        "Data packages should not be zipped before submission for RAPS."), table = NULL)
}

# -- 2.4 junk and temporary files -----------------------------------------------

# repo_check's junk files (useless_files), and junk beside a wrapper folder
# (`outer_junk`, see .tdc_package()): "problem" kinds fail, version control
# and editor settings warn.
.tdc_check_junk <- function(useless, outer_junk, rules, listing_incomplete = FALSE) {
  title <- "No junk or temporary files"
  u <- if (!is.null(useless) && nrow(useless)) data.frame(path = useless$file_path, kind = useless$kind) else
    data.frame(path = character(0), kind = character(0))
  if (length(outer_junk)) {
    u <- rbind(u, data.frame(path = outer_junk, kind = metacheck:::.useless_file_kind(sub("/$", "", outer_junk))))
  }
  if (!nrow(u)) {
    if (isTRUE(listing_incomplete)) {
      return(list(item = .tdc_item("junk", "2", title, "manual",
                                   "No junk or temporary files were found in the listed files, but the repository listing is incomplete.",
                                   "Check the full repository locally for junk or temporary files."),
                  table = NULL, findings = u))
    }
    return(list(item = .tdc_item("junk", "2", title, "pass", "The package has no junk or temporary files."),
                table = NULL, findings = u))
  }
  u$status <- ifelse(metacheck:::.useless_file_severity(u$kind) == "problem",
                     .tdc_sev(rules, "junk-problem"), .tdc_sev(rules, "junk-suggestion"))
  groups <- split(u, factor(u$kind, unique(u$kind)))
  tbl <- do.call(rbind, lapply(groups, function(g) {
    data.frame(Kind = g$kind[[1]],
               Files = sprintf("%s: %s", format(nrow(g), big.mark = ","), .tdc_list(.tdc_inline_code(g$path), 3)),
               Result = .tdc_result_words[[g$status[[1]]]], status = g$status[[1]])
  }))
  tbl <- tbl[order(match(tbl$status, .tdc_status_levels)), , drop = FALSE]
  rownames(tbl) <- NULL
  n_problem <- sum(u$status == .tdc_sev(rules, "junk-problem"))
  kinds <- vapply(groups, function(g) sprintf("%s %s", format(nrow(g), big.mark = ","), g$kind[[1]]), character(1))
  found <- sprintf("%s junk or temporary file%s: %s.", format(nrow(u), big.mark = ","), if (nrow(u) == 1) "" else "s",
                   paste(kinds, collapse = ", "))
  todo <- c(if (n_problem) "Remove these files before archiving.",
            if (any(u$status == .tdc_sev(rules, "junk-suggestion"))) "Keep version-control folders (.git) and editor settings (.idea, .vscode) only on purpose.")
  why <- if (n_problem) "Files the operating system or an editor adds, backups, temporary files and R history (which can hold passwords) do not belong in a data package."
  list(item = .tdc_item("junk", "2", title, .tdc_worst(u$status), found, todo, why),
       table = tbl[, setdiff(names(tbl), "status")], findings = u)
}
