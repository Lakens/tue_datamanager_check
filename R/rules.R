# Shared helpers of tue_datamanager_check: the rule files, the checklist rows
# and findings every check returns, and small text helpers.

# The rule files in data/, read once per run.
.tdc_rules <- function(mod_dir) {
  read <- function(f) jsonlite::fromJSON(file.path(mod_dir, "data", f),
                                         simplifyVector = FALSE)
  sev <- read("severity.json")
  formats <- read("formats.json")
  list(
    formats = formats$formats,
    open_formats = unlist(formats$open_formats$exts),
    layouts = read("layouts_tue.json")$layouts,
    components = read("components_tue.json")$components,
    readme = read("readme_tue.json"),
    personal = read("personal_data.json"),
    severity = unlist(sev$severity),
    limits = sev$limits,
    dir = mod_dir
  )
}

# The status a finding of kind `id` gives, from severity.json.
.tdc_sev <- function(rules, id) {
  s <- unname(rules$severity[id])
  if (is.na(s)) stop("No severity for '", id, "' in data/severity.json")
  s
}

# The status order, worst first; the worst status of an item's findings is the
# item's status.
.tdc_status_levels <- c("fail", "warn", "manual", "pass", "na")
.tdc_worst <- function(status) {
  status <- status[!is.na(status)]
  if (length(status) == 0) return("pass")
  .tdc_status_levels[min(match(status, .tdc_status_levels))]
}

# One checklist row. `section` is the section of the RDLC document
# ("1.1", "1.2", "1.3", "2"). What was found, what to do, why and a note are
# kept apart, for metacheck's checklist report; `detail` is all four in one
# text, as the module's own report shows it. Sentences are joined with a
# space; pieces that start with "- " become a list (markdown) after them.
.tdc_item <- function(id, section, title, status, found, todo = NULL, why = NULL, note = NULL) {
  one <- function(x) {
    x <- as.character(unlist(x))
    x <- x[!is.na(x) & nzchar(x)]
    bullet <- startsWith(x, "- ")
    out <- c(paste(x[!bullet], collapse = " "), paste(x[bullet], collapse = "\n"))
    paste(out[nzchar(out)], collapse = "\n\n")
  }
  parts <- c(one(found), one(todo), one(why), one(note))
  data.frame(item = id, section = section, title = title, status = status,
             found = parts[[1]], todo = parts[[2]], why = parts[[3]], note = parts[[4]],
             detail = paste(parts[nzchar(parts)], collapse = if (any(grepl("\n", parts))) "\n\n" else " "))
}

# The row of a check that stopped with an error (a file the readers cannot
# handle, or a mistake in the check): decide by hand, with the error, so the
# report still shows every other check. `what` names what failed when that
# is not the check itself (such as metacheck's data_check).
.tdc_check_failed <- function(id, section, title, error, what = "This check") {
  msg <- if (inherits(error, "condition")) conditionMessage(error) else as.character(error)
  msg <- sub("[.[:space:]]+$", "", trimws(gsub("[[:space:]]+", " ", paste(msg, collapse = " "))))
  msg <- .tdc_escape_md_text(msg)
  .tdc_item(id, section, title, "manual",
            sprintf("%s could not be completed, because of an error: %s.", what, msg),
            c("Check this by hand.",
              "Please report the error, with the package if you can share it, at https://github.com/Lakens/tue_datamanager_check/issues."))
}

# Findings: one row per file (or folder, or column) behind an item.
.tdc_findings <- function(item, path, problem, status) {
  if (length(path) == 0) {
    return(data.frame(item = character(0), path = character(0),
                      problem = character(0), status = character(0)))
  }
  data.frame(item = item, path = path, problem = problem, status = status)
}

# Folder and file names as the layout and component rules compare them:
# lower case, without a leading number ("1 ", "01_"), "&" as "and", and "_",
# "-" and "." as spaces ("3 Code & Script" -> "code and script", "Fig.1" ->
# "fig 1").
.tdc_norm_name <- function(x) {
  x <- tolower(x)
  x <- sub("^[0-9]+[[:space:]._-]*", "", x)
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[_.-]+", " ", x)
  trimws(gsub("[[:space:]]+", " ", x))
}

# TRUE for each x that matches any of the regular expressions in `patterns`
# (case-insensitive, Perl syntax, as the rule files are written).
.tdc_match_any <- function(x, patterns) {
  if (length(x) == 0) return(logical(0))
  hit <- rep(FALSE, length(x))
  for (p in unlist(patterns)) {
    hit <- hit | grepl(p, x, ignore.case = TRUE, perl = TRUE)
  }
  hit
}

# "a, b, c and 4 more"
.tdc_list <- function(x, n = 5) {
  x <- unique(x[!is.na(x)])
  if (length(x) <= n) return(paste(x, collapse = ", "))
  paste0(paste(x[seq_len(n)], collapse = ", "), " and ", length(x) - n, " more")
}

# Extensions of binary/document containers that .tdc_read_text() must never
# decode as plain text (e.g. ReadMe.pdf or README.docx).
.tdc_binary_exts <- c(
  "pdf", "doc", "docx", "odt", "rtf", "xls", "xlsx", "xlsm", "ppt", "pptx",
  "zip", "tar", "gz", "tgz", "bz2", "xz", "7z", "rar",
  "png", "jpg", "jpeg", "gif", "bmp", "tif", "tiff", "webp",
  "mp4", "mov", "avi", "mkv", "wav", "mp3", "flac",
  "mat", "rds", "rda", "rdata", "sav", "zsav", "por", "dta", "sas7bdat", "parquet", "feather", "fst"
)

# TRUE when raw bytes start with a known binary/document container signature
# (PDF, ZIP/DOCX/XLSX/ODT, OLE2/DOC, RTF, GZIP, PNG, JPEG, GIF, ELF, 7z, RAR,
# BZIP2, XZ, WEBP). Preserves UTF-16 plain text files, which legitimately
# contain NUL bytes.
.tdc_is_binary_bytes <- function(raw) {
  n <- length(raw)
  if (n == 0L) return(FALSE)
  starts <- function(sig) n >= length(sig) && all(raw[seq_along(sig)] == as.raw(sig))
  starts(c(0x25, 0x50, 0x44, 0x46)) ||                       # %PDF
    starts(c(0x50, 0x4b, 0x03, 0x04)) ||                     # PK.. (ZIP/DOCX/XLSX/ODT)
    starts(c(0x50, 0x4b, 0x05, 0x06)) ||                     # empty ZIP
    starts(c(0xd0, 0xcf, 0x11, 0xe0, 0xa1, 0xb1, 0x1a, 0xe1)) || # OLE2 (.doc/.xls)
    starts(c(0x7b, 0x5c, 0x72, 0x74, 0x66)) ||               # {\rtf
    starts(c(0x1f, 0x8b)) ||                                 # GZIP
    starts(c(0x89, 0x50, 0x4e, 0x47)) ||                     # PNG
    starts(c(0xff, 0xd8, 0xff)) ||                           # JPEG
    starts(c(0x47, 0x49, 0x46, 0x38, 0x37, 0x61)) ||         # GIF87a
    starts(c(0x47, 0x49, 0x46, 0x38, 0x39, 0x61)) ||         # GIF89a
    starts(c(0x7f, 0x45, 0x4c, 0x46)) ||                     # ELF
    starts(c(0x37, 0x7a, 0xbc, 0xaf, 0x27, 0x1c)) ||         # 7z
    starts(c(0x52, 0x61, 0x72, 0x21)) ||                     # RAR
    starts(c(0x42, 0x5a, 0x68)) ||                           # BZIP2
    starts(c(0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00)) ||         # XZ
    (n >= 12L && starts(c(0x52, 0x49, 0x46, 0x46)) &&
       all(raw[9:12] == as.raw(c(0x57, 0x45, 0x42, 0x50))))  # RIFF....WEBP
}

# TRUE when a decoded UTF-8 string looks like binary garbage (contains NUL or
# excessive non-whitespace C0 control characters).
.tdc_is_binary_text <- function(txt) {
  if (is.null(txt) || length(txt) != 1L || is.na(txt)) return(TRUE)
  if (!nzchar(txt)) return(FALSE)
  b <- charToRaw(txt)
  if (!length(b)) return(FALSE)
  if (any(b == as.raw(0x00))) return(TRUE)
  ctrl <- (b < as.raw(0x20) & !(b %in% as.raw(c(0x09, 0x0a, 0x0c, 0x0d)))) | b == as.raw(0x7f)
  n_ctrl <- sum(ctrl)
  n_ctrl > 0L && (length(b) < 64L || (n_ctrl / length(b)) > 0.02)
}

# Decode raw bytes as UTF-16LE/BE (BOM-prefixed or BOM-less alternating NULs)
# or UTF-8 (stripping an optional UTF-8 BOM), falling back to Latin-1. Returns
# NULL when non-UTF-16 bytes contain NULs or excessive control characters
# (rejecting unrecognized binary files disguised as plain-text READMEs).
.tdc_decode_text_bytes <- function(raw) {
  n <- length(raw)
  if (n == 0L) return("")
  # UTF-16LE BOM (FF FE) or UTF-16BE BOM (FE FF)
  if (n >= 2L && raw[[1]] == as.raw(0xff) && raw[[2]] == as.raw(0xfe)) {
    body <- if (n > 2L) raw[3:n] else raw(0)
    if (length(body) %% 2L == 1L) body <- body[-length(body)]
    txt <- tryCatch(iconv(list(body), from = "UTF-16LE", to = "UTF-8", sub = ""), error = function(e) NULL)
    if (!is.null(txt) && length(txt) == 1L && !is.na(txt)) {
      return(if (.tdc_is_binary_text(txt)) NULL else txt)
    }
  }
  if (n >= 2L && raw[[1]] == as.raw(0xfe) && raw[[2]] == as.raw(0xff)) {
    body <- if (n > 2L) raw[3:n] else raw(0)
    if (length(body) %% 2L == 1L) body <- body[-length(body)]
    txt <- tryCatch(iconv(list(body), from = "UTF-16BE", to = "UTF-8", sub = ""), error = function(e) NULL)
    if (!is.null(txt) && length(txt) == 1L && !is.na(txt)) {
      return(if (.tdc_is_binary_text(txt)) NULL else txt)
    }
  }
  # BOM-less UTF-16LE / UTF-16BE heuristic (even length, >= 4 bytes, >30% NULs
  # concentrated in odd or even positions)
  if (n >= 4L && n %% 2L == 0L && any(raw == as.raw(0))) {
    odd_nul <- mean(raw[seq(1L, n, by = 2L)] == as.raw(0))
    even_nul <- mean(raw[seq(2L, n, by = 2L)] == as.raw(0))
    enc <- if (even_nul > 0.3 && odd_nul < 0.1) "UTF-16LE"
           else if (odd_nul > 0.3 && even_nul < 0.1) "UTF-16BE"
           else NULL
    if (!is.null(enc)) {
      txt <- tryCatch(iconv(list(raw), from = enc, to = "UTF-8", sub = ""), error = function(e) NULL)
      if (!is.null(txt) && length(txt) == 1L && !is.na(txt)) {
        return(if (.tdc_is_binary_text(txt)) NULL else txt)
      }
    }
  }
  # Strip optional UTF-8 BOM (EF BB BF)
  if (n >= 3L && all(raw[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- if (n > 3L) raw[4:n] else raw(0)
  }
  if (!length(raw)) return("")
  # Non-UTF-16 binary guard: plain-text files never contain NUL bytes or a
  # significant proportion of non-whitespace C0 control bytes.
  if (any(raw == as.raw(0x00))) return(NULL)
  ctrl <- (raw < as.raw(0x20) & !(raw %in% as.raw(c(0x09, 0x0a, 0x0c, 0x0d)))) | raw == as.raw(0x7f)
  n_ctrl <- sum(ctrl)
  if (n_ctrl > 0L && (length(raw) < 64L || (n_ctrl / length(raw)) > 0.02)) return(NULL)
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  if (!validUTF8(txt)) txt <- iconv(txt, "latin1", "UTF-8", sub = "")
  if (is.null(txt) || is.na(txt) || .tdc_is_binary_text(txt)) return(NULL)
  txt
}

# The text of a local plain-text file, or NULL when it cannot be read or is a
# binary/container document (such as ReadMe.pdf or README.docx).
.tdc_read_text <- function(path, max_bytes = 2e6) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  ext <- tolower(tools::file_ext(path))
  if (nzchar(ext) && ext %in% .tdc_binary_exts) return(NULL)
  raw <- tryCatch(readBin(path, "raw", n = max_bytes), error = function(e) NULL)
  if (is.null(raw) || .tdc_is_binary_bytes(raw)) return(NULL)
  .tdc_decode_text_bytes(raw)
}

# The folder levels of a relative path ("a/b/c.csv" has 2).
.tdc_depth <- function(path) {
  lengths(regmatches(path, gregexpr("/", path, fixed = TRUE)))
}

# Render untrusted names/URLs/identifiers safely as Markdown inline code spans:
# replaces control characters/newlines with spaces, chooses a backtick delimiter
# strictly longer than any run of backticks in the string, and adds CommonMark
# space padding when needed so untrusted names can never break out of the span.
.tdc_inline_code <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s)) return("``")
    s <- gsub("[[:cntrl:]]+", " ", s)
    m <- regmatches(s, gregexpr("`+", s, perl = TRUE))[[1]]
    n <- if (length(m)) max(nchar(m)) else 0L
    delim <- strrep("`", n + 1L)
    pad <- startsWith(s, "`") || endsWith(s, "`") ||
      (nzchar(s) && (startsWith(s, " ") || endsWith(s, " ")))
    if (pad) paste0(delim, " ", s, " ", delim) else paste0(delim, s, delim)
  }, character(1), USE.NAMES = FALSE)
}

# Escape untrusted plain text (quotes, error messages, extracted labels) for
# safe interpolation into Pandoc/Quarto Markdown outside code spans: strips
# control characters and neutralises HTML angle brackets, backticks and
# Markdown link/bracket delimiters.
.tdc_escape_md_text <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s)) return("")
    s <- gsub("[[:cntrl:]]+", " ", s)
    s <- gsub("<", "&lt;", s, fixed = TRUE)
    s <- gsub(">", "&gt;", s, fixed = TRUE)
    s <- gsub("`", "\\`", s, fixed = TRUE)
    s <- gsub("[", "\\[", s, fixed = TRUE)
    gsub("]", "\\]", s, fixed = TRUE)
  }, character(1), USE.NAMES = FALSE)
}

# Strip query parameters and fragments from a provenance URL before displaying
# it in a report, so tokens or secrets in a URL query are never echoed.
.tdc_clean_url <- function(url) {
  if (is.null(url) || length(url) != 1L || is.na(url)) return("")
  sub("[?#].*$", "", gsub("[[:cntrl:]]+", "", as.character(url)))
}
