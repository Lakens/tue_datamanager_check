# Section 1.2 of the RDLC document: the README (SPECIFICATION.md, section 1.2).
#
# - README existence: a README at the top of the package, as TXT or MD.
# - README content against the TU/e README template (Zenodo
#   10.5281/zenodo.19692008): judged per template line by the LLM (a local
#   Ollama model only), else by matching headings and labels; plus rule-based
#   checks for template help text, contacts, the file inventory, ORCIDs and
#   CRediT roles.
# - A revised README in the template's structure, written by the LLM.

.tdc_email_re <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
.tdc_orcid_re <- "(?:https?://orcid\\.org/)?[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9Xx]"
.tdc_doi_re <- "10\\.[0-9]{4,9}/[^[:space:]\"<>]+"
.tdc_url_re <- "https?://[^[:space:]\"<>)\\]]+"

# -- the LLM: a local Ollama model only ---------------------------------------

# TRUE when metacheck's model is a local Ollama model: "ollama/<model>"
# (metacheck's Ollama route, at OLLAMA_BASE_URL), or "vllm/<model>" pointed at
# OLLAMA_BASE_URL, as the SURF server sets it.
.tdc_local_llm <- function() {
  model <- metacheck::llm_model()
  if (is.null(model) || !nzchar(model)) return(FALSE)
  if (grepl("^ollama", model)) return(TRUE)
  if (startsWith(model, "vllm/")) {
    base <- getOption("metacheck.llm.vllm.base_url", "")
    ollama <- Sys.getenv("OLLAMA_BASE_URL")
    return(nzchar(ollama) && startsWith(base, ollama))
  }
  FALSE
}

# One LLM call, with metacheck's LLM switched on for this call only, and only
# on a local model. Returns NULL (with the reason as attribute "why") when it
# cannot or does not answer.
.tdc_llm <- function(text, prompt, type = NULL, params = list()) {
  if (!.tdc_local_llm()) {
    return(structure(list(), why = sprintf("the LLM is not a local Ollama model (it is set to '%s'); set llm_model('ollama/qwen3.5:4b')", metacheck::llm_model())))
  }
  before <- metacheck::llm_use()
  metacheck::llm_use(TRUE)
  on.exit(metacheck::llm_use(before), add = TRUE)
  ans <- tryCatch(metacheck::llm(text, prompt, type = type, params = params), error = function(e) e)
  if (inherits(ans, "error")) return(structure(list(), why = "the local AI model did not return an answer"))
  ans
}

# -- README existence -------------------------------------------------------

# The README: at the top of the package, as TXT or MD (or without an
# extension), else any README in a subfolder or inside a local nested zip
# (`members`). Separates placement status (top-level TXT/MD) from readable
# content selection so a top-level README.pdf does not block inspection of a
# readable docs/README.md, and skips binary zip members before extraction.
# NULL when there is none.
.tdc_find_readme <- function(files, members = NULL, budget = NULL) {
  is_readme <- files$doc_role %in% "readme"
  cand <- if (any(is_readme)) {
    f <- files[is_readme, c("path", "ext", "location"), drop = FALSE]
    f$size <- if ("size" %in% names(files)) files$size[is_readme] else rep(NA_real_, nrow(f))
    f$zip <- rep(NA_character_, nrow(f))
    f$member <- rep(NA_character_, nrow(f))
    f$from_zip <- rep(FALSE, nrow(f))
    f
  } else NULL
  if (!is.null(members) && is.data.frame(members) && nrow(members) && "doc_role" %in% names(members)) {
    m_rd <- members$doc_role %in% "readme"
    if (any(m_rd)) {
      m <- members[m_rd, c("path", "ext", "location", "zip", "member"), drop = FALSE]
      m$size <- if ("size" %in% names(members)) members$size[m_rd] else rep(NA_real_, nrow(m))
      m$from_zip <- rep(TRUE, nrow(m))
      m <- m[, c("path", "ext", "location", "size", "zip", "member", "from_zip"), drop = FALSE]
      cand <- if (is.null(cand)) m else rbind(cand, m)
    }
  }
  if (is.null(cand) || !nrow(cand)) return(NULL)
  cand$at_top <- !grepl("/", cand$path)
  cand$text_format <- cand$ext %in% c("txt", "md", "markdown", "")
  # Placement ordering: top+text first, then top, then non-zip, then text
  cand_place <- cand[order(!(cand$at_top & cand$text_format), !cand$at_top, cand$from_zip, !cand$text_format), , drop = FALSE]
  best <- cand_place[1, , drop = FALSE]
  # Content ordering: iterate ordered plain-text candidates until one actually
  # decodes to non-empty, non-LFS text (so an unavailable, empty, binary-
  # disguised or LFS-pointer README.md does not hide a readable docs/README.txt).
  cand_text <- cand[order(!cand$text_format, !cand$at_top, cand$from_zip), , drop = FALSE]
  mc_ns <- asNamespace("metacheck")
  lfs_fn <- if (exists(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)) {
    get(".lfs_pointer_size", envir = mc_ns, inherits = FALSE)
  } else NULL
  content <- cand_text[1, , drop = FALSE]
  loc <- NA_character_
  for (i in seq_len(nrow(cand_text))) {
    if (!isTRUE(cand_text$text_format[[i]])) break
    row_i <- cand_text[i, , drop = FALSE]
    loc_i <- row_i$location[[1]]
    if ((is.na(loc_i) || !nzchar(loc_i) || !file.exists(loc_i)) && isTRUE(row_i$from_zip[[1]])) {
      loc_i <- .tdc_local_copy(row_i, max_bytes = 2e6, budget = budget) %||% NA_character_
    }
    if (is.na(loc_i) || !nzchar(loc_i) || !file.exists(loc_i)) next
    if (!is.null(lfs_fn)) {
      lfs_sz <- tryCatch(lfs_fn(loc_i), error = function(e) NA_real_)
      if (length(lfs_sz) && !is.na(lfs_sz[[1]])) next
    }
    txt_i <- .tdc_read_text(loc_i)
    if (!is.null(txt_i) && nzchar(trimws(txt_i))) {
      content <- row_i
      loc <- loc_i
      break
    }
  }
  list(path = best$path[[1]],
       content_path = content$path[[1]],
       all_paths = cand_place$path,
       n_found = nrow(cand_place),
       location = loc,
       ok = best$at_top[[1]] && best$text_format[[1]],
       at_top = best$at_top[[1]], text_format = best$text_format[[1]])
}

.tdc_check_readme_exists <- function(readme, rules, listing_incomplete = FALSE) {
  title <- "README at the top (TXT or MD)"
  if (is.null(readme)) {
    if (isTRUE(listing_incomplete)) {
      return(.tdc_item("readme_exists", "1.2", title, "manual",
                       "No README was found in the files listed, but the repository listing is incomplete.",
                       "Check the repository directly to verify that a README.txt or README.md is at the top."))
    }
    return(.tdc_item("readme_exists", "1.2", title, .tdc_sev(rules, "readme-missing"),
                     "The package has no README.", "Add a README.txt or README.md at the top.",
                     "It is the first file others open to understand the package."))
  }
  if (readme$ok) {
    other <- readme$content_path %||% readme$path
    return(.tdc_item("readme_exists", "1.2", title, "pass",
                     paste0(sprintf("%s is at the top of the package.", .tdc_inline_code(readme$path)),
                            if (!identical(other, readme$path))
                              sprintf(" It holds no text that could be read, so the checks of the README's content read %s.",
                                      .tdc_inline_code(other)))))
  }
  if (isTRUE(listing_incomplete)) {
    found_msg <- if ((readme$n_found %||% 1L) > 1L) {
      sprintf("No plain-text or Markdown README was found at the top of the listed files (found: %s), and the repository listing is incomplete.",
              .tdc_list(.tdc_inline_code(readme$all_paths), 5))
    } else {
      problems <- c(if (!readme$at_top) "not at the top of the package",
                    if (!readme$text_format) "not plain text or Markdown")
      sprintf("The listed README (%s) is %s, and the repository listing is incomplete.",
              .tdc_inline_code(readme$path), paste(problems, collapse = " and "))
    }
    return(.tdc_item("readme_exists", "1.2", title, "manual", found_msg,
                     "Check the repository directly to verify that a README.txt or README.md is at the top."))
  }
  if ((readme$n_found %||% 1L) > 1L) {
    return(.tdc_item("readme_exists", "1.2", title, .tdc_sev(rules, "readme-not-top-or-text"),
                     sprintf("No plain-text or Markdown README was found at the top of the package (found: %s).",
                             .tdc_list(.tdc_inline_code(readme$all_paths), 5)),
                     "Put a README.txt or README.md at the top."))
  }
  problems <- c(if (!readme$at_top) "not at the top of the package",
                if (!readme$text_format) "not plain text or Markdown")
  .tdc_item("readme_exists", "1.2", title, .tdc_sev(rules, "readme-not-top-or-text"),
            sprintf("The only README (%s) is %s.", .tdc_inline_code(readme$path), paste(problems, collapse = " and ")),
            "Put a README.txt or README.md at the top.")
}

# -- the TU/e template --------------------------------------------------------

# The template's lines: section, id, label, required.
.tdc_template_lines <- function(rules) {
  do.call(rbind, lapply(rules$readme$sections, function(s) {
    data.frame(section = s$id, section_title = s$title, section_hint = s$hint,
               id = vapply(s$fields, function(f) f$id, character(1)),
               label = vapply(s$fields, function(f) f$label, character(1)),
               required = vapply(s$fields, function(f) isTRUE(f$required), logical(1)))
  }))
}

# The template lines judged by the LLM: data.frame(id, status, evidence) with
# status "filled", "empty" or "missing"; an empty list (with attribute "why")
# without an answer.
.tdc_template_ai <- function(text, lines, template) {
  prompt <- paste(
    "You check the README of a research data package against the TU/e README template.",
    "For EVERY template line in the list, decide whether the README gives that information,",
    "under any heading or wording, in any language:",
    "'filled' = the README gives real information for it;",
    "'empty' = the README has the line or heading, but nothing real in it (left empty, or only",
    "template help text such as <...> or [NAME]);",
    "'missing' = the README does not give this information at all.",
    "For 'filled', copy a short quote (at most 15 words) from the README as evidence; otherwise leave evidence empty.",
    "Judge only from the README. Answer for every id in the list, using the ids exactly as given.")
  listing <- paste(sprintf("%s | %s | %s", lines$id, lines$section_hint, lines$label), collapse = "\n")
  input <- paste0("THE TU/e README TEMPLATE (what each line asks for):\n", template,
                  "\n\nTEMPLATE LINES TO JUDGE (id | section | line):\n", listing,
                  "\n\nREADME:\n", substr(text, 1, 40000))
  tp <- ellmer::type_object(lines = ellmer::type_array(ellmer::type_object(
    id = ellmer::type_string("the template line id, exactly as given"),
    status = ellmer::type_enum(c("filled", "empty", "missing"), "whether the README gives this information"),
    evidence = ellmer::type_string("a short quote from the README for 'filled', else empty"))))
  ans <- .tdc_llm(input, prompt, tp)
  if (!length(ans) || !"lines.id" %in% names(ans)) return(structure(list(), why = attr(ans, "why") %||% "the LLM gave no answer"))
  data.frame(id = as.character(ans$lines.id), status = as.character(ans$lines.status),
             evidence = as.character(ans$lines.evidence))
}

# For each data folder at the top: does the README have data-specific
# information (section 5: variable list, missing data codes) for it?
.tdc_section5_ai <- function(text, data_folders) {
  if (!length(data_folders)) return(data.frame(folder = character(0), has_section = logical(0)))
  prompt <- paste(
    "You check the README of a research data package. The TU/e README template asks for a section",
    "'DATA-SPECIFIC INFORMATION FOR: [FILENAME]' (a variable list with units, and missing data codes)",
    "for each dataset, folder or file. For EVERY folder in the list, say whether the README gives such",
    "data-specific information for that folder or for the data files in it. Judge only from the README.")
  input <- paste0("DATA FOLDERS:\n", paste(data_folders, collapse = "\n"),
                  "\n\nREADME:\n", substr(text, 1, 40000))
  tp <- ellmer::type_object(datasets = ellmer::type_array(ellmer::type_object(
    folder = ellmer::type_string("the folder, exactly as given"),
    has_section = ellmer::type_boolean("whether the README has data-specific information for it"))))
  ans <- .tdc_llm(input, prompt, tp)
  if (!length(ans) || !"datasets.folder" %in% names(ans)) return(NULL)
  data.frame(folder = as.character(ans$datasets.folder), has_section = as.logical(ans$datasets.has_section))
}

# The template lines judged by matching headings and labels (without a local
# LLM): data.frame(id, status, evidence, has_placeholder).
.tdc_template_rules <- function(text, rules) {
  lines_txt <- strsplit(text, "\r?\n")[[1]]
  all_field_pats <- unlist(lapply(rules$readme$sections, function(s) {
    lapply(s$fields, function(f) f$match)
  }))
  ph_pats <- rules$readme$placeholders %||% character(0)
  has_explicit_ph <- function(s) {
    nzchar(s) && (grepl("\\[\\s*TO\\s+ADD\\b", s, ignore.case = TRUE, perl = TRUE) ||
                    (length(ph_pats) && any(.tdc_match_any(s, ph_pats))))
  }
  is_label_or_heading <- function(s) {
    if (grepl("^\\s*[0-9]+\\.\\s+[A-Z]", s, perl = TRUE) ||
        grepl("^\\s*#{1,6}\\s+", s, perl = TRUE) ||
        grepl("^\\s*[=-]{3,}\\s*$", s, perl = TRUE)) {
      return(TRUE)
    }
    # Indented continuation lines (e.g. "  Files at the top: README.md" under
    # "File List or folder tree :") count as continuation content unless they
    # match an explicit template field pattern.
    if (grepl("^[ \\t]{2,}", s, perl = TRUE)) {
      return(any(.tdc_match_any(s, all_field_pats)))
    }
    grepl("^\\s*(?:[-*+•]\\s*)?(?![^:\\s]+/:)[A-Za-z][^:]{1,90}:", s, perl = TRUE)
  }
  out <- lapply(rules$readme$sections, function(s) {
    lapply(s$fields, function(f) {
      hit <- which(.tdc_match_any(lines_txt, f$match))
      has_ph <- FALSE
      status <- if (!length(hit)) "missing" else {
        line <- lines_txt[hit[[1]]]
        raw_after <- if (grepl(":", line, fixed = TRUE)) trimws(sub("^[^:]*:", "", line)) else ""
        after <- trimws(gsub("<[^>]*>|\\[[^]]*\\]", "", raw_after))
        if (nchar(after) < 2L && has_explicit_ph(raw_after)) {
          has_ph <- TRUE
          "empty"
        } else {
          # Scan up to 2 continuation lines, stopping before the next field label
          # or section heading so an adjacent filled field (e.g. ORCID after an
          # empty Name : [TO ADD]) is never attributed to this field.
          nxt_raw <- lines_txt[seq(hit[[1]] + 1, length.out = min(2, length(lines_txt) - hit[[1]]))]
          cont <- character(0)
          for (nl in nxt_raw) {
            if (is_label_or_heading(nl)) break
            nl_stripped <- trimws(gsub("<[^>]*>|\\[[^]]*\\]", "", nl))
            if (nchar(nl_stripped) < 2L && has_explicit_ph(nl)) {
              has_ph <- TRUE
              break
            }
            cont <- c(cont, nl_stripped)
          }
          filled <- (grepl(":", line, fixed = TRUE) && nchar(after) >= 2) ||
            (!has_ph && any(nchar(cont) >= 2))
          if (filled) "filled" else "empty"
        }
      }
      data.frame(id = f$id, status = status,
                 evidence = if (length(hit) && status == "filled") trimws(lines_txt[hit[[1]]]) else "",
                 has_placeholder = has_ph)
    })
  })
  do.call(rbind, unlist(out, recursive = FALSE))
}

# -- all README checks --------------------------------------------------------

# `files` and `folders` as in the module; `pkg_info` is a text describing the
# package for the revised README; `revised_file` is where to write it.
# Returns list(items, sections, found_sections, revised).
.tdc_check_readme <- function(readme, files, folders, rules, pkg_info, revised_file,
                              struct_files = files, listing_incomplete = FALSE, pkg_path = NULL) {
  items <- list(.tdc_check_readme_exists(readme, rules, listing_incomplete = listing_incomplete))
  none <- list(items = do.call(rbind, items), sections = NULL,
               found_sections = character(0), revised = NULL)
  if (is.null(readme)) return(none)
  text <- .tdc_read_text(readme$location)
  if (is.null(text) || !nzchar(trimws(text))) {
    items[[2]] <- .tdc_item("readme_template", "1.2", "README follows the TU/e template", "manual",
                            "The README could not be read here (it is not a local text file), so its content was not checked.",
                            "Check the README against the TU/e template by hand.")
    none$items <- do.call(rbind, items)
    return(none)
  }
  lines <- .tdc_template_lines(rules)
  lines_txt <- strsplit(text, "\r?\n")[[1]]

  # the template, judged per line: the LLM, else headings and labels
  template <- paste(readLines(file.path(rules$dir, "data", "README_Template_TUe.txt"),
                              warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ai <- .tdc_template_ai(text, lines, template)
  ai_why <- attr(ai, "why")
  method <- if (is.data.frame(ai)) {
    sprintf("Judged by the LLM (%s).", metacheck::llm_model())
  } else if (!.tdc_local_llm()) {
    sprintf("Judged by matching headings and labels, because %s.",
            .tdc_short_quote(ai_why %||% "no local AI model is configured", 200))
  } else {
    "Judged by matching headings and labels, because the local AI model did not return an answer."
  }
  judged <- .tdc_template_rules(text, rules)
  explicit_ph <- judged$has_placeholder %in% TRUE
  if (is.data.frame(ai)) {
    ai <- ai[ai$id %in% lines$id & ai$status %in% c("filled", "empty", "missing"), , drop = FALSE]
    ai <- ai[!duplicated(ai$id), , drop = FALSE]
    use_ai <- judged$id %in% ai$id
    label_absent <- judged$status == "missing"
    judged[use_ai, c("status", "evidence")] <- ai[match(judged$id[use_ai], ai$id), c("status", "evidence")]
    # a line can only be left empty when it is there: when its label is not
    # in the README, the model's "empty" is "missing"
    judged$status[label_absent & judged$status == "empty"] <- "missing"
    # explicit template placeholders ([TO ADD], <...>, TODO) must never be
    # promoted to "filled" by AI output
    judged$status[explicit_ph] <- "empty"
    # evidence is a quote for a filled line only
    judged$evidence[judged$status != "filled"] <- ""
  }
  # The summary is also filled when the README has NO explicit summary line
  # (`status == "missing"` and not an explicit placeholder) and its first
  # introductory paragraph after its title is a description of at least 20
  # words (a 4B model misses an unlabelled first paragraph).
  is_summary <- judged$id == "summary"
  if (any(is_summary) && judged$status[is_summary] == "missing" && !any(explicit_ph[is_summary])) {
    first_para <- .tdc_intro_paragraph(text)
    if (nzchar(first_para) && lengths(strsplit(first_para, " "))[[1]] >= 20) {
      judged$status[is_summary] <- "filled"
      judged$evidence[is_summary] <- substr(first_para, 1, 100)
    }
  }
  judged$has_placeholder <- NULL
  lines <- merge(lines, judged, by = "id", sort = FALSE)
  lines <- lines[order(match(lines$section, vapply(rules$readme$sections, function(s) s$id, character(1)))), ]
  sections <- do.call(rbind, lapply(split(lines, factor(lines$section, unique(lines$section))), function(s) {
    data.frame(section = s$section_hint[[1]], id = s$section[[1]],
               found = any(s$status != "missing"),
               missing = paste(s$label[s$required & s$status == "missing"], collapse = "; "),
               empty = paste(s$label[s$required & s$status == "empty"], collapse = "; "))
  }))
  data_folders <- folders[!grepl("/", folders) &
                            vapply(folders, function(f) any(startsWith(files$path[files$data_type %in% "data"], paste0(f, "/"))), logical(1))]
  s5 <- if (is.data.frame(ai)) .tdc_section5_ai(text, data_folders) else NULL
  no_s5 <- if (!is.null(s5)) s5$folder[!s5$has_section & s5$folder %in% data_folders] else character(0)
  n_missing <- sum(lines$required & lines$status == "missing")
  n_empty <- sum(lines$required & lines$status == "empty")
  t_problem <- n_missing > 0 || n_empty > 0 || length(no_s5) > 0
  items[[length(items) + 1]] <- .tdc_item(
    "readme_template", "1.2", "README follows the TU/e template",
    if (t_problem) .tdc_sev(rules, "readme-template") else "pass",
    found = c(sprintf("The README has %d of the template's %d sections; %d of its %d required lines are filled in, %d are missing and %d are left empty.",
                      sum(sections$found), nrow(sections), sum(lines$required & lines$status == "filled"),
                      sum(lines$required), n_missing, n_empty),
              if (length(no_s5)) sprintf("No data-specific information (section 5) for: %s.", paste(.tdc_inline_code(no_s5), collapse = ", "))),
    todo = c(if (n_missing + n_empty > 0) sprintf("Fill in the %s lines (see the table).",
                                                    if (n_missing && n_empty) "missing and empty" else if (n_missing) "missing" else "empty"),
             if (length(no_s5)) "Add a section 5 (data-specific information) for each data folder."),
    note = c(if (t_problem) "The template (10.5281/zenodo.19692008) is a recommendation; not all fields may apply.", method))

  # template help text left in
  # Markdown code (``` blocks and `inline` code) holds commands and paths
  # such as models/<hash>/, not template help text, so it is not searched
  prose <- .tdc_strip_fences(text)
  prose <- gsub("`[^`\n]*`", " ", prose, perl = TRUE)
  ph <- unique(unlist(lapply(rules$readme$placeholders, function(p) {
    regmatches(prose, gregexpr(p, prose, perl = TRUE, ignore.case = TRUE))[[1]]
  })))
  items[[length(items) + 1]] <- .tdc_item(
    "readme_template_text", "1.2", "No template help text left in the README",
    if (length(ph)) .tdc_sev(rules, "readme-template-text") else "pass",
    if (length(ph)) sprintf("The README still has template help text: %s.", .tdc_list(.tdc_inline_code(substr(ph, 1, 60)), 5))
    else "No template help text (<…>, [NAME], [YYYY-MM-DD], TODO, lorem ipsum) found.",
    if (length(ph)) "Replace it with the real information, or remove the line.")

  # contacts: at least two e-mail addresses on or under the Contacts line
  at <- which(grepl("^\\s*(?:[-*+•#]+\\s*)?contacts?\\b", lines_txt, ignore.case = TRUE, perl = TRUE))
  block <- if (length(at)) {
    i <- at[[1]]
    nxt <- lines_txt[seq(i + 1, length.out = min(5, length(lines_txt) - i))]
    stop_at <- which(grepl("^\\s*(?:[-*+•#]+\\s*)?[A-Za-z][A-Za-z /()-]{2,40}:", nxt, perl = TRUE) & !grepl(.tdc_email_re, nxt))
    c(lines_txt[[i]], if (length(stop_at)) nxt[seq_len(stop_at[[1]] - 1)] else nxt)
  } else character(0)
  contacts <- unique(tolower(unlist(regmatches(block, gregexpr(.tdc_email_re, block, perl = TRUE)))))
  min_c <- rules$limits$min_contacts
  items[[length(items) + 1]] <- .tdc_item(
    "readme_contacts", "1.2", "At least two contacts",
    if (length(contacts) >= min_c) "pass" else .tdc_sev(rules, "readme-contacts"),
    if (!length(at)) "The README has no Contacts line."
    else if (length(contacts) >= min_c) sprintf("Contacts: %s.", paste(.tdc_inline_code(contacts), collapse = ", "))
    else sprintf("The Contacts line gives %d e-mail address%s.", length(contacts), if (length(contacts) == 1) "" else "es"),
    if (length(contacts) < min_c) "Add at least two contacts for the data package, with their e-mail addresses, as the TU/e template asks.")

  # file inventory: the README names the top folders and files (using the same
  # collapsed structural view as `folders` so top-level archives are included)
  top <- unique(c(folders[!grepl("/", folders)], struct_files$path[!grepl("/", struct_files$path)]))
  top <- top[!grepl("^(read[ _.-]?me|licen[cs]e|copying)(\\.[a-z]+)?$", top, ignore.case = TRUE)]
  low <- tolower(text)
  named <- vapply(top, function(x) {
    grepl(tolower(x), low, fixed = TRUE) ||
      grepl(.tdc_norm_name(tools::file_path_sans_ext(x)), .tdc_norm_name(low), fixed = TRUE)
  }, logical(1))
  share <- if (length(top)) mean(named) else 1
  fl_ok <- share >= rules$limits$min_file_list_coverage
  fl_status <- if (!fl_ok) .tdc_sev(rules, "readme-file-list") else if (isTRUE(listing_incomplete)) "manual" else "pass"
  fl_found <- sprintf("The README names %d of the %d %stop-level folders and files (%.0f%%)%s",
                      sum(named), length(top), if (isTRUE(listing_incomplete)) "listed " else "", 100 * share,
                      if (any(!named)) sprintf("; not named: %s.", .tdc_list(.tdc_inline_code(top[!named]), 8)) else ".")
  if (fl_ok && isTRUE(listing_incomplete)) {
    fl_found <- paste(fl_found, "The repository listing is incomplete, so other top-level items may exist.")
  }
  fl_todo <- if (!fl_ok) {
    "Describe the folders and files that are not named in the README."
  } else if (isTRUE(listing_incomplete)) {
    "Check the full repository locally to verify every top-level file and folder is named in the README."
  }
  items[[length(items) + 1]] <- .tdc_item(
    "readme_file_list", "1.2", "The README names the files and folders",
    fl_status, fl_found, fl_todo)

  # ORCIDs: form and check digit (metacheck's check_orcid(), no lookup online)
  orcids <- unique(regmatches(text, gregexpr(.tdc_orcid_re, text, perl = TRUE))[[1]])
  bad_orcid <- orcids[!vapply(orcids, function(o) !isFALSE(suppressWarnings(metacheck::check_orcid(o))), logical(1))]
  items[[length(items) + 1]] <- .tdc_item(
    "readme_orcid", "1.2", "ORCIDs are valid",
    if (length(bad_orcid)) .tdc_sev(rules, "readme-orcid") else if (length(orcids)) "pass" else "na",
    if (length(bad_orcid)) sprintf("Not a valid ORCID (wrong form or check digit): %s.", paste(.tdc_inline_code(bad_orcid), collapse = ", "))
    else if (length(orcids)) sprintf("%d ORCID%s, all valid.", length(orcids), if (length(orcids) == 1) "" else "s")
    else "The README gives no ORCID.",
    if (length(bad_orcid)) sprintf("Correct %s.", if (length(bad_orcid) == 1) "this ORCID" else "these ORCIDs"))

  # CRediT roles: only the 14 official roles
  role_lines <- lines_txt[grepl("credit\\s+roles?", lines_txt, ignore.case = TRUE)]
  given <- trimws(unlist(strsplit(sub("^[^:]*:", "", role_lines[grepl(":", role_lines)]), "[;,/]|\\band\\b")))
  given <- given[nzchar(given) & !grepl("^<.*>$|^\\[.*\\]$", given)]
  norm_role <- function(x) gsub("[^a-z]", "", gsub("&", "and", tolower(x)))
  official <- metacheck::credit_roles("names")
  unknown <- given[!norm_role(given) %in% norm_role(official)]
  items[[length(items) + 1]] <- .tdc_item(
    "readme_credit", "1.2", "CRediT roles are official roles",
    if (length(unknown)) .tdc_sev(rules, "readme-credit") else if (length(given)) "pass" else "na",
    if (length(unknown)) sprintf("Not a CRediT role: %s.", paste(.tdc_inline_code(unique(unknown)), collapse = "; "))
    else if (length(given)) "All roles are CRediT roles."
    else "The README names no CRediT roles.",
    if (length(unknown)) "Use the 14 roles of the CRediT taxonomy (https://credit.niso.org), such as Data curation or Formal analysis.")

  revised <- .tdc_revise_readme(text, rules, pkg_info, revised_file, pkg_path = pkg_path)
  list(items = do.call(rbind, items), sections = sections, lines = lines,
       found_sections = sections$id[sections$found], revised = revised)
}

# -- the revised README ------------------------------------------------------

# Write a revised README to disk safely: never write inside the package under
# review (`pkg_path`) and never overwrite an existing file. Returns
# list(file, write_note).
# Canonicalise a path even when trailing directories do not yet exist: walks
# segment-by-segment from the root, resolving existing symlinks BEFORE applying
# any subsequent ".." so symlink + ".." matches kernel path resolution. Returns
# NULL if an existing intermediate component is a dangling symlink.
.tdc_canonical_path <- function(path) {
  p <- gsub("\\\\", "/", as.character(path[[1]]))
  if (!grepl("^(/|[A-Za-z]:/)", p)) {
    wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
    p <- paste0(sub("/+$", "", wd), "/", p)
  }
  prefix <- if (grepl("^[A-Za-z]:/", p)) substr(p, 1L, 2L) else ""
  root <- if (nzchar(prefix)) paste0(prefix, "/") else "/"
  rest <- if (nzchar(prefix)) substring(p, 4L) else sub("^/+", "", p)
  parts <- strsplit(rest, "/", fixed = TRUE)[[1]]
  resolved <- root
  pending <- character(0)
  for (seg in parts) {
    if (!nzchar(seg) || seg == ".") next
    if (seg == "..") {
      if (length(pending) > 0L) {
        pending <- pending[-length(pending)]
      } else {
        parent <- dirname(resolved)
        resolved <- normalizePath(parent, winslash = "/", mustWork = TRUE)
      }
      next
    }
    if (length(pending) > 0L) {
      pending <- c(pending, seg)
      next
    }
    cand <- if (identical(resolved, root)) paste0(root, seg) else paste0(sub("/+$", "", resolved), "/", seg)
    if (file.exists(cand)) {
      resolved <- normalizePath(cand, winslash = "/", mustWork = TRUE)
    } else {
      lnk <- tryCatch(Sys.readlink(cand), error = function(e) "")
      if (!is.na(lnk) && nzchar(lnk)) return(NULL)
      pending <- c(pending, seg)
    }
  }
  base_clean <- if (identical(resolved, root)) root else sub("/+$", "", resolved)
  if (!length(pending)) return(base_clean)
  if (identical(base_clean, root)) paste0(root, paste(pending, collapse = "/"))
  else paste0(base_clean, "/", paste(pending, collapse = "/"))
}

.tdc_link_file <- function(from, to) file.link(from, to)

# Write a revised README to disk safely: resolves symlinks segment-by-segment
# before collapsing "..", never writes inside any protected package root
# (`pkg_path`), refuses existing files and dangling symlinks, and requires
# atomic exclusive creation via file.link() (failing closed with draft kept in
# the report when atomic creation is unavailable).
.tdc_write_revised_file <- function(revised, revised_file, pkg_path = NULL) {
  if (is.null(revised_file) || !length(revised_file) || is.na(revised_file) || !nzchar(revised_file)) {
    return(list(file = NULL, write_note = NULL))
  }
  is_existing_or_link <- function(p) {
    lnk <- tryCatch(Sys.readlink(p), error = function(e) "")
    file.exists(p) || dir.exists(p) || (!is.na(lnk) && nzchar(lnk))
  }
  if (is_existing_or_link(revised_file)) {
    return(list(file = NULL,
                write_note = sprintf("Not written to disk because %s already exists (the draft is shown below).",
                                     .tdc_inline_code(basename(revised_file)))))
  }
  canon_dir <- tryCatch(.tdc_canonical_path(dirname(revised_file)), error = function(e) NULL)
  canon_file <- tryCatch(.tdc_canonical_path(revised_file), error = function(e) NULL)
  if (is.null(canon_file) || is.null(canon_dir)) {
    return(list(file = NULL, write_note = "Could not resolve output path safely (the draft is shown below)."))
  }
  if (is_existing_or_link(canon_file)) {
    return(list(file = NULL,
                write_note = sprintf("Not written to disk because %s already exists (the draft is shown below).",
                                     .tdc_inline_code(basename(canon_file)))))
  }
  roots <- unique(as.character(pkg_path[!is.na(pkg_path) & nzchar(pkg_path)]))
  in_protected <- function(p) {
    p_clean <- sub("/+$", "", p)
    for (rt in roots) {
      pkg_norm <- tryCatch(sub("/+$", "", .tdc_canonical_path(rt)), error = function(e) NULL)
      if (!is.null(pkg_norm) && nzchar(pkg_norm) &&
          (identical(p_clean, pkg_norm) || startsWith(paste0(p_clean, "/"), paste0(pkg_norm, "/")))) {
        return(TRUE)
      }
    }
    FALSE
  }
  if (in_protected(canon_dir) || in_protected(canon_file)) {
    return(list(file = NULL,
                write_note = "Not written to disk because the target folder is inside the package under review (the draft is shown below)."))
  }
  written <- tryCatch((function() {
    dir.create(canon_dir, showWarnings = FALSE, recursive = TRUE)
    real_dir <- sub("/+$", "", normalizePath(canon_dir, winslash = "/", mustWork = TRUE))
    if (in_protected(real_dir)) return(NULL)
    target <- file.path(real_dir, basename(canon_file))
    if (is_existing_or_link(target)) return(NULL)
    tmp <- tempfile(".tdc_readme_", tmpdir = real_dir)
    on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
    writeLines(revised, tmp, useBytes = TRUE)
    linked <- suppressWarnings(tryCatch(.tdc_link_file(tmp, target), error = function(e) FALSE))
    if (!isTRUE(linked)) return(NULL)
    target
  })(), error = function(e) NULL)
  list(file = written,
       write_note = if (is.null(written)) "Could not be written safely without overwriting an existing file (the draft is shown below)." else NULL)
}

# Generic Markdown headings that should never be promoted to a project title.
.tdc_generic_headings <- c(
  "readme", "read me", "installation", "install", "usage", "getting started",
  "setup", "requirements", "dependencies", "overview", "introduction", "about",
  "contents", "table of contents", "license", "licence", "contributing",
  "citation", "references", "acknowledgements", "acknowledgments", "contact", "contacts"
)

.tdc_example_email_re <- "@(?:example\\.(?:com|org|net)|domain\\.(?:com|org)|email\\.com|institution\\.edu|tue\\.example)$|^your[-_.]?email@"

# Strip LF/CRLF fenced code blocks (backtick or tilde, CommonMark fence rules)
# using a line-based parser so multi-line or unclosed fences never leak content.
.tdc_strip_fences <- function(text) {
  s <- gsub("\r\n?", "\n", as.character(text %||% ""))
  lns <- strsplit(s, "\n", fixed = TRUE)[[1]]
  if (!length(lns)) return("")
  out <- character(length(lns))
  in_fence <- FALSE
  fence_char <- ""
  fence_len <- 0L
  for (i in seq_along(lns)) {
    ln <- lns[[i]]
    if (!in_fence) {
      m <- regexec("^[ \\t]{0,3}(`{3,}|~{3,})(.*)$", ln, perl = TRUE)
      caps <- regmatches(ln, m)[[1]]
      if (length(caps) >= 3L) {
        fc <- substr(caps[[2]], 1L, 1L)
        if (fc == "~" || !grepl("`", caps[[3]], fixed = TRUE)) {
          in_fence <- TRUE
          fence_char <- fc
          fence_len <- nchar(caps[[2]])
          out[[i]] <- ""
          next
        }
      }
      out[[i]] <- ln
    } else {
      close_re <- sprintf("^[ \\t]{0,3}%s{%d,}[ \\t]*$", fence_char, fence_len)
      if (grepl(close_re, ln, perl = TRUE)) {
        in_fence <- FALSE
        fence_char <- ""
        fence_len <- 0L
      }
      out[[i]] <- ""
    }
  }
  paste(out, collapse = "\n")
}

# Extract the opening prose summary paragraph ONLY from the top of a README
# (under the project title or an explicit Overview/Summary/About/Introduction
# heading — never under Installation, Usage, References, Citation, etc., never
# from indented code or draft boilerplate, and never from unheaded installation
# or CLI command paragraphs).
.tdc_intro_paragraph <- function(text) {
  prose <- .tdc_strip_fences(text)
  lns <- strsplit(prose, "\n", fixed = TRUE)[[1]]
  intro_sec_re <- "(?i)^(?:overview|summary|abstract|description|introduction|about|background)$"
  keep <- character(0)
  seen_title <- FALSE
  for (ln in lns) {
    if (grepl("^(?: {4,}|\\t)", ln, perl = TRUE)) {
      keep <- c(keep, "")
      next
    }
    if (grepl("^\\s*#{1,6}\\s+\\S", ln, perl = TRUE)) {
      hashes <- sub("^\\s*(#{1,6})\\s+.*$", "\\1", ln, perl = TRUE)
      h_txt <- trimws(sub("\\s*#+\\s*$", "", sub("^\\s*#{1,6}\\s+", "", ln, perl = TRUE)))
      h_clean <- sub("^[0-9]+\\.?\\s+", "", h_txt)
      if (nchar(hashes) == 1L && !seen_title && !tolower(h_clean) %in% .tdc_generic_headings) {
        seen_title <- TRUE
        keep <- c(keep, "")
        next
      }
      if (grepl(intro_sec_re, h_clean, perl = TRUE)) {
        keep <- c(keep, "")
        next
      }
      break
    }
    if (grepl("^\\s*[0-9]+\\.\\s+[A-Z]", ln, perl = TRUE)) break
    keep <- c(keep, ln)
  }
  intro_txt <- paste(keep, collapse = "\n")
  paras <- trimws(strsplit(intro_txt, "\n\\s*\n", perl = TRUE)[[1]])
  non_desc_lead_re <- paste0(
    "^\\s*(?:#|!\\[|\\[!\\[|<|\\||>|\\$|",
    "to\\s+(?:install|run|build|use|reproduce|get\\s+started)\\b|",
    "first[, ]+(?:install|clone|run|create)\\b|",
    "install(?:ing|ation)?\\b|prerequisites?\\b|requirements?\\b|",
    "dependencies\\b|usage\\s*:|setup\\s*:|getting\\s+started\\b|quick\\s*start\\b|",
    "This README draft was generated on\\b)"
  )
  cli_cmd_re <- paste0(
    "\\b(?:pip3?\\s+install|conda\\s+(?:create|install|activate|env)|",
    "install\\.packages\\s*\\(|git\\s+clone|docker\\s+(?:run|build|compose)|",
    "npm\\s+install|cargo\\s+install|python3?\\s+\\S+\\.py|Rscript\\s+\\S+\\.R)\\b"
  )
  paras <- paras[nzchar(paras) &
                   !grepl(non_desc_lead_re, paras, ignore.case = TRUE, perl = TRUE) &
                   !grepl(cli_cmd_re, paras, ignore.case = TRUE, perl = TRUE)]
  if (length(paras)) gsub("\\s+", " ", paras[[1]]) else ""
}

# Deterministic revised README in the TU/e template structure when no local
# Ollama model is configured (or when the LLM does not answer). Populates only
# explicitly associated metadata outside code blocks and non-metadata sections
# (References, Citation, Examples, Installation, Usage, etc., including their
# subsections), marks every unfilled line with [TO ADD], strips all <...>
# template help text, and preserves the original README below a clear separator.
.tdc_draft_readme <- function(text, rules, pkg_info, revised_file,
                              why = NULL, pkg_path = NULL, generated_date = Sys.Date()) {
  # Strip LF/CRLF fenced code blocks before scanning for headings and metadata
  prose_text <- .tdc_strip_fences(text)
  lines_txt <- strsplit(prose_text, "\n", fixed = TRUE)[[1]]
  is_indented_code <- grepl("^(?: {4,}|\\t)", lines_txt, perl = TRUE)

  # Track excluded ancestor heading level so subsections beneath References,
  # Citations, Examples, Usage, Installation, etc. (e.g. "### Subheading" under
  # "## References") stay excluded until a sibling or higher-level heading.
  non_meta_sec_re <- paste0(
    "(?i)^(?:references?|citations?|how to cite|bib(?:liography)?|examples?|",
    "usage|installation|install|setup|getting started|quickstart|dependencies|",
    "requirements|acknowledg?ments?|licen[cs]e|contributing|changelog|faq|",
    "troubleshooting|appendix|original readme)"
  )
  in_non_meta <- rep(FALSE, length(lines_txt))
  exclude_level <- NA_integer_
  for (i in seq_along(lines_txt)) {
    ln <- lines_txt[[i]]
    if (!is_indented_code[[i]] && grepl("^\\s*#{1,6}\\s+\\S", ln, perl = TRUE)) {
      lvl <- nchar(sub("^\\s*(#{1,6})\\s+.*$", "\\1", ln, perl = TRUE))
      h_txt <- trimws(sub("\\s*#+\\s*$", "", sub("^\\s*#{1,6}\\s+", "", ln, perl = TRUE)))
      h_clean <- sub("^[0-9]+\\.?\\s+", "", h_txt)
      if (!is.na(exclude_level) && lvl > exclude_level) {
        in_non_meta[[i]] <- TRUE
      } else if (grepl(non_meta_sec_re, h_clean, perl = TRUE)) {
        exclude_level <- lvl
        in_non_meta[[i]] <- TRUE
      } else {
        exclude_level <- NA_integer_
      }
    } else if (!is_indented_code[[i]] && grepl("^\\s*[0-9]+\\.\\s+[A-Z]", ln, perl = TRUE)) {
      h_clean <- trimws(sub("^\\s*[0-9]+\\.\\s+", "", ln, perl = TRUE))
      if (grepl(non_meta_sec_re, h_clean, perl = TRUE)) {
        exclude_level <- 1L
        in_non_meta[[i]] <- TRUE
      } else {
        exclude_level <- NA_integer_
      }
    } else if (!is.na(exclude_level)) {
      in_non_meta[[i]] <- TRUE
    }
  }
  meta_lines <- lines_txt[!is_indented_code & !in_non_meta]

  # Title: explicit filled Title line first, else a non-generic level-1 "# Heading"
  title <- "[TO ADD]"
  t_hit <- meta_lines[grepl("^\\s*(?:[-*+•]\\s+)?(?:project\\s+or\\s+paper|project|paper)\\s+title\\s*:",
                            meta_lines, ignore.case = TRUE, perl = TRUE)]
  if (length(t_hit)) {
    val <- trimws(sub("^[^:]*:", "", t_hit[[1]]))
    val <- trimws(gsub("<[^>]*>|\\[[^]]*\\]", "", val))
    if (nchar(val) >= 2) title <- val
  }
  if (identical(title, "[TO ADD]")) {
    h1 <- meta_lines[grepl("^\\s*#\\s+\\S", meta_lines, perl = TRUE)]
    if (length(h1)) {
      cand <- trimws(sub("^\\s*#\\s*", "", h1[[1]]))
      cand <- trimws(sub("\\s*#+\\s*$", "", cand))
      if (nzchar(cand) && !tolower(cand) %in% .tdc_generic_headings) title <- cand
    }
  }

  # Summary: explicit filled summary line, else opening intro paragraph >= 20 words
  summary_txt <- "[TO ADD]"
  s_hit <- meta_lines[grepl("^\\s*(?:[-*+•]\\s+)?(?:project\\s+or\\s+paper|project|paper)\\s+summary[^:]*:",
                            meta_lines, ignore.case = TRUE, perl = TRUE)]
  if (length(s_hit)) {
    val <- trimws(sub("^[^:]*:", "", s_hit[[1]]))
    val <- trimws(gsub("<[^>]*>|\\[[^]]*\\]", "", val))
    if (nchar(val) >= 2) summary_txt <- val
  }
  if (identical(summary_txt, "[TO ADD]")) {
    first_para <- .tdc_intro_paragraph(text)
    if (nzchar(first_para) && lengths(strsplit(first_para, " "))[[1]] >= 20L) {
      summary_txt <- first_para
    }
  }

  # Valid ORCIDs ONLY from explicit "ORCID:" lines outside code/non-metadata sections
  orcid_lines <- meta_lines[grepl("^\\s*(?:[-*+•]\\s+)?orcid\\s*:", meta_lines, ignore.case = TRUE, perl = TRUE)]
  orcids <- unique(unlist(regmatches(orcid_lines, gregexpr(.tdc_orcid_re, orcid_lines, perl = TRUE))))
  valid_orcids <- orcids[vapply(orcids, function(o) !isFALSE(suppressWarnings(metacheck::check_orcid(o))), logical(1))]
  orcid_txt <- if (length(valid_orcids)) paste(valid_orcids, collapse = ", ") else "[TO ADD]"

  # Author email ONLY from explicit "Email:" lines outside code/non-metadata sections
  email_lines <- meta_lines[grepl("^\\s*(?:[-*+•]\\s+)?e-?mail\\s*:", meta_lines, ignore.case = TRUE, perl = TRUE)]
  author_emails <- unique(tolower(unlist(regmatches(email_lines, gregexpr(.tdc_email_re, email_lines, perl = TRUE)))))
  author_emails <- author_emails[!grepl(.tdc_example_email_re, author_emails, ignore.case = TRUE, perl = TRUE)]
  email_txt <- if (length(author_emails)) paste(author_emails, collapse = ", ") else "[TO ADD]"

  # Contacts: e-mail addresses on or under an explicit Contacts line outside code/non-metadata sections
  at <- which(!is_indented_code & !in_non_meta &
                grepl("^\\s*(?:[-*+•#]+\\s*)?contacts?\\b", lines_txt, ignore.case = TRUE, perl = TRUE))
  block <- if (length(at)) {
    i <- at[[1]]
    nxt_idx <- seq(i + 1L, length.out = min(5L, length(lines_txt) - i))
    nxt_idx <- nxt_idx[!is_indented_code[nxt_idx] & !in_non_meta[nxt_idx]]
    nxt <- lines_txt[nxt_idx]
    stop_at <- which(grepl("^\\s*(?:[-*+•#]+\\s*)?[A-Za-z][A-Za-z /()-]{2,40}:", nxt, perl = TRUE) & !grepl(.tdc_email_re, nxt))
    c(lines_txt[[i]], if (length(stop_at)) nxt[seq_len(stop_at[[1]] - 1L)] else nxt)
  } else character(0)
  contacts <- unique(tolower(unlist(regmatches(block, gregexpr(.tdc_email_re, block, perl = TRUE)))))
  contacts <- contacts[!grepl(.tdc_example_email_re, contacts, ignore.case = TRUE, perl = TRUE)]
  min_c <- rules$limits$min_contacts %||% 2L
  contacts_txt <- if (length(contacts) >= min_c) {
    paste(contacts, collapse = ", ")
  } else if (length(contacts) > 0L) {
    paste0(paste(contacts, collapse = ", "), "; [TO ADD: at least ", min_c, " contacts]")
  } else {
    "[TO ADD]"
  }

  # Package overview extracted deterministically from pkg_info
  info_lines <- if (nzchar(pkg_info %||% "")) strsplit(pkg_info, "\r?\n")[[1]] else character(0)
  top_line <- info_lines[startsWith(info_lines, "Files at the top:")]
  fmt_line <- info_lines[startsWith(info_lines, "All formats:")]
  fld_at <- which(info_lines == "Folders:")
  fld_lines <- if (length(fld_at) && fld_at[[1]] < length(info_lines)) {
    info_lines[seq(fld_at[[1]] + 1L, length(info_lines))]
  } else character(0)
  fld_lines <- fld_lines[nzchar(fld_lines) & fld_lines != "(none)"]
  file_list_block <- c(
    if (length(top_line)) paste0("  ", top_line[[1]]),
    if (length(fld_lines)) paste0("  ", fld_lines)
  )
  formats_txt <- if (length(fmt_line)) trimws(sub("^All formats:\\s*", "", fmt_line[[1]])) else "[TO ADD]"
  if (!nzchar(formats_txt)) formats_txt <- "[TO ADD]"

  orig_cap <- 30000L
  is_trunc <- nchar(text) > orig_cap
  orig_body <- if (is_trunc) {
    paste0(substr(text, 1L, orig_cap), "\n\n[Original README truncated at 30,000 characters]")
  } else text
  orig_hdr <- if (is_trunc) {
    "ORIGINAL README (excerpt — truncated at 30,000 characters; move details into sections 1-5)"
  } else {
    "ORIGINAL README (preserved verbatim; move details into sections 1-5)"
  }

  draft_lines <- c(
    sprintf("This README draft was generated on %s from the TU/e README template (10.5281/zenodo.19692008).",
            format(generated_date, "%Y-%m-%d")),
    "Fill in every [TO ADD] line before archiving, and remove the original README section at the bottom once its details have been placed above.",
    "",
    "1. GENERAL INFORMATION",
    "",
    paste("Project or Paper Title :", title),
    "",
    paste("Project or Paper summary/short description:", summary_txt),
    "",
    "Authors information :",
    "Name : [TO ADD]",
    paste("ORCID :", orcid_txt),
    "Institution : [TO ADD]",
    paste("Email :", email_txt),
    "",
    "Contributor Roles (CRediT Taxonomy):",
    "Name : [TO ADD]",
    "CRediT role(s) : [TO ADD]",
    "",
    paste("Contacts :", contacts_txt),
    "",
    "- Date of data collection: [TO ADD]",
    "- Geographic location of data collection: [TO ADD]",
    "- Information about funding sources that supported the collection of the data: [TO ADD]",
    "",
    "2. SHARING/ACCESS INFORMATION",
    "",
    "- Licenses/restrictions, or limitations of reuse : [TO ADD]",
    "- Links to publications that cite or use the data : [TO ADD]",
    "- Links to other (publicly accessible) locations of the data : [TO ADD]",
    "- Links/relationships to supporting or related data sets : [TO ADD]",
    "",
    "3. DATA & FILE OVERVIEW",
    "",
    "File naming convention: [TO ADD]",
    "",
    if (length(file_list_block)) c("File List or folder tree :", file_list_block) else "File List or folder tree : [TO ADD]",
    "",
    paste("File formats:", formats_txt),
    "",
    "- Relationship between files, if important : [TO ADD]",
    "- Additional related data collected that was not included in the current data package : [TO ADD]",
    "",
    "4. METHODOLOGICAL INFORMATION",
    "",
    "Description of methods used for collection/generation of data : [TO ADD]",
    "",
    "Methods for processing the data : [TO ADD]",
    "",
    "Instrument- or software-specific information needed to interpret the data: [TO ADD]",
    "",
    "Calibration information, if applicable : [TO ADD]",
    "",
    "5. DATA-SPECIFIC INFORMATION FOR: [TO ADD]",
    "",
    "- Variable List: [TO ADD]",
    "- Missing data codes: [TO ADD]",
    "",
    "====================================================================",
    orig_hdr,
    "====================================================================",
    "",
    orig_body
  )
  revised <- paste(draft_lines, collapse = "\n")
  wr <- .tdc_write_revised_file(revised, revised_file, pkg_path = pkg_path)
  list(text = revised, added = character(0), file = wr$file, write_note = wr$write_note,
       method = "template", note = why)
}

# The README rewritten into the TU/e template by the LLM, in English, keeping
# every fact and inventing nothing ([TO ADD: ...] where information is
# missing). Afterwards the template's help text is removed, a line left empty
# gets [TO ADD], and every e-mail address, ORCID, DOI and web address in it
# must also be in the README or the package description; anything else is
# listed as added by the AI. When no local Ollama model is configured (or the
# LLM does not answer), falls back to .tdc_draft_readme(). Written safely to
# `revised_file` (never overwriting existing files or writing inside `pkg_path`).
.tdc_revise_readme <- function(text, rules, pkg_info, revised_file, pkg_path = NULL) {
  if (!.tdc_local_llm()) {
    return(.tdc_draft_readme(text, rules, pkg_info, revised_file,
                             why = "no local AI model configured", pkg_path = pkg_path))
  }
  template <- paste(readLines(file.path(rules$dir, "data", "README_Template_TUe.txt"),
                              warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  prompt <- paste(
    "You rewrite the README of a research data package so it follows the TU/e README template exactly:",
    "its five numbered sections with all their lines, in English.",
    "Use only information in the README and in the package description you are given.",
    "Keep every fact of the original README. Copy its sentences as they are: do not complete, shorten or",
    "change them, even when a sentence looks unfinished. Do not invent anything: no names, e-mail addresses,",
    "ORCIDs, DOIs, web addresses, licences, dates, methods or file descriptions that are not given.",
    "The project title is the README's first heading. For the file list, describe the folders and what",
    "they hold (as in the package description), not every single file.",
    "Where the template asks for information that is not given, write [TO ADD: what is needed];",
    "never leave a line empty. Replace the template's help text in <...>; do not keep it.",
    "Answer with the revised README only, as plain text.")
  input <- paste0("THE TU/e README TEMPLATE:\n", template,
                  "\n\nTHE PACKAGE (folders, files and formats, from the package itself):\n", pkg_info,
                  "\n\nTHE RESEARCHER'S README:\n", substr(text, 1, 30000))
  ans <- .tdc_llm(input, prompt, params = list(temperature = 0))
  has_ans <- length(ans) > 0L && !is.null(ans$answer) && length(ans$answer) >= 1L &&
    !is.na(ans$answer[[1]]) && nzchar(trimws(as.character(ans$answer[[1]])))
  if (!has_ans) {
    # Do not echo raw model diagnostics (URLs, headers, HTML) into reports.
    return(.tdc_draft_readme(text, rules, pkg_info, revised_file,
                             why = "the local AI model did not return an answer",
                             pkg_path = pkg_path))
  }
  revised <- as.character(ans$answer[[1]])
  # The template's help text in <...> is to be "deleted before finalizing";
  # the model sometimes keeps it, so it is removed here (the template's own
  # pattern, which leaves HTML tags, web and e-mail addresses alone).
  revised <- gsub(rules$readme$placeholders[[1]], "", revised, perl = TRUE)
  revised <- gsub("[ \t]+(\r?\n)", "\\1", revised)
  revised <- gsub("(\r?\n){3,}", "\n\n", revised)
  # A template line with nothing after it (before the next line, heading or
  # the end) gets [TO ADD]. A label is text followed by a colon; a line that
  # describes a folder (a path ending in "/:", as in "code/: 3 files") is not.
  rl <- strsplit(revised, "\r?\n")[[1]]
  label_re <- "^\\s*(-\\s*)?(?![^:\\s]+/:)[A-Za-z][^:]{2,90}:"
  is_empty_label <- grepl(paste0(label_re, "\\s*$"), rl, perl = TRUE)
  next_txt <- vapply(seq_along(rl), function(i) {
    after <- rl[seq(i + 1, length.out = max(0, length(rl) - i))]
    after <- after[nzchar(trimws(after))]
    if (length(after)) after[[1]] else ""
  }, character(1))
  nothing_after <- !nzchar(next_txt) | grepl(label_re, next_txt, perl = TRUE) |
    grepl("^\\s*[0-9]\\.\\s+[A-Z]", next_txt)
  rl[is_empty_label & nothing_after] <- paste(sub("\\s+$", "", rl[is_empty_label & nothing_after]), "[TO ADD]")
  revised <- paste(rl, collapse = "\n")

  allowed <- tolower(paste(text, pkg_info))
  found <- unique(c(regmatches(revised, gregexpr(.tdc_email_re, revised, perl = TRUE))[[1]],
                    regmatches(revised, gregexpr(.tdc_orcid_re, revised, perl = TRUE))[[1]],
                    regmatches(revised, gregexpr(.tdc_doi_re, revised, perl = TRUE))[[1]],
                    regmatches(revised, gregexpr(.tdc_url_re, revised, perl = TRUE))[[1]]))
  found <- sub("[.,;:]+$", "", found)
  added <- found[!vapply(tolower(found), function(f) grepl(f, allowed, fixed = TRUE), logical(1))]
  wr <- .tdc_write_revised_file(revised, revised_file, pkg_path = pkg_path)
  list(text = revised, added = added, file = wr$file, write_note = wr$write_note,
       method = "llm", note = NULL)
}
