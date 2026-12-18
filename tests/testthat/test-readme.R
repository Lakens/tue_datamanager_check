# Section 1.2: deterministic template-structured revised README fallback.

test_that(".tdc_revise_readme produces a deterministic zero-hallucination template draft without an LLM", {
  no_llm()
  orig <- paste(c(
    "# Thermal Conductivity Measurements",
    "",
    "This dataset contains thermal conductivity measurements collected across twelve polymer samples at Eindhoven University of Technology under controlled ambient conditions.",
    "",
    "ORCID: 0000-0002-1825-0097",
    "Contacts: alice@tue.nl, bob@tue.nl",
    "",
    "```bash",
    "# Not a title",
    "python run.py",
    "```"
  ), collapse = "\n")
  pkg_info <- paste(c(
    "Files at the top: README.md",
    "All formats: 3 .csv, 1 .py, 1 .md",
    "Folders:",
    "raw_data/: 3 files (3 .csv)",
    "code/: 1 file (1 .py)"
  ), collapse = "\n")
  out_file <- file.path(withr::local_tempdir(), "study_README_revised.txt")
  rev <- tdc$.tdc_revise_readme(orig, rules, pkg_info, out_file)

  expect_equal(rev$method, "template")
  expect_length(rev$added, 0)
  # the same file, whichever way its folder is written (on Windows "\\" or "/")
  expect_equal(normalizePath(rev$file, winslash = "/"), normalizePath(out_file, winslash = "/"))
  expect_true(file.exists(out_file))

  # Split template draft from preserved original section
  parts <- strsplit(rev$text, "={10,}", perl = TRUE)[[1]]
  template_part <- parts[[1]]

  # All 5 TU/e template sections present
  for (sec in c("1. GENERAL INFORMATION", "2. SHARING/ACCESS INFORMATION",
                "3. DATA & FILE OVERVIEW", "4. METHODOLOGICAL INFORMATION",
                "5. DATA-SPECIFIC INFORMATION FOR: [TO ADD]")) {
    expect_true(grepl(sec, template_part, fixed = TRUE), info = sec)
  }

  # Verified facts populated, zero invented identifiers, zero <...> help text
  expect_match(template_part, "Project or Paper Title : Thermal Conductivity Measurements", fixed = TRUE)
  expect_match(template_part, "ORCID : 0000-0002-1825-0097", fixed = TRUE)
  expect_match(template_part, "Contacts : alice@tue.nl, bob@tue.nl", fixed = TRUE)
  expect_match(template_part, "File formats: 3 .csv, 1 .py, 1 .md", fixed = TRUE)
  expect_match(template_part, "raw_data/: 3 files (3 .csv)", fixed = TRUE)
  expect_false(grepl("<[^>]+>", template_part, perl = TRUE))
  expect_false(grepl("\\[(?:YYYY-MM-DD|NAME|FILENAME)\\]", template_part, perl = TRUE))

  # Original README preserved verbatim below separator
  expect_true(grepl("python run.py", rev$text, fixed = TRUE))

  # Dynamic fence protects triple-backtick code block inside the draft
  items <- tdc$.tdc_item("readme_exists", "1.2", "README", "pass", "ok")
  rep_lines <- tdc$.tdc_report_readme(items, list(sections = NULL, revised = rev))
  expect_true(any(grepl("drafted from the TU/e template", rep_lines, ignore.case = TRUE)))
  expect_false(any(grepl("written by AI", rep_lines, ignore.case = TRUE)))
  expect_true(any(grepl("````\nThis README draft", rep_lines, fixed = TRUE)))

  # Re-checking the template part with .tdc_template_rules() sees unfilled [TO ADD]
  # lines as empty even when followed immediately by a filled field (Name -> ORCID)
  recheck <- tdc$.tdc_template_rules(template_part, rules)
  st <- stats::setNames(recheck$status, recheck$id)
  expect_equal(st[["title"]], "filled")
  expect_equal(st[["summary"]], "filled")
  expect_equal(st[["author_name"]], "empty")
  expect_equal(st[["orcid"]], "filled")
  expect_equal(st[["institution"]], "empty")
  expect_equal(st[["email"]], "empty")
  expect_equal(st[["contacts"]], "filled")
  expect_equal(st[["file_list"]], "filled")
  expect_equal(st[["formats"]], "filled")
  expect_equal(st[["licences"]], "empty")
  expect_equal(st[["naming"]], "empty")
  expect_equal(st[["collection"]], "empty")
  expect_equal(st[["variable_list"]], "empty")
})

test_that("full .tdc_check_readme() round-trip on an incomplete generated draft catches [TO ADD] and keeps summary empty", {
  no_llm()
  orig <- "# Short Study\n\nBrief note."
  pkg_info <- paste(c(
    "Files at the top: README.md",
    "All formats: 2 .csv, 1 .md",
    "Folders:",
    "data/: 2 files (2 .csv)"
  ), collapse = "\n")
  out_dir <- withr::local_tempdir()
  draft_file <- file.path(out_dir, "study_README_revised.txt")
  rev <- tdc$.tdc_revise_readme(orig, rules, pkg_info, draft_file)
  expect_true(file.exists(draft_file))

  # Re-check the generated draft itself via full .tdc_check_readme()
  rd_obj <- list(path = "README.md", content_path = "README.md", all_paths = "README.md",
                 n_found = 1L, location = draft_file, ok = TRUE, at_top = TRUE, text_format = TRUE)
  f_tbl <- data.frame(path = c("README.md", "data/a.csv"), name = c("README.md", "a.csv"),
                      ext = c("md", "csv"), data_type = c("documentation", "data"),
                      doc_role = c("readme", NA_character_), size = c(100, 100),
                      location = c(draft_file, NA_character_), repo_url = NA_character_)
  recheck <- tdc$.tdc_check_readme(rd_obj, f_tbl, "data", rules, pkg_info = pkg_info,
                                   revised_file = file.path(out_dir, "second_draft.txt"))
  st_items <- stats::setNames(recheck$items$status, recheck$items$item)
  st_lines <- stats::setNames(recheck$lines$status, recheck$lines$id)
  expect_equal(st_lines[["summary"]], "empty")      # NOT filled by 20-word draft intro boilerplate!
  expect_equal(st_lines[["file_list"]], "filled")   # Indented pkg_info continuation lines recognised!
  expect_equal(st_items[["readme_template"]], "warn")
  expect_equal(st_items[["readme_template_text"]], "warn")
  expect_match(recheck$items$found[recheck$items$item == "readme_template_text"], "[TO ADD]", fixed = TRUE)
})

test_that(".tdc_draft_readme enforces canonical write protection, symlink safety, conservative metadata attribution, and safe failure notes", {
  no_llm()
  # Generic h2 Installation with >=20-word paragraph, References ORCID/Email/Contacts,
  # 4-space indented code ORCID, and CRLF fenced code block ORCID
  tricky <- paste0(
    "## Installation\r\n\r\n",
    "To install this package on Linux or macOS please create a fresh virtual environment and then run pip install with all optional dependencies listed in requirements.\r\n\r\n",
    "    ORCID: 0000-0002-1825-0097\r\n",
    "    Email: indent@tue.nl\r\n\r\n",
    "```text\r\n",
    "ORCID: 0000-0002-1825-0097\r\n",
    "Email: fence@tue.nl\r\n",
    "```\r\n\r\n",
    "## References\r\n\r\n",
    "ORCID: 0000-0002-1825-0097\r\n",
    "Email: ref@tue.nl\r\n",
    "Contacts: ref1@tue.nl, ref2@tue.nl\r\n"
  )
  pkg_outer <- withr::local_tempdir()
  pkg_inner <- file.path(pkg_outer, "inner")
  dir.create(pkg_inner)

  # 1. Refuses writing inside pkg_path (including nonexistent relative subdir when cwd is inside package!)
  withr::with_dir(pkg_inner, {
    rev_rel <- tdc$.tdc_draft_readme(tricky, rules, "", file.path("drafts", "pkg_README_revised.txt"),
                                     pkg_path = c(pkg_outer, pkg_inner))
    expect_null(rev_rel$file)
    expect_false(dir.exists(file.path(pkg_inner, "drafts")))
    expect_match(rev_rel$write_note, "inside the package")
  })
  # Wrapper outer directory is ALSO protected
  rev_outer <- tdc$.tdc_draft_readme(tricky, rules, "", file.path(pkg_outer, "drafts", "out.txt"),
                                     pkg_path = c(pkg_outer, pkg_inner))
  expect_null(rev_outer$file)
  expect_false(dir.exists(file.path(pkg_outer, "drafts")))

  # Installation paragraph, indented/CRLF code blocks, and References metadata are NEVER promoted
  parts <- strsplit(rev_outer$text, "={10,}", perl = TRUE)[[1]][[1]]
  expect_match(parts, "Project or Paper Title : [TO ADD]", fixed = TRUE)
  expect_match(parts, "Project or Paper summary/short description: [TO ADD]", fixed = TRUE)
  expect_match(parts, "ORCID : [TO ADD]", fixed = TRUE)
  expect_match(parts, "Email : [TO ADD]", fixed = TRUE)
  expect_match(parts, "Contacts : [TO ADD]", fixed = TRUE)

  # 2. Refuses overwriting an existing draft or following a dangling symlink
  out_dir <- withr::local_tempdir()
  existing <- file.path(out_dir, "pkg_README_revised.txt")
  writeLines("user edits", existing)
  rev_ex <- tdc$.tdc_draft_readme(tricky, rules, "", existing, pkg_path = pkg_outer)
  expect_null(rev_ex$file)
  expect_equal(readLines(existing), "user edits")
  expect_match(rev_ex$write_note, "already exists")

  dangling <- file.path(out_dir, "dangling_README_revised.txt")
  target_missing <- file.path(out_dir, "does_not_exist.txt")
  if (isTRUE(tryCatch(file.symlink(target_missing, dangling), error = function(e) FALSE))) {
    rev_sym <- tdc$.tdc_draft_readme(tricky, rules, "", dangling, pkg_path = pkg_outer)
    expect_null(rev_sym$file)
    expect_false(file.exists(target_missing))
    expect_match(rev_sym$write_note, "already exists")
  }

  # 3. Failed local LLM does not echo raw diagnostics/HTML/secrets into reports
  old_llm <- metacheck::llm_model()
  on.exit(metacheck::llm_model(old_llm), add = TRUE)
  metacheck::llm_model("ollama/qwen3.5:4b")
  testthat::with_mocked_bindings(
    llm = function(...) stop("HTTP 500\n<script>alert(1)</script> http://127.0.0.1:11434/?token=secret"),
    .package = "metacheck",
    {
      rev_fail <- tdc$.tdc_revise_readme(tricky, rules, "", file.path(out_dir, "llm_fail.txt"),
                                         pkg_path = pkg_outer)
      expect_equal(rev_fail$method, "template")
      expect_equal(rev_fail$note, "the local AI model did not return an answer")
      items <- tdc$.tdc_item("readme_exists", "1.2", "README", "pass", "ok")
      rep_lines <- tdc$.tdc_report_readme(items, list(sections = NULL, revised = rev_fail))
      expect_true(any(grepl("local AI model did not return an answer", rep_lines, fixed = TRUE)))
      expect_false(any(grepl("no local AI model configured", rep_lines, fixed = TRUE)))
      expect_false(any(grepl("<script>|token=secret", rep_lines, perl = TRUE)))
    }
  )
})

test_that("R4d hardening: multi-line fences, References subsections, unheaded install paragraphs, symlink+.. protection, fail-closed link, and placeholder preservation", {
  no_llm()
  # 1. Multi-line fenced metadata OUTSIDE any excluded section + subsection beneath References
  #    + unheaded 20-word installation paragraph must NEVER be attributed!
  tricky2 <- paste0(
    "To install this repository on Linux or macOS, clone the repository and run pip install -r requirements.txt inside a fresh Python virtual environment.\n\n",
    "```text\n",
    "first line\n",
    "Email: demo@tue.nl\n",
    "ORCID: 0000-0002-1825-0097\n",
    "```\n\n",
    "## References\n\n",
    "### Dataset citations\n\n",
    "Email: subref@tue.nl\n",
    "ORCID: 0000-0002-1825-0097\n",
    "Contacts: sub1@tue.nl, sub2@tue.nl\n"
  )
  out_dir <- withr::local_tempdir()
  rev2 <- tdc$.tdc_draft_readme(tricky2, rules, "", file.path(out_dir, "draft2.txt"))
  parts2 <- strsplit(rev2$text, "={10,}", perl = TRUE)[[1]][[1]]
  expect_match(parts2, "Project or Paper summary/short description: [TO ADD]", fixed = TRUE)
  expect_match(parts2, "Email : [TO ADD]", fixed = TRUE)
  expect_match(parts2, "ORCID : [TO ADD]", fixed = TRUE)
  expect_match(parts2, "Contacts : [TO ADD]", fixed = TRUE)

  # 2. Symlink + ".." pointing into protected pkg_path is rejected (matches kernel resolution)
  pkg_root <- withr::local_tempdir()
  pkg_sub <- file.path(pkg_root, "sub")
  dir.create(pkg_sub)
  link_dir <- file.path(out_dir, "link_to_pkg_sub")
  if (isTRUE(tryCatch(file.symlink(pkg_sub, link_dir), error = function(e) FALSE))) {
    escape_target <- file.path(link_dir, "..", "escaped_README_revised.txt")
    rev_esc <- tdc$.tdc_draft_readme(tricky2, rules, "", escape_target, pkg_path = pkg_root)
    expect_null(rev_esc$file)
    expect_false(file.exists(file.path(pkg_root, "escaped_README_revised.txt")))
    expect_match(rev_esc$write_note, "inside the package")
  }

  # 3. Exclusive creation fails closed when file.link() is unavailable (no non-atomic write fallback)
  fail_link_target <- file.path(out_dir, "no_hardlink_README_revised.txt")
  old_link <- tdc$.tdc_link_file
  tdc$.tdc_link_file <- function(...) FALSE
  on.exit(tdc$.tdc_link_file <- old_link, add = TRUE)
  wr <- tdc$.tdc_write_revised_file("draft body", fail_link_target, pkg_path = pkg_root)
  tdc$.tdc_link_file <- old_link
  expect_null(wr$file)
  expect_false(file.exists(fail_link_target))
  expect_match(wr$write_note, "draft is shown below")

  # 4. Explicit placeholder survives continuation prose AND AI merge (never promoted to filled)
  ph_readme <- paste(
    "# Thermal Study",
    "",
    "This study collects long-term thermal comfort measurements across twenty-four rooms in an office building throughout the winter season.",
    "",
    "1. GENERAL INFORMATION",
    "Project or Paper summary/short description: [TO ADD]",
    "Additional explanatory prose right underneath that is not a field label.",
    "Name : [TO ADD]",
    "Some trailing note under name.",
    sep = "\n"
  )
  jr <- tdc$.tdc_template_rules(ph_readme, rules)
  expect_equal(jr$status[jr$id == "summary"], "empty")
  expect_true(jr$has_placeholder[jr$id == "summary"])
  expect_equal(jr$status[jr$id == "author_name"], "empty")
  expect_true(jr$has_placeholder[jr$id == "author_name"])

  ph_file <- withr::local_tempfile(fileext = ".md")
  writeLines(ph_readme, ph_file)
  f_ph <- data.frame(path = "README.md", name = "README.md", ext = "md",
                     data_type = "documentation", doc_role = "readme",
                     size = 300, location = ph_file)
  rd_ph <- list(path = "README.md", location = ph_file, ok = TRUE, at_top = TRUE, text_format = TRUE)
  # Even if a mocked AI erroneously reports summary/author_name as "filled", explicit placeholders stay "empty"
  old_tai <- tdc$.tdc_template_ai
  old_s5 <- tdc$.tdc_section5_ai
  on.exit({ tdc$.tdc_template_ai <- old_tai; tdc$.tdc_section5_ai <- old_s5 }, add = TRUE)
  tdc$.tdc_template_ai <- function(...) data.frame(id = c("summary", "author_name"),
                                                   status = c("filled", "filled"),
                                                   evidence = c("bogus", "bogus"))
  tdc$.tdc_section5_ai <- function(...) NULL
  chk_ph <- tdc$.tdc_check_readme(rd_ph, f_ph, character(0), rules, "",
                                  file.path(out_dir, "ph_rev.txt"), pkg_path = pkg_root)
  st_ph <- stats::setNames(chk_ph$lines$status, chk_ph$lines$id)
  expect_equal(st_ph[["summary"]], "empty")
  expect_equal(st_ph[["author_name"]], "empty")
})
