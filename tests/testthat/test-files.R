# Section 2: file checks.

# A minimal file table for checks that only read paths and extensions.
files_of <- function(paths, data_type = "data", location = NA_character_) {
  data.frame(path = paths, name = basename(paths), ext = tolower(tools::file_ext(paths)),
             data_type = data_type, doc_role = NA_character_, size = 1,
             location = location, repo_url = NA_character_)
}

# -- 2.1 formats -----------------------------------------------------------------

test_that(".tdc_requirement_met reads inside files", {
  d <- withr::local_tempdir()
  f <- function(name, lines) { p <- file.path(d, name); writeLines(lines, p); p }
  expect_true(tdc$.tdc_requirement_met("pdfa", f("a.pdf", c("%PDF-1.4", "<rdf:Description pdfaid:part=\"2\"/>"))))
  expect_false(tdc$.tdc_requirement_met("pdfa", f("b.pdf", c("%PDF-1.4", "%%EOF"))))
  expect_true(tdc$.tdc_requirement_met("mat-v7.3", f("a.mat", "MATLAB 7.3 MAT-file, Platform: GLNXA64")))
  expect_false(tdc$.tdc_requirement_met("mat-v7.3", f("b.mat", "MATLAB 5.0 MAT-file, Platform: PCWIN64")))
  expect_true(tdc$.tdc_requirement_met("svg-no-script", f("a.svg", "<svg><circle r='4'/></svg>")))
  expect_false(tdc$.tdc_requirement_met("svg-no-script", f("b.svg", "<svg onload=\"x()\"></svg>")))
  expect_false(tdc$.tdc_requirement_met("svg-no-script", f("c.svg", "<svg><script>x()</script></svg>")))
  expect_true(tdc$.tdc_requirement_met("html-self-contained", f("a.html", "<img src=\"data:image/png;base64,AA\">")))
  expect_false(tdc$.tdc_requirement_met("html-self-contained", f("b.html", "<script src='https://cdn.x.org/a.js'></script>")))
  expect_true(is.na(tdc$.tdc_requirement_met("pdfa", NULL)))
})

test_that(".tdc_check_formats", {
  d <- withr::local_tempdir()
  writeLines(c("%PDF-1.4", "%%EOF"), file.path(d, "plain.pdf"))
  files <- files_of(c("a.csv", "b.sav", "c.vcd", "d.yml", "e.R", "plain.pdf", "f.zip", "LICENSE"),
                    location = c(NA, NA, NA, NA, NA, file.path(d, "plain.pdf"), NA, NA))
  files$data_type[files$ext == "r"] <- "code"
  out <- tdc$.tdc_check_formats(files, tdc$.tdc_zip_members(files), rules)
  st <- stats::setNames(out$findings$status, out$findings$path)
  expect_equal(st[["a.csv"]], "pass")
  expect_equal(st[["b.sav"]], "warn")       # non-preferred
  expect_equal(st[["c.vcd"]], "manual")     # not on TU/e's list
  expect_equal(st[["d.yml"]], "pass")       # open plain-text format
  expect_equal(st[["e.R"]], "pass")         # code
  expect_equal(st[["plain.pdf"]], "warn")   # not PDF/A
  expect_false(any(c("f.zip", "LICENSE") %in% names(st)))  # archives and no extension: skipped
  expect_equal(out$item$status, "warn")
  expect_true(all(c("Extension", "Format", "Files", "Result", "What to do") %in% names(out$table)))
})

test_that(".tdc_zip_members lists and checks files inside a zip", {
  d <- withr::local_tempdir()
  src <- withr::local_tempdir()
  writeLines("old", file.path(src, "notes.doc"))
  writeLines("<svg><script>x()</script></svg>", file.path(src, "fig.svg"))
  writeLines("", file.path(src, ".DS_Store"))
  withr::with_dir(src, utils::zip(file.path(d, "bundle.zip"), c("notes.doc", "fig.svg", ".DS_Store"), flags = "-q"))
  files <- files_of("bundle.zip", data_type = "unknown", location = file.path(d, "bundle.zip"))
  m <- tdc$.tdc_zip_members(files)
  expect_setequal(m$path, c("bundle.zip/notes.doc", "bundle.zip/fig.svg"))
  out <- tdc$.tdc_check_formats(files, m, rules)
  st <- stats::setNames(out$findings$status, out$findings$path)
  expect_equal(st[["bundle.zip/notes.doc"]], "warn")
  expect_equal(st[["bundle.zip/fig.svg"]], "warn")   # unpacked and read: it has a script
})

# -- 2.2 and 2.3 names -------------------------------------------------------------

test_that(".tdc_check_name_characters", {
  files <- files_of(c("Raw data/a b.csv", "Raw data/c&d.csv", "Raw data/résumé.txt",
                      "Raw data/results (final).csv", "Raw data/fine_name-1.csv"))
  out <- tdc$.tdc_check_name_characters(files, "Raw data", rules)
  st <- stats::setNames(out$findings$status, out$findings$path)
  expect_equal(st[["Raw data/"]], "fail")                  # a folder, reported once
  expect_equal(st[["Raw data/a b.csv"]], "fail")           # a space
  expect_equal(st[["Raw data/c&d.csv"]], "fail")           # a forbidden character
  expect_equal(st[["Raw data/résumé.txt"]], "warn")  # an accented letter
  expect_match(out$findings$problem[out$findings$path == "Raw data/results (final).csv"], "a space; other special characters")
  expect_false("Raw data/fine_name-1.csv" %in% names(st))
  expect_equal(out$item$status, "fail")
  ok <- tdc$.tdc_check_name_characters(files_of("data/a.csv"), "data", rules)
  expect_equal(ok$item$status, "pass")
})

test_that(".tdc_check_name_characters: a package without folders", {
  # paste0(character(0), "/") is "/": this crashed every package without subfolders
  out <- tdc$.tdc_check_name_characters(files_of(c("a b.csv", "b.csv")), character(0), rules)
  expect_equal(out$findings$path, "a b.csv")
  expect_equal(out$item$status, "fail")
  expect_equal(nrow(tdc$.tdc_names(files_of("b.csv"), character(0))), 1)
})

test_that(".tdc_naming_rules: metacheck's naming rules, from its newer or older function", {
  expect_equal(tdc$.tdc_naming_rules("raw data.csv"), "spaces")
  expect_equal(tdc$.tdc_naming_rules("c&d.csv"), "special-characters")
  expect_equal(tdc$.tdc_naming_rules("fine_name-1.csv"), character(0))
  # metacheck before 0.5.2 has .file_naming_check_one() only
  old <- new.env()
  old$.file_naming_check_one <- function(file_name) data.frame(rule = "spaces", detail = "contains a space")
  expect_equal(tdc$.tdc_naming_rules("a b.csv", ns = old), "spaces")
})

test_that(".tdc_name_styles", {
  expect_equal(tdc$.tdc_name_styles("raw_data.csv"), "snake_case")
  expect_equal(tdc$.tdc_name_styles("raw-data.csv"), "kebab-case")
  expect_equal(tdc$.tdc_name_styles("rawData.csv"), "camelCase/PascalCase")
  expect_equal(tdc$.tdc_name_styles("Raw_data-YYYYMMDD-v0.2-Title.csv"), c("snake_case", "kebab-case"))
  # dates, a leading number and leading or trailing underscores do not count
  expect_length(tdc$.tdc_name_styles("session_01-05-2024.csv"), 0)
  expect_length(tdc$.tdc_name_styles("session_2024-05-03.csv"), 0)
  expect_length(tdc$.tdc_name_styles("__init__.py"), 0)
  expect_equal(tdc$.tdc_name_styles("01_raw-data.csv"), "kebab-case")
})

test_that(".tdc_check_name_conventions", {
  files <- files_of(c("data/s_20240501.csv", "data/s_01-05-2024.csv", "data/s_2024-05-03.csv",
                      "data/Raw_data-YYYYMMDD-v1.csv", "data/pp1.csv", "data/pp2.csv", "data/pp10.csv",
                      "mixed/raw_data.csv", "mixed/rawData.csv"))
  out <- tdc$.tdc_check_name_conventions(files, c("data", "mixed"), rules)
  p <- out$findings$problem
  names(p) <- out$findings$path
  expect_match(p[["data/s_20240501.csv"]], "written as YYYYMMDD")
  expect_match(p[["data/s_01-05-2024.csv"]], "written as DD-MM-YYYY")
  expect_false("data/s_2024-05-03.csv" %in% names(p))
  expect_match(p[["data/Raw_data-YYYYMMDD-v1.csv"]], "date placeholder `YYYYMMDD`")
  expect_true(all(c("data/pp1.csv", "data/pp2.csv") %in% names(p)))   # no leading zeros
  expect_false("data/pp10.csv" %in% names(p))
  expect_match(p[["mixed/"]], "names mix snake_case, camelCase/PascalCase")
  expect_true(all(out$findings$status == "warn"))
})

# -- 2.4 junk ------------------------------------------------------------------------

test_that(".tdc_check_junk", {
  useless <- data.frame(file_path = c("a/.DS_Store", ".git/config"), kind = c("operating system", "version control"))
  out <- tdc$.tdc_check_junk(useless, "__MACOSX/", rules)
  st <- stats::setNames(out$findings$status, out$findings$path)
  expect_equal(st[["a/.DS_Store"]], "fail")
  expect_equal(st[[".git/config"]], "warn")
  expect_equal(st[["__MACOSX/"]], "fail")   # beside the package folder
  expect_equal(out$item$status, "fail")
  expect_equal(tdc$.tdc_check_junk(NULL, character(0), rules)$item$status, "pass")
})

# -- 2.5 personal data ---------------------------------------------------------------

test_that(".tdc_elfproef", {
  expect_true(tdc$.tdc_elfproef("111222333"))
  expect_false(tdc$.tdc_elfproef("123456789"))
  expect_true(tdc$.tdc_elfproef("11222333") == tdc$.tdc_elfproef("011222333"))
  expect_false(tdc$.tdc_elfproef("000000000"))
  expect_false(tdc$.tdc_elfproef("12345"))
})

test_that(".tdc_personal_data", {
  dc <- list(
    findings = data.frame(source_file = "raw.csv", column = "email", check = "Personal info (values)"),
    previews = list("raw.csv" = data.frame(bsn = rep(c("111222333", "123456782"), 5),
                                           phone = rep(c("06-12345678", "+31 40 247 9111"), 5),
                                           score = 1:10)))
  files <- files_of(c("raw.csv", "data/pseudonymisation_key.csv", "data/keyboard.csv"))
  pd <- tdc$.tdc_personal_data(dc, files, rules)
  kinds <- paste(pd$column, pd$kind)
  expect_true(any(grepl("^email ", kinds)))
  expect_true(any(grepl("^bsn .*BSN", kinds)))
  expect_true(any(grepl("^phone .*Phone", kinds)))
  expect_false(any(pd$column == "score"))
  expect_equal(pd$path[pd$kind == "a pseudonymisation key file"], "data/pseudonymisation_key.csv")
  expect_true(all(pd$status == "fail"))
  out <- tdc$.tdc_check_personal_data(pd, 1)
  expect_equal(out$item$status, "fail")
  expect_equal(nrow(out$table), 4)   # one row per column, plus the key file
  expect_equal(tdc$.tdc_check_personal_data(pd[0, ], 1)$item$status, "pass")
})

# -- 2.6 codebook ------------------------------------------------------------------

test_that(".tdc_check_codebook_columns", {
  cb <- list(summary_table = data.frame(codebook_var_n = 2),
             table = data.frame(source_file = "raw.csv", column_name = c("a", "b", "c"),
                                label_status = c("labelled", "unlabelled", "conflicted"),
                                label_source = "codebook.csv"))
  out <- tdc$.tdc_check_codebook_columns(cb, rules)
  expect_equal(out$item$status, "warn")
  expect_equal(out$findings$column_name, "b")
  cb$summary_table$codebook_var_n <- 0
  expect_equal(tdc$.tdc_check_codebook_columns(cb, rules)$item$status, "na")
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules)$item$status, "na")
})

# -- 2.7 missing values ----------------------------------------------------------------

test_that(".tdc_missing_notations reads SPSS columns with labels", {
  # a labelled text column stopped with "Can't convert vec_data(x)"
  skip_if_not_installed("haven")
  expect_equal(tdc$.tdc_missing_notations(haven::labelled(c("a", "", "b"), c(A = "a"))),
               "empty cells")
  expect_equal(tdc$.tdc_missing_notations(haven::labelled(c(1, -99, 3), c(Missing = -99))),
               "-99")
})

test_that(".tdc_missing_notations", {
  expect_equal(tdc$.tdc_missing_notations(c("1", "", "2")), "empty cells")
  expect_setequal(tdc$.tdc_missing_notations(c("1", "NA", "n/a", ".")), c("NA", "N/A", "."))
  expect_setequal(tdc$.tdc_missing_notations(c(1, 2, -999, NA)), c("empty cells", "-999"))
  # a code is no code in a column with real negative values
  expect_equal(tdc$.tdc_missing_notations(c(-1.5, 2, -999)), character(0))
  expect_equal(tdc$.tdc_missing_notations(c("a", "b")), character(0))
})

test_that(".tdc_check_missing_units reads CSV files as written", {
  d <- withr::local_tempdir()
  writeLines(c("id,score,weight_kg,height", "1,3,70,", "2,-999,NA,180", "3,4,80,175"), file.path(d, "raw.csv"))
  files <- files_of("raw.csv", location = file.path(d, "raw.csv"))
  dc <- list(previews = list("raw.csv" = utils::read.csv(file.path(d, "raw.csv"))),
             table = data.frame(source_file = "raw.csv", column_name = c("id", "score", "weight_kg", "height"),
                                representation = "numeric", role = c("identifier", "measure", "measure", "measure"),
                                unit = NA_character_))
  out <- tdc$.tdc_check_missing_units(dc, files, "- height: body height in cm", rules)
  expect_equal(out$item$status, "warn")
  expect_match(out$findings$notations, "empty cells")
  expect_match(out$findings$notations, "-999")
  expect_match(out$findings$notations, "NA")
  # units: weight_kg by its name, height by the README line; score has none
  expect_match(out$note, "`score`")
  expect_false(grepl("`weight_kg`|`height`|`id`", out$note))
})

test_that(".tdc_check_missing_units: a CSV in the Windows (Latin-1) encoding", {
  d <- withr::local_tempdir()
  # "José" with é as the single Latin-1 byte E9, as Excel saves CSV on Windows
  writeBin(c(charToRaw("name,score\nJos"), as.raw(0xe9), charToRaw(",3\nAnn,\n")), file.path(d, "raw.csv"))
  files <- files_of("raw.csv", location = file.path(d, "raw.csv"))
  dc <- list(previews = list("raw.csv" = data.frame(name = c("Jose", "Ann"), score = c(3, NA))),
             table = data.frame(source_file = "raw.csv", column_name = c("name", "score"),
                                representation = c("text", "numeric"), role = "measure", unit = NA_character_))
  out <- tdc$.tdc_check_missing_units(dc, files, "", rules)   # stopped: "input string 1 is invalid UTF-8"
  expect_true(out$item$status %in% c("pass", "warn"))
  raw <- tdc$.tdc_raw_table(files[1, ], NULL)
  expect_true(all(validUTF8(raw$name)))
  expect_equal(raw$name[[1]], "José")
})

test_that(".tdc_check_data_readable", {
  expect_equal(tdc$.tdc_check_data_readable(character(0), NULL, rules)$item$status, "pass")
  out <- tdc$.tdc_check_data_readable("broken.xlsx: zip file cannot be opened", NULL, rules)
  expect_equal(out$item$status, "manual")
  expect_match(out$item$found, "`broken.xlsx`")
  expect_equal(out$table[["Why it could not be opened"]], "zip file cannot be opened")
  # a text file with a spreadsheet's extension (as ImageJ saves Results.xls),
  # with data_check's reason, which names the file's place on this computer
  d <- withr::local_tempdir()
  writeLines(c("Image\tArea", "a.tif\t3"), file.path(d, "Results.xls"))
  files <- files_of("fig1/Results.xls", location = file.path(d, "Results.xls"))
  txt <- tdc$.tdc_check_data_readable(
    sprintf("Results.xls: \n  filepath: %s\n  libxls error: Unable to open file", file.path(d, "Results.xls")),
    NULL, rules, files)
  expect_equal(txt$table$File, "`fig1/Results.xls`")
  expect_match(txt$table[["Why it could not be opened"]], "text file \\(tab-separated values\\).*rename it to .tsv")
  expect_false(grepl(d, txt$item$found, fixed = TRUE))
  expect_match(txt$item$todo, "extension of what they hold")
  expect_equal(tdc$.tdc_unreadable_reason("a.csv", NA, sprintf("cannot open '%s/a.csv' now", d)), "cannot open a.csv now")
  # an empty file is called empty, not unreadable (scienceverse/surf-research-cloud#10)
  file.create(file.path(d, "empty.sav"))
  expect_equal(tdc$.tdc_unreadable_reason("empty.sav", file.path(d, "empty.sav"),
                                          "Failed to parse empty.sav: Unable to read from file."),
               "The file is empty (0 bytes).")
  # an R data file that needs a package the check lacks is not called broken (#4, item 8a)
  pkg <- tdc$.tdc_check_data_readable(
    c("dates.rds: there is no package called \u2018lubridate\u2019",
      "model.RData: unable to load required package 'lme4'",
      "broken.xlsx: zip file cannot be opened"), NULL, rules)
  expect_match(pkg$table[["Why it could not be opened"]][1:2],
               "needs the R package '(lubridate|lme4)' to be opened.*Anyone without that package")
  expect_match(pkg$item$todo, "- Share files that need an R package to be opened in an open format", fixed = TRUE)
  expect_match(pkg$item$todo, "- Open the other files yourself", fixed = TRUE)
  only_pkg <- tdc$.tdc_check_data_readable("dates.rds: there is no package called 'lubridate'", NULL, rules)
  expect_false(grepl("Open ", only_pkg$item$todo))
  # columns metacheck read only as their plain stored numbers: a warning
  cols <- data.frame(source_file = c("trials.rds", "trials.rds", "other.csv"),
                     column_name = c("id", "dur", "x"),
                     needs_package = c("", "Duration, from the R package lubridate", ""))
  conv <- tdc$.tdc_check_data_readable(character(0), NULL, rules,
                                       files_of("data/trials.rds"), cols)
  expect_equal(conv$item$status, "warn")
  expect_match(conv$item$found, "`data/trials.rds` (column `dur`: Duration, from the R package lubridate)", fixed = TRUE)
  expect_match(conv$item$todo, "open format such as CSV", fixed = TRUE)
  expect_equal(conv$findings$path, "data/trials.rds")
  # an .rds file made with save() (#5, item 3)
  ws <- tdc$.tdc_check_data_readable(character(0), NULL, rules, files_of("Weighting/demos.rds"), NULL,
                                     data.frame(source_file = "demos.rds", check = "R workspace named .rds"))
  expect_equal(ws$item$status, "warn")
  expect_match(ws$item$found, "saved with save() instead of saveRDS(), so readRDS() cannot open it: `Weighting/demos.rds`", fixed = TRUE)
  expect_match(ws$item$todo, "Rename .rds files made with save() to .RData", fixed = TRUE)
  # no such columns: still a pass
  cols$needs_package <- ""
  expect_equal(tdc$.tdc_check_data_readable(character(0), NULL, rules, NULL, cols)$item$status, "pass")
  stopped <- tdc$.tdc_check_data_readable(character(0), simpleError("out of memory"), rules)
  expect_equal(stopped$item$status, "manual")
  expect_match(stopped$item$found, "data_check.*out of memory")
})

# -- 2.8 code and zipped ----------------------------------------------------------------

test_that(".tdc_check_code", {
  expect_equal(tdc$.tdc_check_code(NULL, rules)$item$status, "na")
  expect_equal(tdc$.tdc_check_code(list(traffic_light = "na"), rules)$item$status, "na")
  cc <- list(traffic_light = "yellow", report = "#### Code Comments",
             table = data.frame(file_name = c("a.py", "b.py"), file_path = c("code/a.py", "code/b.py"),
                                language = "Python", percentage_comment = c(0, 20),
                                code_abs_path = c(0, 1), absolute_paths = c("", "C:/Users/me/data")),
             version_pin = list(pinned = FALSE))
  out <- tdc$.tdc_check_code(cc, rules)
  expect_equal(out$item$status, "warn")
  expect_match(out$item$found, "2 code files: 2 Python.", fixed = TRUE)
  expect_match(out$item$found, "- 1 file has no comments: `code/a.py`.", fixed = TRUE)
  expect_match(out$item$found, "`C:/Users/me/data` in `code/b.py`", fixed = TRUE)
  expect_match(out$item$todo, "- Replace the absolute paths", fixed = TRUE)
  expect_match(out$item$todo, "requirements.txt", fixed = TRUE)
  expect_false(grepl("renv", out$item$todo))
  expect_true("###### Code Comments" %in% out$note)
  green <- tdc$.tdc_check_code(list(traffic_light = "green"), rules)$item
  expect_equal(green$status, "pass")
  expect_equal(green$found, "No problems were found.")
  expect_equal(green$todo, "")
})

test_that(".tdc_check_code_runs", {
  # not asked to run the code
  expect_equal(tdc$.tdc_check_code_runs(NULL, FALSE, rules)$item$status, "na")
  # asked, but no code
  expect_equal(tdc$.tdc_check_code_runs(NULL, TRUE, rules)$item$status, "na")
  # reproducibility_check failed
  out <- tdc$.tdc_check_code_runs(simpleError("no docker"), TRUE, rules)
  expect_equal(out$item$status, "manual")
  expect_match(out$item$found, "no docker", fixed = TRUE)
  # every script ran
  rp <- list(traffic_light = "green", report = "#### Run",
             run_results = data.frame(file_name = c("a.R", "b.py"), outcome = "ran_ok", error = ""))
  out <- tdc$.tdc_check_code_runs(rp, TRUE, rules)
  expect_equal(out$item$status, "pass")
  expect_match(out$item$found, "2 of 2 scripts were run: 2 without an error", fixed = TRUE)
  expect_equal(out$item$todo, "")
  expect_true("###### Run" %in% out$note)
  # an error and a missing input
  rp$run_results <- data.frame(file_name = c("a.R", "b.py", "c.R"),
                               outcome = c("ran_ok", "errored", "skipped_missing_inputs"),
                               error = c("", "Traceback ...\nFileNotFoundError: data.csv", ""))
  out <- tdc$.tdc_check_code_runs(rp, TRUE, rules)
  expect_equal(out$item$status, "warn")
  expect_match(out$item$found, "- `b.py`: \"FileNotFoundError: data.csv\"", fixed = TRUE)
  expect_match(out$item$found, "files they read are not in the package: `c.R`", fixed = TRUE)
  expect_match(out$item$todo, "- Make each script run", fixed = TRUE)
  expect_match(out$item$todo, "- Add the files the scripts read", fixed = TRUE)
  # the time for all scripts together ran out (#4, item 6)
  rp$run_results <- data.frame(file_name = c("a.R", "b.R"), outcome = c("ran_ok", "skipped_time_limit"),
                               error = c("", "not started: the time for all scripts together had run out"))
  out <- tdc$.tdc_check_code_runs(rp, TRUE, rules)
  expect_equal(out$item$status, "warn")
  expect_match(out$item$found, "1 of 2 scripts was run", fixed = TRUE)
  expect_match(out$item$found, "the time for all scripts together had run out: `b.R`", fixed = TRUE)
  expect_match(out$item$todo, "how long the scripts take to run", fixed = TRUE)
})

test_that(".tdc_check_zipped", {
  expect_equal(tdc$.tdc_check_zipped(list(zipped = FALSE), files_of("a.csv"), rules)$item$status, "pass")
  expect_equal(tdc$.tdc_check_zipped(list(zipped = TRUE), files_of("a.csv"), rules)$item$status, "fail")
  out <- tdc$.tdc_check_zipped(list(zipped = FALSE), files_of(c("a.csv", "data/b.7z")), rules)
  expect_equal(out$item$status, "fail")
  expect_match(out$item$detail, "data/b.7z")

  # Remote single-zip deposit peeked by repo_check
  rem1 <- files_of(c("bundle.zip/a.mp4", "bundle.zip/b.mp4"))
  rem1$archive_url <- "https://data.4tu.nl/bundle.zip"
  z1 <- tdc$.tdc_check_zipped(list(zipped = FALSE, remote = TRUE), rem1, rules)
  expect_equal(z1$item$status, "fail")
  expect_match(z1$item$found, "holds the package as one zip archive: `bundle.zip`", fixed = TRUE)

  # Single-file gzip compression uses "compressed file" wording
  gz <- tdc$.tdc_check_zipped(list(zipped = FALSE), files_of("data.csv.gz"), rules)
  expect_equal(gz$item$status, "fail")
  expect_match(gz$item$found, "1 compressed file")
})

test_that("unfetched remote files trigger manual status instead of false passes", {
  # Format requirement check on undownloaded PDF -> manual (not pass) with accurate wording
  pdf_rem <- files_of("paper.pdf", data_type = "documentation", location = NA_character_)
  fmt <- tdc$.tdc_check_formats(pdf_rem, tdc$.tdc_zip_members(pdf_rem), rules)
  expect_equal(fmt$findings$status, "manual")
  expect_equal(fmt$item$status, "manual")
  expect_match(fmt$item$found, "could not be inspected inside \\(not downloaded, or too large to be unpacked here\\)")
  expect_false(grepl("not on TU/e's list", fmt$item$found, fixed = TRUE))

  # Remote single-tar archive says "tar archive", not "zip archive", and duplicate basenames count both
  tar_rem <- files_of("bundle.tar/a.csv")
  tar_rem$archive_url <- "https://example.org/bundle.tar"
  tar_rem$archive_format <- "tar"
  zt <- tdc$.tdc_check_zipped(list(zipped = FALSE, remote = TRUE), tar_rem, rules)
  expect_match(zt$item$found, "one tar archive: `bundle.tar`", fixed = TRUE)

  dup_arch <- files_of(c("data.zip/a.csv", "data.zip/b.csv"))
  dup_arch$archive_url <- c("https://example.org/1/data.zip", "https://example.org/2/data.zip")
  zd <- tdc$.tdc_check_zipped(list(zipped = FALSE, remote = TRUE), dup_arch, rules)
  expect_match(zd$item$found, "holds 2 archives")

  # code_runs never passes on inconclusive outcomes (not_downloaded, docker_failed, unknown)
  for (oc in c("not_downloaded", "docker_failed", "needs_internet", "mystery_outcome")) {
    rp_inc <- list(traffic_light = "yellow", report = "",
                   run_results = data.frame(file_name = "a.R", outcome = oc, error = ""))
    expect_equal(tdc$.tdc_check_code_runs(rp_inc, TRUE, rules)$item$status, "manual", info = oc)
  }

  # Missing codebook triggers manual instead of "No codebook was found"
  acq_cb <- list(mode = "remote", n_data_listed = 1L, n_data_missing = 0L,
                 n_codebook_missing = 1L, listing_incomplete = FALSE)
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_cb)$item$status, "manual")

  # Content checks gated when data or code files were not downloaded
  acq_miss <- list(mode = "remote", n_data_listed = 3L, n_data_missing = 2L,
                   n_code_listed = 2L, n_code_missing = 1L)
  expect_equal(tdc$.tdc_check_data_readable(character(0), NULL, rules, acq = acq_miss)$item$status, "manual")
  empty_pd <- data.frame(path = character(0), column = character(0), kind = character(0), status = character(0))
  expect_equal(tdc$.tdc_check_personal_data(empty_pd, 1L, acq = acq_miss)$item$status, "manual")
  expect_equal(tdc$.tdc_check_missing_units(list(previews = list()), files_of("a.csv"), "", rules, acq = acq_miss)$item$status, "manual")
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_miss)$item$status, "manual")
  expect_equal(tdc$.tdc_check_code(list(traffic_light = "green"), rules, acq = acq_miss)$item$status, "manual")
  expect_equal(tdc$.tdc_check_code_runs(NULL, TRUE, rules, acq = acq_miss)$item$status, "manual")
})

test_that("listing_incomplete, non-runnable code_runs, CSV truncation, and report-literal escaping work", {
  # Partial listing prevents false passes and false absence fails across checks
  clean_files <- files_of(c("data/a.csv"), data_type = "data")
  expect_equal(tdc$.tdc_check_depth(clean_files, "data", rules, listing_incomplete = TRUE)$status, "manual")
  expect_equal(tdc$.tdc_check_layout(clean_files, "data", rules, listing_incomplete = TRUE)$status, "manual")
  expect_equal(tdc$.tdc_check_classification(clean_files, rules, listing_incomplete = TRUE)$status, "manual")
  expect_equal(tdc$.tdc_check_formats(clean_files, tdc$.tdc_zip_members(clean_files), rules, listing_incomplete = TRUE)$item$status, "manual")
  expect_equal(tdc$.tdc_check_formats(clean_files, tdc$.tdc_zip_members(clean_files), rules, opaque_archives = "data/bundle.tar.gz")$item$status, "manual")
  expect_equal(tdc$.tdc_check_name_characters(clean_files, "data", rules, listing_incomplete = TRUE)$item$status, "manual")
  expect_equal(tdc$.tdc_check_name_conventions(clean_files, "data", rules, listing_incomplete = TRUE)$item$status, "manual")
  expect_equal(tdc$.tdc_check_junk(NULL, character(0), rules, listing_incomplete = TRUE)$item$status, "manual")
  expect_equal(tdc$.tdc_check_zipped(list(zipped = FALSE), clean_files, rules, listing_incomplete = TRUE)$item$status, "manual")
  # Observed archive still fails even when listing is incomplete
  expect_equal(tdc$.tdc_check_zipped(list(zipped = FALSE), files_of("a.zip"), rules, listing_incomplete = TRUE)$item$status, "fail")
  # Missing ethics/consent on confirmed human participants is manual (not fail) when listing is incomplete
  eth_inc <- tdc$.tdc_check_ethics_docs("yes", list(), clean_files, list(), rules, listing_incomplete = TRUE)
  expect_equal(eth_inc$status, c("manual", "manual"))

  # code_runs returns "na" (not green "0 of 0") when only non-standalone outcomes exist
  rp_helper <- list(traffic_light = "green", report = "",
                    run_results = data.frame(file_name = c("helpers.R", "empty.R"),
                                             outcome = c("defines_functions", "empty"),
                                             error = c("", "")))
  cr_helper <- tdc$.tdc_check_code_runs(rp_helper, TRUE, rules)
  expect_equal(cr_helper$item$status, "na")
  expect_false(grepl("0 of 0", cr_helper$item$found, fixed = TRUE))

  # CSV row truncation in .tdc_raw_table records truncated attribute and gates missing_values
  big_csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", paste0(1:5, ",", 1:5)), big_csv)
  f_big <- files_of("big.csv", data_type = "data", location = big_csv)
  raw_trunc <- tdc$.tdc_raw_table(f_big[1, ], data.frame(a = 1:5), max_rows = 3L)
  expect_equal(nrow(raw_trunc), 3L)
  expect_true(isTRUE(attr(raw_trunc, "truncated")))

  # Untrusted names/errors containing backticks and HTML tags are safely escaped
  evil_name <- "bad`name<img src=x>.csv"
  nc_evil <- tdc$.tdc_check_name_characters(files_of(evil_name), character(0), rules)
  expect_identical(nc_evil$table$Name, "``bad`name<img src=x>.csv``")
  expect_match(nc_evil$table$Problem, "`` ` ``", fixed = TRUE)
  rp_evil <- list(traffic_light = "yellow", report = "",
                  run_results = data.frame(file_name = "a`b.R", outcome = "errored",
                                           error = "Error: <script>alert(1)</script> [link](http://x)"))
  cr_evil <- tdc$.tdc_check_code_runs(rp_evil, TRUE, rules)
  expect_false(grepl("<script>", cr_evil$item$found, fixed = TRUE))
  expect_match(cr_evil$item$found, "&lt;script&gt;", fixed = TRUE)
  expect_match(cr_evil$item$found, "``a`b.R``", fixed = TRUE)
})
