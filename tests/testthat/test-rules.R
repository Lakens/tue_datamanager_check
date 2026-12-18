test_that("the rule files load", {
  expect_named(rules, c("formats", "open_formats", "layouts", "components", "readme",
                        "personal", "severity", "limits", "dir"))
  expect_true(all(rules$severity %in% tdc$.tdc_status_levels))
  expect_true(all(vapply(rules$formats, function(f) f$level %in% c("preferred", "non-preferred"), logical(1))))
  ids <- vapply(rules$components, function(c) c$id, character(1))
  expect_false(any(duplicated(ids)))
  expect_true(all(c("manuscript", "methodology", "ethics", "consent", "codebook", "raw_data") %in% ids))
  expect_true(all(c("max_depth", "min_layout_coverage", "flat_max_files", "min_contacts") %in% names(rules$limits)))
})

test_that("every severity the code asks for is in severity.json", {
  code <- unlist(lapply(c(list.files(file.path(mod_dir, "R"), "\\.R$", full.names = TRUE), mod_file),
                        readLines, warn = FALSE))
  used <- unique(unlist(regmatches(code, gregexpr('(?<=\\.tdc_sev\\(rules, ")[a-z0-9-]+', code, perl = TRUE))))
  expect_gt(length(used), 30)
  expect_setequal(used, names(rules$severity))
  expect_error(tdc$.tdc_sev(rules, "no-such-finding"), "No severity")
})

test_that(".tdc_item keeps what was found and what to do apart", {
  it <- tdc$.tdc_item("x", "2", "Title", "warn", c("Found one.", "Found two."), "Do this.", NULL, NA)
  expect_equal(it$found, "Found one. Found two.")
  expect_equal(it$todo, "Do this.")
  expect_equal(it$why, "")
  expect_equal(it$note, "")
  expect_equal(it$detail, "Found one. Found two. Do this.")
  # pieces that start with "- " become a list after the sentences
  it <- tdc$.tdc_item("x", "2", "Title", "warn", c("Three files.", "- a", "- b"), c("- Do a.", "- Do b."))
  expect_equal(it$found, "Three files.\n\n- a\n- b")
  expect_equal(it$todo, "- Do a.\n- Do b.")
  expect_equal(it$detail, "Three files.\n\n- a\n- b\n\n- Do a.\n- Do b.")
})

test_that(".tdc_check_failed", {
  row <- tdc$.tdc_check_failed("formats", "2", "File formats", simpleError("bad\n input."))
  expect_equal(row$status, "manual")
  expect_equal(row$found, "This check could not be completed, because of an error: bad input.")
  expect_match(row$todo, "Check this by hand")
  row2 <- tdc$.tdc_check_failed("code_check", "2", "Code check", simpleError("x"), what = "metacheck's code_check")
  expect_match(row2$found, "^metacheck's code_check could not be completed")
})

test_that(".tdc_worst", {
  expect_equal(tdc$.tdc_worst(c("pass", "warn", "manual")), "warn")
  expect_equal(tdc$.tdc_worst(c("pass", "fail", NA)), "fail")
  expect_equal(tdc$.tdc_worst(character(0)), "pass")
  expect_equal(tdc$.tdc_worst("na"), "na")
})

test_that(".tdc_norm_name", {
  expect_equal(tdc$.tdc_norm_name("3 Code & Script"), "code and script")
  expect_equal(tdc$.tdc_norm_name("01_raw-data"), "raw data")
  expect_equal(tdc$.tdc_norm_name("Fig.1"), "fig 1")
})

test_that(".tdc_list", {
  expect_equal(tdc$.tdc_list(c("a", "b")), "a, b")
  expect_equal(tdc$.tdc_list(letters[1:7], 3), "a, b, c and 4 more")
  expect_equal(tdc$.tdc_list(c("a", NA, "a")), "a")
})

test_that(".tdc_read_text rejects binary/document containers and preserves UTF-16 text", {
  expect_null(tdc$.tdc_read_text(NULL))
  expect_null(tdc$.tdc_read_text(NA_character_))

  # Binary extension rejected (OSF sx86c ReadMe.pdf)
  pdf <- withr::local_tempfile(fileext = ".pdf")
  writeBin(charToRaw("%PDF-1.7\n1 0 obj\n"), pdf)
  expect_null(tdc$.tdc_read_text(pdf))

  # Magic bytes rejected even if misnamed .txt
  disguised_pdf <- withr::local_tempfile(fileext = ".txt")
  writeBin(charToRaw("%PDF-1.4\nbinary"), disguised_pdf)
  expect_null(tdc$.tdc_read_text(disguised_pdf))

  disguised_zip <- withr::local_tempfile(fileext = ".txt")
  writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, 0x14, 0x00)), disguised_zip)
  expect_null(tdc$.tdc_read_text(disguised_zip))

  disguised_rtf <- withr::local_tempfile(fileext = ".txt")
  writeBin(charToRaw("{\\rtf1\\ansi hello}"), disguised_rtf)
  expect_null(tdc$.tdc_read_text(disguised_rtf))

  # Unrecognized binary files disguised as README.md (GIF89a, raw control bytes, NUL-laden binary)
  disguised_gif <- withr::local_tempfile(fileext = ".md")
  writeBin(c(charToRaw("GIF89a"), as.raw(c(0x01, 0x00, 0x01, 0x00, 0x80, 0x00, 0x00, 0xff, 0xff, 0xff, 0x00, 0x00, 0x00, 0x2c, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x01, 0x00, 0x00, 0x02, 0x02, 0x44, 0x01, 0x00, 0x3b))), disguised_gif)
  expect_null(tdc$.tdc_read_text(disguised_gif))

  disguised_blob <- withr::local_tempfile(fileext = ".md")
  writeBin(as.raw(c(0x41, 0x42, 0x01, 0x02, 0x03, 0x04, 0x07, 0x1b, 0x7f, 0x43, 0x44)), disguised_blob)
  expect_null(tdc$.tdc_read_text(disguised_blob))

  # Valid Latin-1 text (no NULs/control bytes) still decodes cleanly
  latin1_file <- withr::local_tempfile(fileext = ".txt")
  writeBin(c(charToRaw("Study by M"), as.raw(0xfc), charToRaw("ller\n")), latin1_file)
  expect_equal(tdc$.tdc_read_text(latin1_file), "Study by M\u00fcller\n")

  # UTF-16LE (BOM-less & BOM-prefixed with accents + non-Latin) and UTF-16BE decode cleanly
  utf16 <- withr::local_tempfile(fileext = ".txt")
  bytes <- as.raw(c(0x48, 0x00, 0x65, 0x00, 0x6c, 0x00, 0x6c, 0x00, 0x6f, 0x00))
  writeBin(bytes, utf16)
  expect_equal(tdc$.tdc_read_text(utf16), "Hello")

  # UTF-16LE with BOM: "Café α" (C=0043, a=0061, f=0066, é=00E9, ' '=0020, α=03B1)
  utf16_bom <- withr::local_tempfile(fileext = ".txt")
  writeBin(as.raw(c(0xff, 0xfe, 0x43, 0x00, 0x61, 0x00, 0x66, 0x00, 0xe9, 0x00, 0x20, 0x00, 0xb1, 0x03)), utf16_bom)
  expect_equal(tdc$.tdc_read_text(utf16_bom), "Caf\u00e9 \u03b1")

  # UTF-16BE with BOM: "Café"
  utf16be <- withr::local_tempfile(fileext = ".txt")
  writeBin(as.raw(c(0xfe, 0xff, 0x00, 0x43, 0x00, 0x61, 0x00, 0x66, 0x00, 0xe9)), utf16be)
  expect_equal(tdc$.tdc_read_text(utf16be), "Caf\u00e9")
})

test_that(".tdc_code_fence and .tdc_inline_code prevent Markdown breakout from untrusted names and READMEs", {
  expect_equal(tdc$.tdc_code_fence("plain text"), "```")
  expect_equal(tdc$.tdc_code_fence("a ```r\n1+1\n``` b"), "````")
  expect_equal(tdc$.tdc_code_fence("````\n<script>alert(1)</script>\n````"), "`````")
  expect_equal(tdc$.tdc_inline_code("evil`name\n<img/>"), "``evil`name <img/>``")
  expect_equal(tdc$.tdc_inline_code("`leading"), "`` `leading ``")

  rd <- list(
    sections = NULL,
    revised = list(text = "Intro\n```\n<script>alert(1)</script>\n```\n:::",
                   added = "foo`bar", file = "/tmp/my`pkg_README_revised.txt", note = NULL)
  )
  items <- tdc$.tdc_item("readme_exists", "1.2", "README", "pass", "ok")
  rep_lines <- tdc$.tdc_report_readme(items, rd)
  expect_true(any(grepl("````\nIntro", rep_lines, fixed = TRUE)))
  expect_true(any(grepl("``foo`bar``", rep_lines, fixed = TRUE)))
  expect_true(any(grepl("``my`pkg_README_revised.txt``", rep_lines, fixed = TRUE)))
})
