test_that(".tdc_package: a folder", {
  dir <- make_package(list("README.md" = "# x", "data/a.csv" = "a\n1"))
  pkg <- tdc$.tdc_package(dir)
  expect_equal(pkg$path, normalizePath(dir, winslash = "/"))
  expect_false(pkg$zipped)
  expect_null(pkg$wrapper)
  expect_null(tdc$.tdc_package(NULL)$path)
  expect_error(tdc$.tdc_package(file.path(dir, "nothing_here")), "No folder or file")
  expect_error(tdc$.tdc_package(file.path(dir, "README.md")), "folder, or a zip")
})

test_that(".tdc_package: a wrapper folder, its junk, and a zip", {
  dir <- make_package(list("my_package/README.md" = "# x", "my_package/data/a.csv" = "a\n1",
                           ".DS_Store" = "", "__MACOSX/._README.md" = ""))
  pkg <- tdc$.tdc_package(dir)
  expect_equal(pkg$wrapper, "my_package")
  expect_equal(basename(pkg$path), "my_package")
  expect_setequal(pkg$outer_junk, c(".DS_Store", "__MACOSX/"))

  zip_file <- file.path(withr::local_tempdir(), "my_package.zip")
  withr::with_dir(dir, utils::zip(zip_file, c("my_package", ".DS_Store", "__MACOSX"), flags = "-qr"))
  z <- tdc$.tdc_package(zip_file)
  expect_true(z$zipped)
  expect_equal(z$wrapper, "my_package")
  expect_true(file.exists(file.path(z$path, "data", "a.csv")))
  expect_setequal(z$outer_junk, c(".DS_Store", "__MACOSX/"))
})

test_that(".tdc_package: a wrapper folder with nothing beside it", {
  # paste0() gave an empty junk path, on which the junk check crashed
  dir <- make_package(list("my_package/data/a.csv" = "a\n1"))
  pkg <- tdc$.tdc_package(dir)
  expect_equal(pkg$wrapper, c("my_package", "data"))
  expect_length(pkg$outer_junk, 0)
  expect_equal(tdc$.tdc_check_junk(NULL, pkg$outer_junk, rules)$item$status, "pass")
})

test_that(".tdc_files and .tdc_folders", {
  dir <- make_package(list("README.md" = "# x", "data/raw/a.csv" = "a\n1", "code/run.R" = "x <- 1"))
  dir.create(file.path(dir, "empty"))
  files <- package_files(dir)
  expect_setequal(files$path, c("README.md", "data/raw/a.csv", "code/run.R"))
  expect_equal(files$ext[files$path == "code/run.R"], "r")
  expect_setequal(tdc$.tdc_folders(dir, files), c("data", "data/raw", "code", "empty"))
  expect_setequal(tdc$.tdc_folders(NULL, files), c("data", "data/raw", "code"))
})

test_that(".tdc_check_depth: deep empty folders and no deep file (#5, item 1)", {
  files <- data.frame(path = c("README.md", "reproduce/data/a.csv"))
  folders <- c("reproduce", "reproduce/data", "reproduce/data/00_raw", "reproduce/data/00_raw/w3")
  out <- tdc$.tdc_check_depth(files, folders, rules)
  expect_equal(out$status, tdc$.tdc_sev(rules, "too-deep"))
  expect_match(out$found, "Empty folders that deep: `reproduce/data/00_raw/w3/`", fixed = TRUE)
  expect_match(out$todo, "Bring these folders to at most 3 folder levels deep", fixed = TRUE)
  # a deep file is reported as before
  files <- data.frame(path = c("README.md", "a/b/c/d/e.csv"))
  deep <- tdc$.tdc_check_depth(files, c("a", "a/b", "a/b/c", "a/b/c/d"), rules)
  expect_match(deep$found, "The folders with these files: `a/b/c/d/` (1 file)", fixed = TRUE)
})

test_that(".tdc_normalise_url recognises URLs and bare/prefixed DOIs only", {
  expect_equal(tdc$.tdc_normalise_url("https://github.com/org/repo"), "https://github.com/org/repo")
  expect_equal(tdc$.tdc_normalise_url("  10.5281/zenodo.13136174  "), "https://doi.org/10.5281/zenodo.13136174")
  expect_equal(tdc$.tdc_normalise_url("doi:10.4121/decee3aa-f7e7-4cbe-b320-15c0d3fc8504"),
               "https://doi.org/10.4121/decee3aa-f7e7-4cbe-b320-15c0d3fc8504")
  expect_equal(tdc$.tdc_normalise_url("DOI: 10.5281/zenodo.13136174"),
               "https://doi.org/10.5281/zenodo.13136174")
  expect_equal(tdc$.tdc_normalise_url("doi.org/10.5281/zenodo.13136174"),
               "https://doi.org/10.5281/zenodo.13136174")
  expect_equal(tdc$.tdc_normalise_url("dx.doi.org/10.5281/zenodo.13136174"),
               "https://dx.doi.org/10.5281/zenodo.13136174")
  expect_null(tdc$.tdc_normalise_url("relative/local/folder"))
  expect_null(tdc$.tdc_normalise_url(""))
  expect_null(tdc$.tdc_normalise_url(NA_character_))
})

test_that(".tdc_safe_unzip rejects unsafe paths, duplicate targets, warnings, and partial extractions", {
  bad_zip <- file.path(withr::local_tempdir(), "evil.zip")
  for (entry in c("../escape.txt", "a\\..\\b.txt", "/etc/passwd", "C:\\evil.txt")) {
    testthat::with_mocked_bindings(
      unzip = function(zipfile, list = FALSE, ...) {
        if (isTRUE(list)) data.frame(Name = c("ok/file.txt", entry), Length = c(1, 1))
        else stop("should not extract")
      },
      .package = "utils",
      expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()), "unsafe paths", info = entry)
    )
  }

  # Listing warning fails loudly
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (isTRUE(list)) { warning("truncated central directory"); data.frame(Name = "ok/file.txt", Length = 4) }
      else stop("should not extract")
    },
    .package = "utils",
    expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()), "could not be opened cleanly")
  )

  # Duplicate normalised or case-colliding member destinations fail loudly
  # (names that differ only in capitals are two files on Linux: refused only
  # where one would overwrite the other, on Windows and macOS)
  one_case <- .Platform$OS.type == "windows" || identical(unname(Sys.info()[["sysname"]]), "Darwin")
  for (pair in list(c("ok/file.txt", "ok/./file.txt"), c("ok/Data.csv", "ok/data.csv"))) {
    refused <- one_case || !identical(pair, c("ok/Data.csv", "ok/data.csv"))
    testthat::with_mocked_bindings(
      unzip = function(zipfile, list = FALSE, ...) {
        if (isTRUE(list)) data.frame(Name = pair, Length = c(4, 4))
        else stop("should not extract")
      },
      .package = "utils",
      expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()),
                   if (refused) "duplicate member paths" else "should not extract")
    )
  }

  # Unverifiable (NA) member sizes fail loudly
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (isTRUE(list)) data.frame(Name = "ok/file.txt", Length = NA_real_)
      else stop("should not extract")
    },
    .package = "utils",
    expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()), "unverifiable sizes")
  )

  # Extraction warning (e.g. corrupt/partial zip) fails loudly
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (isTRUE(list)) data.frame(Name = "ok/file.txt", Length = 10)
      else { warning("corrupt archive"); character(0) }
    },
    .package = "utils",
    expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()), "could not be unpacked completely")
  )

  # Two-member archive returning only one extracted member without warning fails loudly
  partial_dir <- withr::local_tempdir()
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, exdir = ".", ...) {
      if (isTRUE(list)) data.frame(Name = c("a.txt", "b.txt"), Length = c(3, 3))
      else {
        p <- file.path(exdir, "a.txt")
        writeBin(charToRaw("abc"), p)
        p
      }
    },
    .package = "utils",
    expect_error(tdc$.tdc_safe_unzip(bad_zip, partial_dir), "could not be unpacked completely")
  )

  # Size mismatch on an extracted member fails loudly
  mismatch_dir <- withr::local_tempdir()
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, exdir = ".", ...) {
      if (isTRUE(list)) data.frame(Name = "a.txt", Length = 100)
      else {
        p <- file.path(exdir, "a.txt")
        writeBin(charToRaw("abc"), p)
        p
      }
    },
    .package = "utils",
    expect_error(tdc$.tdc_safe_unzip(bad_zip, mismatch_dir), "extracted size mismatch")
  )

  # Valid nested zip unpacks into a unique directory
  src <- make_package(list("nested/a.csv" = "x\n1"))
  z <- file.path(withr::local_tempdir(), "ok.zip")
  withr::with_dir(src, utils::zip(z, "nested/a.csv", flags = "-q"))
  dest <- tempfile("tdc_ok_")
  dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  out <- tdc$.tdc_safe_unzip(z, dest)
  expect_true(file.exists(file.path(dest, "nested", "a.csv")))
})

test_that(".tdc_list_remote passes check_ownership = FALSE and errors clearly on older metacheck", {
  seen_args <- NULL
  testthat::with_mocked_bindings(
    module_info = function(module) list(arg_defaults = list(local_path = NULL, check_ownership = TRUE)),
    module_run = function(paper, module, ...) {
      seen_args <<- list(...)
      list(table = data.frame(file_name = "a.csv", file_path = "a.csv", file_url = "https://example.org/a.csv"),
           useless_files = NULL)
    },
    .package = "metacheck",
    {
      rc <- tdc$.tdc_list_remote("https://github.com/org/repo")
      expect_identical(seen_args$check_ownership, FALSE)
      expect_equal(nrow(rc$table), 1L)
    }
  )

  # Older metacheck without check_ownership: refuse rather than merging table_not_checked
  testthat::with_mocked_bindings(
    module_info = function(module) list(arg_defaults = list(local_path = NULL)),
    module_run = function(paper, module, ...) {
      list(table = data.frame(), table_not_checked = data.frame(file_name = "a.csv"))
    },
    .package = "metacheck",
    expect_error(tdc$.tdc_list_remote("https://github.com/org/repo"), "metacheck >= 0.6.0.12")
  )
})

test_that(".tdc_total_bytes and .tdc_structure_files handle remote peeked archives accurately", {
  tbl <- data.frame(
    file_name = c("a.mp4", "b.mp4", "notes.txt"),
    file_path = c("bundle.zip/sub1/sub2/sub3/a.mp4", "bundle.zip/sub1/b.mp4", "notes.txt"),
    data_type = c("materials", "materials", "documentation"),
    doc_role = c(NA, NA, NA),
    file_size = c(5e8, 6e8, 1000),
    file_location = NA_character_,
    repo_url = "https://data.4tu.nl/datasets/abc",
    file_url = c(NA, NA, "https://data.4tu.nl/notes.txt"),
    archive_url = c("https://data.4tu.nl/bundle.zip", "https://data.4tu.nl/bundle.zip", NA),
    archive_member = c("sub1/sub2/sub3/a.mp4", "sub1/b.mp4", NA),
    archive_size = c(3e8, 3e8, NA_real_)
  )
  files <- tdc$.tdc_files(tbl)
  # Counts compressed archive_size ONCE (3e8), not uncompressed sum (1.1e9)
  expect_equal(tdc$.tdc_total_bytes(files), 3e8 + 1000)
  expect_equal(tdc$.tdc_remote_archives(files), "bundle.zip")

  # Structure view collapses peeked archive members to one container row
  sf <- tdc$.tdc_structure_files(files)
  expect_setequal(sf$path, c("notes.txt", "bundle.zip"))
  expect_equal(tdc$.tdc_folders(NULL, sf), character(0))
  # Deep path inside peeked zip does not trigger folder-depth warning
  expect_equal(tdc$.tdc_check_depth(sf, character(0), rules)$status, "pass")
})

test_that(".tdc_attach_locations updates locations without altering repo_check classification", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines("a\n1", f)
  files <- tdc$.tdc_files(data.frame(
    file_name = "a.csv", file_path = "data/a.csv",
    data_type = "data", doc_role = NA_character_,
    file_size = 4, file_location = NA_character_, repo_url = "https://osf.io/xyz"
  ))
  dc_struct <- data.frame(
    file_name = "a.csv", file_path = "data/a.csv",
    data_type = "unknown", doc_role = "supplemental",
    file_location = f, repo_url = "https://osf.io/xyz"
  )
  out <- tdc$.tdc_attach_locations(files, dc_struct)
  expect_equal(out$location, f)
  expect_equal(out$data_type, "data")
  expect_true(is.na(out$doc_role))
})

test_that(".tdc_acquisition counts only code_check languages and surfaces aux failures", {
  m_file <- withr::local_tempfile(fileext = ".m")
  writeLines("% matlab", m_file)
  files <- tdc$.tdc_files(data.frame(
    file_name = c("run.m", "meta.xml", "CITATION.cff", "activate.R", "readme.txt"),
    file_path = c("code/run.m", "raw/meta.xml", "CITATION.cff", "renv/activate.R", "pkg.zip/readme.txt"),
    data_type = c("code", "code", "code", "code", "documentation"),
    doc_role = c(NA, NA, NA, NA, "readme"),
    file_size = c(10, 20, 30, 40, 50),
    file_location = c(m_file, NA, NA, NA, NA),
    repo_url = rep("https://zenodo.org/records/13136174", 5)
  ))
  attr(files, "aux_failed") <- "readme.txt"
  attr(files, "aux_oversize") <- "big.pdf"
  pkg <- list(remote = TRUE, url = "https://zenodo.org/records/13136174", zipped = FALSE, path = NULL)
  acq <- tdc$.tdc_acquisition(pkg, rc = list(), files = files, dc = NULL, cc = NULL)
  expect_equal(acq$n_code_listed, 1L)
  expect_equal(acq$n_code_downloaded, 1L)
  expect_equal(acq$n_code_missing, 0L)
  expect_true("readme.txt" %in% acq$failed)
  expect_true("big.pdf" %in% acq$oversize)
  note <- tdc$.tdc_package_note(pkg, acq)
  expect_match(note, "`readme\\.txt`")
  expect_match(note, "`big\\.pdf`")
})

test_that(".tdc_attach_locations never joins across distinct known repo_urls and matches archive_member", {
  f1 <- withr::local_tempfile(fileext = ".csv")
  writeLines("a\n1", f1)
  files <- tdc$.tdc_files(data.frame(
    file_name = c("results.csv", "results.csv"),
    file_path = c("data/results.csv", "data/results.csv"),
    data_type = c("data", "data"),
    doc_role = c(NA, NA),
    file_size = c(10, 10),
    file_location = c(NA, NA),
    repo_url = c("https://osf.io/aaa", "https://osf.io/bbb")
  ))
  tbl <- data.frame(file_name = "results.csv", file_path = "data/results.csv",
                    file_location = f1, repo_url = "https://osf.io/aaa")
  out <- tdc$.tdc_attach_locations(files, tbl)
  expect_equal(out$location[[1]], f1)
  expect_true(is.na(out$location[[2]]))
})

test_that("partial listings, unknown sizes, data_format(), and expanded opaque archives behave safely", {
  # data_format() alignment: .table/.fods included, .parquet excluded
  f_ext <- tdc$.tdc_files(data.frame(
    file_name = c("a.table", "b.fods", "c.parquet", "d.jl"),
    file_path = c("a.table", "b.fods", "c.parquet", "d.jl"),
    data_type = c("data", "data", "data", "code"),
    doc_role = rep(NA_character_, 4),
    file_size = c(10, 20, 30, 40),
    file_location = rep(NA_character_, 4),
    repo_url = rep("https://osf.io/xyz", 4)
  ))
  expect_equal(tdc$.tdc_is_tabular_data(f_ext), c(TRUE, TRUE, FALSE, FALSE))

  # Unknown size -> package_size is manual ("at least")
  f_unk <- f_ext
  f_unk$size[1] <- NA_real_
  sz <- tdc$.tdc_check_size(f_unk, rules)
  expect_equal(sz$status, "manual")
  expect_match(sz$found, "at least")

  # Partial listing prevents false no-data fail and false missing-README warn
  rc_part <- list(partial_repos = data.frame(repo_url = "https://osf.io/xyz", reason = "limit"))
  pkg <- list(remote = TRUE, url = "https://osf.io/xyz?token=secret", zipped = FALSE, path = NULL)
  acq <- tdc$.tdc_acquisition(pkg, rc = rc_part, files = f_ext, dc = NULL, cc = NULL)
  expect_true(acq$listing_incomplete)
  expect_equal(acq$n_code_listed, 0L)  # .jl is not checked by code_check
  note <- tdc$.tdc_package_note(pkg, acq)
  expect_match(note, "Only part of the repository could be listed")
  expect_false(grepl("token=secret", note, fixed = TRUE))
  expect_equal(tdc$.tdc_check_readme_exists(NULL, rules, listing_incomplete = TRUE)$status, "manual")

  # Expanded opaque archive from dc$structure is integrated without double-counting size
  f_op <- tdc$.tdc_files(data.frame(
    file_name = "bundle.zip", file_path = "bundle.zip", data_type = "unknown",
    doc_role = NA_character_, file_size = 500, file_location = NA_character_,
    repo_url = "https://osf.io/xyz", file_url = "https://osf.io/xyz/bundle.zip"
  ))
  dc_exp <- data.frame(
    file_name = c("README.md", "a.csv"),
    file_path = c("bundle.zip/README.md", "bundle.zip/a.csv"),
    data_type = c("documentation", "data"),
    doc_role = c("readme", NA_character_),
    file_size = c(1000, 2000),
    file_location = c("/tmp/r", "/tmp/a"),
    repo_url = rep("https://osf.io/xyz", 2)
  )
  merged <- tdc$.tdc_merge_expanded_archives(f_op, dc_exp)
  expect_equal(nrow(merged), 2L)
  expect_equal(tdc$.tdc_total_bytes(merged), 500)

  # 0-row data.frames for dc$memory_stopped / dc$previews_partial (as real data_check returns)
  # must NOT be counted as missing data!
  dc_empty <- list(
    memory_stopped = data.frame(paper_id = character(0), source_file = character(0), reason = character(0)),
    previews_partial = data.frame(paper_id = character(0), source_file = character(0), n_rows = integer(0))
  )
  acq_clean <- tdc$.tdc_acquisition(list(remote = FALSE, zipped = FALSE, path = "/tmp"),
                                    rc = list(), files = f_ext, dc = dc_empty, cc = NULL)
  expect_equal(acq_clean$n_data_missing, 0L)
  expect_length(acq_clean$memory_stopped, 0L)
  expect_length(acq_clean$previews_partial, 0L)

  # Non-empty data.frames ARE counted
  dc_nonempty <- list(
    memory_stopped = data.frame(paper_id = "p1", source_file = "huge.csv", reason = "memory"),
    previews_partial = data.frame(paper_id = "p1", source_file = "big.csv", n_rows = 100000L)
  )
  acq_mem <- tdc$.tdc_acquisition(list(remote = FALSE, zipped = FALSE, path = "/tmp"),
                                  rc = list(), files = f_ext, dc = dc_nonempty, cc = NULL)
  expect_equal(acq_mem$n_data_missing, 1L)
  expect_equal(acq_mem$memory_stopped, "huge.csv")
  expect_equal(acq_mem$previews_partial, "big.csv")
})

test_that(".tdc_match_file_rows enforces archive identity in both directions (no collision leak)", {
  f_v1 <- withr::local_tempfile(fileext = ".csv")
  writeLines("a\n1", f_v1)
  files <- tdc$.tdc_files(data.frame(
    file_name = c("results.csv", "results.csv"),
    file_path = c("data.zip/results.csv", "data.zip/results.csv"),
    data_type = c("data", "data"),
    file_size = c(10, 20),
    file_location = c(NA_character_, NA_character_),
    repo_url = c("https://example.org/repo", "https://example.org/repo"),
    archive_url = c("https://example.org/v1/data.zip", "https://example.org/v2/data.zip"),
    archive_member = c("results.csv", "results.csv")
  ))
  # Only v1 downloaded: v2 MUST stay NA (never fall through to (repo_url, path))
  dc_struct <- data.frame(
    file_name = "results.csv",
    file_path = "data.zip/results.csv",
    file_location = f_v1,
    repo_url = "https://example.org/repo",
    archive_url = "https://example.org/v1/data.zip",
    archive_member = "results.csv"
  )
  attached <- tdc$.tdc_attach_locations(files, dc_struct)
  expect_equal(attached$location[[1]], f_v1)
  expect_true(is.na(attached$location[[2]]))

  # Single row with conflicting known archive_url MUST NOT join either
  only_v2 <- files[2, , drop = FALSE]
  expect_true(is.na(tdc$.tdc_attach_locations(only_v2, dc_struct)$location[[1]]))

  # Reverse propagation into dc$structure also preserves archive identity
  dc_both <- data.frame(
    file_name = c("results.csv", "results.csv"),
    file_path = c("data.zip/results.csv", "data.zip/results.csv"),
    file_location = c(NA_character_, NA_character_),
    repo_url = c("https://example.org/repo", "https://example.org/repo"),
    archive_url = c("https://example.org/v1/data.zip", "https://example.org/v2/data.zip"),
    archive_member = c("results.csv", "results.csv")
  )
  aux_v1 <- attached[1, , drop = FALSE]
  h <- tdc$.tdc_match_file_rows(dc_both, aux_v1)
  expect_equal(h, c(1L, NA_integer_))
})

test_that("nested archive paths preserve container path and unknown archive_size never inflates stored bytes", {
  files <- tdc$.tdc_files(data.frame(
    file_name = c("results.csv", "huge.csv"),
    file_path = c("data/bundle.zip/sub/results.csv", "data/big.zip/huge.csv"),
    data_type = c("data", "data"),
    file_size = c(100, 3e12),
    repo_url = rep("https://example.org/repo", 2),
    archive_url = c("https://example.org/bundle.zip", "https://example.org/big.zip"),
    archive_member = c("sub/results.csv", "huge.csv"),
    archive_size = c(500, NA_real_),
    archive_format = c("zip", "zip")
  ))
  # Container path preserves "data/bundle.zip" (not "data")
  arch_tbl <- tdc$.tdc_remote_archive_table(files)
  expect_equal(arch_tbl$name, c("data/bundle.zip", "data/big.zip"))
  sf <- tdc$.tdc_structure_files(files)
  expect_setequal(sf$path, c("data/bundle.zip", "data/big.zip"))

  # Unknown archive_size must NOT add 3 TB uncompressed member size into stored lower bound
  sz_info <- tdc$.tdc_size_info(files)
  expect_equal(sz_info$bytes, 500)
  expect_true(sz_info$unknown)
  expect_equal(sz_info$unpacked_unknown_bytes, 3e12)
  sz_chk <- tdc$.tdc_check_size(files, rules)
  expect_equal(sz_chk$status, "manual")
  expect_match(sz_chk$found, "at least 500 B")
  expect_match(sz_chk$found, "Unpacked members")
})

test_that("local zips are not stripped by .tdc_merge_expanded_archives so PDFs stay visible to format checks", {
  src <- make_package(list("results.csv" = "a\n1", "notes.pdf" = "%PDF-1.4\nplain pdf\n"))
  d <- withr::local_tempdir()
  zp <- file.path(d, "bundle.zip")
  withr::with_dir(src, utils::zip(zp, c("results.csv", "notes.pdf"), flags = "-q"))
  local_files <- tdc$.tdc_files(data.frame(
    file_name = "bundle.zip", file_path = "bundle.zip", data_type = "unknown",
    file_size = file.size(zp), file_location = zp
  ))
  dc_filtered <- data.frame(
    file_name = "results.csv", file_path = "bundle.zip/results.csv",
    data_type = "data", file_size = 4, file_location = file.path(src, "results.csv")
  )
  # remote = FALSE preserves the local zip container so .tdc_zip_members sees notes.pdf
  kept <- tdc$.tdc_merge_expanded_archives(local_files, dc_filtered, remote = FALSE)
  expect_equal(kept$path, "bundle.zip")
  m <- tdc$.tdc_zip_members(kept)
  expect_true("bundle.zip/notes.pdf" %in% m$path)
  fmt <- tdc$.tdc_check_formats(kept, m, rules)
  expect_true("bundle.zip/notes.pdf" %in% fmt$findings$path)
  expect_equal(fmt$findings$status[fmt$findings$path == "bundle.zip/notes.pdf"], "warn")
})

test_that("unreadable data, failed data_check, missing README, and partial listings prevent false passes", {
  # Corrupt local spreadsheet -> unreadable in acquisition -> personal_data/codebook/missing_values are manual
  bad_csv <- withr::local_tempfile(fileext = ".csv")
  writeLines("not valid", bad_csv)
  f_bad <- tdc$.tdc_files(data.frame(
    file_name = "broken.csv", file_path = "data/broken.csv", data_type = "data",
    file_size = 9, file_location = bad_csv
  ))
  dc_zero <- list(previews = list(), table = data.frame(), structure = data.frame(
    file_name = "broken.csv", file_path = "data/broken.csv", source_file = "broken.csv",
    data_type = "data", tabular_usable = TRUE, file_location = bad_csv
  ))
  acq_unr <- tdc$.tdc_acquisition(list(remote = FALSE, zipped = FALSE, path = tempdir()),
                                  rc = list(), files = f_bad, dc = dc_zero, cc = NULL,
                                  unreadable = "broken.csv: bad format")
  expect_equal(acq_unr$n_data_unreadable, 1L)
  expect_equal(acq_unr$n_data_missing, 1L)
  empty_pd <- data.frame(path = character(0), column = character(0), kind = character(0), status = character(0))
  expect_equal(tdc$.tdc_check_personal_data(empty_pd, 0L, acq = acq_unr)$item$status, "manual")
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_unr)$item$status, "manual")
  expect_equal(tdc$.tdc_check_missing_units(dc_zero, f_bad, "", rules, acq = acq_unr)$item$status, "manual")

  # Failed data_check (dc_error) -> manual across personal_data, codebook_columns, missing_values
  acq_err <- tdc$.tdc_acquisition(list(remote = FALSE, zipped = FALSE, path = tempdir()),
                                  rc = list(), files = f_bad, dc = NULL, cc = NULL,
                                  dc_error = simpleError("boom"))
  expect_true(acq_err$dc_failed)
  expect_equal(tdc$.tdc_check_personal_data(empty_pd, 0L, acq = acq_err)$item$status, "manual")
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_err)$item$status, "manual")
  expect_equal(tdc$.tdc_check_missing_units(NULL, f_bad, "", rules, acq = acq_err)$item$status, "manual")

  # Missing remote README prevents codebook_columns "No codebook was found" na
  f_rd <- tdc$.tdc_files(data.frame(
    file_name = c("README.md", "a.csv"), file_path = c("README.md", "a.csv"),
    data_type = c("documentation", "data"), doc_role = c("readme", NA_character_),
    file_size = c(100, 100), file_location = c(NA_character_, bad_csv)
  ))
  acq_rd <- tdc$.tdc_acquisition(list(remote = TRUE, url = "https://osf.io/xyz", zipped = FALSE, path = NULL),
                                 rc = list(), files = f_rd, dc = NULL, cc = NULL)
  expect_equal(acq_rd$n_readme_missing, 1L)
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_rd)$item$status, "manual")
})

test_that("local zip containing an oversized CSV counts in components and gates privacy/readability", {
  skip_if_not(nzchar(Sys.which("zip")) || nzchar(Sys.getenv("R_ZIPCMD")), "zip unavailable")
  no_llm()

  pkg_dir <- withr::local_tempdir()
  writeLines("# Study\nContains archived raw data.", file.path(pkg_dir, "README.md"))
  inner_dir <- withr::local_tempdir()
  big_rows <- paste(sprintf("id_%04d,user_%04d@example.org,%d", 1:200, 1:200, 1:200), collapse = "\n")
  writeLines(c("id,email,score", big_rows), file.path(inner_dir, "raw.csv"))
  zpath <- file.path(pkg_dir, "bundle.zip")
  withr::with_dir(inner_dir, utils::zip(zpath, "raw.csv", flags = "-q"))

  orig_expand <- get(".expand_zip", envir = asNamespace("metacheck"))
  local_mocked_bindings(
    .expand_zip = function(zip_path, zip_row, skip_types = "materials", max_bytes = Inf, max_total = Inf) {
      orig_expand(zip_path, zip_row, skip_types = skip_types, max_bytes = 1000, max_total = max_total)
    },
    .package = "metacheck"
  )

  res <- metacheck::module_run(metacheck::test_paper(text = "local archived data test"),
                               mod_file, local_path = pkg_dir,
                               human_participants = FALSE,
                               readme_revised_dir = withr::local_tempdir())
  st <- stats::setNames(res$table$status, res$table$item)
  expect_equal(res$acquisition$n_data_listed, 1L)
  expect_gte(res$acquisition$n_data_missing, 1L)
  expect_false(res$components$status[res$components$component == "raw_data"] == "fail")
  expect_equal(st[["personal_data"]], "manual")
  expect_equal(st[["data_readable"]], "manual")
  expect_equal(st[["missing_values"]], "manual")
})

test_that("opaque archives and partial listings gate absence-dependent checks cleanly", {

  # 1. Partial listing marks missing recommended components and nested README manual
  f_part <- tdc$.tdc_files(data.frame(
    file_path = c("docs/README.md", "data/raw.csv"),
    file_name = c("README.md", "raw.csv"),
    data_type = c("documentation", "data"),
    doc_role = c("readme", NA_character_),
    file_size = c(100, 200),
    file_location = NA_character_,
    repo_url = "https://osf.io/abcde/"
  ))
  comp_p <- tdc$.tdc_check_components(f_part, character(0), rules, listing_incomplete = TRUE)
  expect_equal(comp_p$table$status[comp_p$table$component == "methodology"], "manual")
  expect_equal(comp_p$table$status[comp_p$table$component == "codebook"], "manual")

  rd_nested <- tdc$.tdc_find_readme(f_part)
  rd_item <- tdc$.tdc_check_readme_exists(rd_nested, rules, listing_incomplete = TRUE)
  expect_equal(rd_item$status, "manual")
  expect_false(grepl("The only README", rd_item$found, fixed = TRUE))

  # 2. Partially documented columns are manual (not definitive warn) when README is missing
  cb_part <- list(
    summary_table = data.frame(codebook_var_n = 1L),
    table = data.frame(
      source_file = c("raw.csv", "raw.csv"),
      column_name = c("id", "extra_col"),
      label_status = c("labelled", "unlabelled"),
      label_source = c("codebook.csv", NA_character_)
    )
  )
  acq_rd_miss <- list(dc_failed = FALSE, n_data_missing = 0L, n_data_listed = 1L,
                      n_codebook_missing = 0L, n_readme_missing = 1L,
                      listing_incomplete = FALSE, opaque_archives = character(0))
  cb_res <- tdc$.tdc_check_codebook_columns(cb_part, rules, acq = acq_rd_miss)
  expect_equal(cb_res$item$status, "manual")

  # 3. Opaque archive prevents no-data fail and gates personal_data/data_readable/codebook/missing/code
  f_op <- tdc$.tdc_files(data.frame(
    file_path = "archive.tar.gz", file_name = "archive.tar.gz",
    data_type = "unknown", doc_role = NA_character_, file_size = 500,
    file_location = NA_character_, repo_url = "https://example.org/r"
  ))
  comp_op <- tdc$.tdc_check_components(f_op, character(0), rules, opaque_archives = "archive.tar.gz")
  expect_equal(comp_op$table$status[comp_op$table$component == "raw_data"], "manual")
  acq_op <- list(dc_failed = FALSE, n_data_missing = 0L, n_data_not_acquired = 0L,
                 n_data_listed = 0L, n_code_missing = 0L, n_code_listed = 0L,
                 n_codebook_missing = 0L, n_readme_missing = 0L,
                 previews_partial = character(0), listing_incomplete = FALSE,
                 opaque_archives = "archive.tar.gz")
  expect_equal(tdc$.tdc_check_personal_data(data.frame(path = character(0), column = character(0),
                                                       kind = character(0), status = character(0)),
                                            0L, acq = acq_op)$item$status, "manual")
  expect_equal(tdc$.tdc_check_data_readable(character(0), NULL, rules, f_op, acq = acq_op)$item$status, "manual")
  expect_equal(tdc$.tdc_check_codebook_columns(NULL, rules, acq = acq_op)$item$status, "manual")
  expect_equal(tdc$.tdc_check_missing_units(list(previews = list()), f_op, "", rules, acq = acq_op)$item$status, "manual")
  expect_equal(tdc$.tdc_check_code(NULL, rules, acq = acq_op)$item$status, "manual")
  expect_equal(tdc$.tdc_check_code_runs(NULL, TRUE, rules, acq = acq_op)$item$status, "manual")
})

test_that("archive_file_path, nested archive identity matching, source_file CSV reread, and report escaping work", {

  # 1. archive_file_path preserves parent directory even when file_path drops it
  f_afp <- tdc$.tdc_files(data.frame(
    file_path = "bundle.zip/raw.csv",
    file_name = "raw.csv",
    data_type = "data",
    doc_role = NA_character_,
    file_size = 100,
    file_location = NA_character_,
    repo_url = "https://github.com/org/repo",
    archive_url = "https://github.com/org/repo/raw/main/data/bundle.zip",
    archive_member = "raw.csv",
    archive_size = 500,
    archive_format = "zip",
    archive_file_path = "data/bundle.zip"
  ))
  expect_equal(tdc$.tdc_remote_archive_table(f_afp)$name, "data/bundle.zip")
  expect_equal(tdc$.tdc_structure_files(f_afp)$path, "data/bundle.zip")

  # 2. Tier 1a requires uniqueness so nested children inheriting outer archive identity disambiguate via path
  dst <- data.frame(
    path = c("outer.zip/inner.zip/a.csv", "outer.zip/inner.zip/b.csv"),
    name = c("a.csv", "b.csv"),
    repo_url = c("https://r", "https://r"),
    archive_url = c("https://r/outer.zip", "https://r/outer.zip"),
    archive_member = c("inner.zip", "inner.zip")
  )
  src <- data.frame(
    file_path = c("outer.zip/inner.zip/b.csv", "outer.zip/inner.zip/a.csv"),
    file_name = c("b.csv", "a.csv"),
    repo_url = c("https://r", "https://r"),
    archive_url = c("https://r/outer.zip", "https://r/outer.zip"),
    archive_member = c("inner.zip", "inner.zip")
  )
  expect_equal(tdc$.tdc_match_file_rows(dst, src), c(2L, 1L))

  # 3. Missing-value CSV reread uses dc$structure$source_file, not first basename match
  d1 <- withr::local_tempdir()
  p1 <- file.path(d1, "a_clean.csv")
  p2 <- file.path(d1, "b_mixed.csv")
  writeLines(c("x,y", "1,NA", "2,3"), p1)
  writeLines(c("x,y", "1,NA", "2,"), p2)
  f_dup <- tdc$.tdc_files(data.frame(
    file_path = c("exp1/data.csv", "exp2/data.csv"),
    file_name = c("data.csv", "data.csv"),
    data_type = c("data", "data"),
    doc_role = NA_character_,
    file_size = c(20, 20),
    file_location = c(p1, p2),
    repo_url = "local"
  ))
  dc_dup <- list(
    structure = data.frame(
      file_path = c("exp1/data.csv", "exp2/data.csv"),
      file_name = c("data.csv", "data.csv"),
      source_file = c("exp1/data.csv", "exp2/data.csv"),
      file_location = c(p1, p2),
      repo_url = "local"
    ),
    previews = list(
      "exp1/data.csv" = data.frame(x = c(1, 2), y = c(NA, 3)),
      "exp2/data.csv" = data.frame(x = c(1, 2), y = c(NA, NA))
    )
  )
  mv <- tdc$.tdc_check_missing_units(dc_dup, f_dup, "", rules)
  expect_equal(mv$findings$path, "exp2/data.csv")

  # 4. Report literal escaping protects wrong_format, unknown extensions, people evidence, and both report formats
  evil <- "doc_`bad`_[x](y)<img src=x>.docx"
  f_evil <- tdc$.tdc_files(data.frame(
    file_path = c(paste0("ethics/", evil), "weird.foo"),
    file_name = c(evil, "weird.foo"),
    data_type = c("documentation", "unknown"),
    doc_role = NA_character_,
    file_size = c(100, 100),
    file_location = NA_character_,
    repo_url = "local"
  ))
  f_evil$ext[[2]] <- "a[b](c)"
  comp_e <- tdc$.tdc_check_components(f_evil, character(0), rules)
  expect_true(grepl("``ethics/doc_`bad`_[x](y)<img src=x>.docx``", comp_e$item$todo, fixed = TRUE))
  cls_e <- tdc$.tdc_check_classification(f_evil, rules)
  expect_true(grepl("`.a[b](c)`", cls_e$found, fixed = TRUE))
  # People evidence containing backticks / HTML is wrapped in safe code spans / escaped in both report formats
  pers_e <- data.frame(path = "data/`evil`_<img src=x>.csv", column = "col_`x`", kind = "personal info")
  ppl_e <- tdc$.tdc_people(NA, metacheck::test_paper(text = ""), NULL, comp_e$paths, f_evil, pers_e, "", rules)
  expect_true(grepl("``data/`evil`_<img src=x>.csv``", ppl_e$item$found, fixed = TRUE))
  expect_true(grepl("`` col_`x` ``", ppl_e$item$found, fixed = TRUE))
  expect_false(grepl("<img", tdc$.tdc_people_result(ppl_e), fixed = TRUE))
  expect_true(grepl("&lt;img", tdc$.tdc_people_result(ppl_e), fixed = TRUE))
  items_e <- rbind(comp_e$item, cls_e, ppl_e$item)
  rep_std <- paste(tdc$.tdc_report(items_e, comp_e$table, NULL, list(remote = FALSE, zipped = FALSE),
                                   list(sections = NULL, revised = NULL), ppl_e, list()), collapse = "\n")
  rep_chk <- tdc$.tdc_checks(items_e, comp_e$table, NULL, list(sections = NULL, revised = NULL), ppl_e, list())
  expect_true(grepl("&lt;img", rep_std, fixed = TRUE))
  expect_true(grepl("&lt;img", paste(rep_chk$found, collapse = "\n"), fixed = TRUE))
  expect_true(grepl("``data/`evil`_<img src=x>.csv``", paste(rep_chk$found, collapse = "\n"), fixed = TRUE))

  # 5. .tdc_clean_url strips query containing slashes before basename derivation
  u_slash <- "https://osf.io/abcde/?view_only=tok/with/slash#files"
  expect_equal(basename(sub("/+$", "", tdc$.tdc_clean_url(u_slash))), "abcde")

  # 6. .tdc_llm sanitizes raw errors centrally
  local_mocked_bindings(
    llm_model = function(...) "ollama/test",
    llm_use = function(...) FALSE,
    llm = function(...) stop("SECRET_INTERNAL_TRACEBACK_http://127.0.0.1:11434"),
    .package = "metacheck"
  )
  ans <- tdc$.tdc_llm("hello", "prompt")
  expect_false(grepl("SECRET_INTERNAL_TRACEBACK", attr(ans, "why") %||% "", fixed = TRUE))
  expect_equal(attr(ans, "why"), "the local AI model did not return an answer")
})

test_that("file names of a zip that are not UTF-8 are read as the zip format's code page 437", {
  e_acute <- rawToChar(as.raw(0x82))   # "é" in code pages 437 and 850
  bad <- paste0("raw_data/donn", e_acute, "es.csv")
  expect_false(validUTF8(bad))
  out <- tdc$.tdc_zip_names_utf8(c("README.txt", bad, "../x"))
  expect_true(all(validUTF8(out)))
  expect_equal(out, c("README.txt", "raw_data/donn\u00e9es.csv", "../x"))
  # valid names, also with accented letters, are left as they are
  expect_equal(tdc$.tdc_zip_names_utf8("donn\u00e9es.csv"), "donn\u00e9es.csv")

  # unpacked byte for byte on Linux and macOS, such files get the read names
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  folder <- file.path(dir, paste0("d", e_acute, "t"))
  dir.create(folder)
  skip_if_not(file.create(file.path(folder, paste0("a", e_acute, ".csv"))), "the file system refuses such names")
  file.create(file.path(dir, "plain.txt"))
  tdc$.tdc_rename_to_utf8(dir)
  expect_setequal(list.files(dir, recursive = TRUE), c("d\u00e9t/a\u00e9.csv", "plain.txt"))
  # a name that is already taken is refused
  dir2 <- withr::local_tempdir()
  file.create(file.path(dir2, paste0("a", e_acute)), file.path(dir2, "a\u00e9"))
  expect_error(tdc$.tdc_rename_to_utf8(dir2), "could not be read")
})
