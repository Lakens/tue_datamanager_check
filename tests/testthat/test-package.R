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
  for (pair in list(c("ok/file.txt", "ok/./file.txt"), c("ok/Data.csv", "ok/data.csv"))) {
    testthat::with_mocked_bindings(
      unzip = function(zipfile, list = FALSE, ...) {
        if (isTRUE(list)) data.frame(Name = pair, Length = c(4, 4))
        else stop("should not extract")
      },
      .package = "utils",
      expect_error(tdc$.tdc_safe_unzip(bad_zip, withr::local_tempdir()), "duplicate member paths")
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

test_that(".tdc_fetch_repo passes check_ownership = FALSE and errors clearly on older metacheck", {
  seen_args <- NULL
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines("x\n1", f)
  testthat::with_mocked_bindings(
    module_info = function(module) list(arg_defaults = list(local_path = NULL, check_ownership = TRUE)),
    module_run = function(paper, module, ...) {
      seen_args <<- list(...)
      list(table = data.frame(file_name = "a.csv", file_path = "a.csv", file_url = "https://example.org/a.csv"),
           useless_files = NULL)
    },
    download_repo_files = function(files, ...) {
      files$file_location <- f
      files
    },
    .package = "metacheck",
    {
      out <- tdc$.tdc_fetch_repo("https://github.com/org/repo")
      expect_identical(seen_args$check_ownership, FALSE)
      expect_equal(out$n_files, 1L)
    }
  )

  # Older metacheck without check_ownership: refuse rather than merging table_not_checked
  testthat::with_mocked_bindings(
    module_info = function(module) list(arg_defaults = list(local_path = NULL)),
    module_run = function(paper, module, ...) {
      list(table = data.frame(), table_not_checked = data.frame(file_name = "a.csv"))
    },
    .package = "metacheck",
    expect_error(tdc$.tdc_fetch_repo("https://github.com/org/repo"), "metacheck >= 0.6.0.12")
  )
})
