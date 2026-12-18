# Section 1.1: package components, CamelCase / compound archive matching,
# and layout checks.

make_files_df <- function(paths, data_type = "data", doc_role = NA_character_,
                          size = 100) {
  n <- length(paths)
  data.frame(
    path = paths,
    name = basename(paths),
    ext = tolower(tools::file_ext(paths)),
    data_type = rep_len(data_type, n),
    doc_role = rep_len(doc_role, n),
    size = rep_len(size, n),
    location = rep(NA_character_, n),
    repo_url = rep(NA_character_, n),
    file_url = rep(NA_character_, n),
    archive_url = rep(NA_character_, n),
    archive_member = rep(NA_character_, n),
    archive_size = rep(NA_real_, n)
  )
}

test_that(".tdc_decamel splits CamelCase and acronym boundaries cleanly", {
  expect_equal(tdc$.tdc_decamel("ProcessedData.csv"), "processed data.csv")
  expect_equal(tdc$.tdc_decamel("rawData"), "raw data")
  expect_equal(tdc$.tdc_decamel("ERBApproval.pdf"), "erb approval.pdf")
  expect_equal(tdc$.tdc_decamel("UnProcessedData.csv"), "un processed data.csv")
  expect_equal(tdc$.tdc_decamel("UNProcessed.csv"), "un processed.csv")
  expect_equal(tdc$.tdc_decamel("SpecimIQ-1.0.0-rawData"), "specim iq-1.0.0-raw data")
})

test_that(".tdc_check_components matches CamelCase filenames and folders", {
  f <- make_files_df(
    c("README.md", "RawData.csv", "ProcessedData.csv", "AnalysedData.csv",
      "DataDictionary.pdf", "ERBApproval.pdf", "ConsentForm.pdf", "code/RunModel.R"),
    data_type = c("documentation", "data", "data", "data",
                  "documentation", "documentation", "documentation", "code"),
    doc_role = c("readme", NA, NA, NA, NA, NA, NA, NA)
  )
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_equal(comp$paths$raw_data, "RawData.csv")
  expect_equal(comp$paths$processed_data, "ProcessedData.csv")
  expect_equal(comp$paths$analysed_data, "AnalysedData.csv")
  expect_equal(comp$paths$codebook, "DataDictionary.pdf")
  expect_equal(comp$paths$ethics, "ERBApproval.pdf")
  expect_equal(comp$paths$consent, "ConsentForm.pdf")
  expect_equal(comp$paths$code, "code/RunModel.R")
})

test_that(".tdc_check_components maps un_processed/non-processed/UnProcessed/non_PreProcessed to raw_data, never processed_data", {
  f <- make_files_df(
    c("un_processed.csv", "non-processed.csv", "UnProcessedData.csv",
      "UNProcessed.csv", "non_PreProcessed.csv", "sample_non_PreProcessed.csv",
      "Non-Pre-Processed.zip/a.csv", "PreProcessedData.csv", "UnCleaned.csv",
      "sample_UnCleaned.csv", "sample_non_derived.csv", "non--cleaned.csv",
      "pkg-sample_non_derived.zip/a.csv", "strawberry.csv",
      "run_processed.csv", "runProcessed.csv", "run_derived.csv", "canon_processed.csv"),
    data_type = "data"
  )
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_setequal(comp$paths$raw_data,
                  c("un_processed.csv", "non-processed.csv", "UnProcessedData.csv",
                    "UNProcessed.csv", "non_PreProcessed.csv", "sample_non_PreProcessed.csv",
                    "Non-Pre-Processed.zip/a.csv"))
  expect_setequal(comp$paths$processed_data,
                  c("PreProcessedData.csv", "run_processed.csv", "runProcessed.csv",
                    "run_derived.csv", "canon_processed.csv"))
  expect_false(any(c("un_processed.csv", "non-processed.csv", "UnProcessedData.csv",
                     "UNProcessed.csv", "non_PreProcessed.csv", "sample_non_PreProcessed.csv",
                     "Non-Pre-Processed.zip/a.csv", "UnCleaned.csv", "sample_UnCleaned.csv",
                     "sample_non_derived.csv", "non--cleaned.csv",
                     "pkg-sample_non_derived.zip/a.csv", "strawberry.csv") %in% comp$paths$processed_data))
})

test_that("extension-sensitive component rules still match metadata.xml and metadata_form.json", {
  f <- make_files_df(
    c("metadata.xml", "metadata_form.json", "MetadataForm.json", "metadata_notes.txt"),
    data_type = c("documentation", "documentation", "documentation", "documentation")
  )
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_setequal(comp$paths$metadata_form,
                  c("metadata.xml", "metadata_form.json", "MetadataForm.json"))
  expect_false("metadata_notes.txt" %in% comp$paths$metadata_form)
})

test_that("documentation and administrative materials like RawDataDictionary.pdf or RawConsentForm.pdf never satisfy raw_data", {
  f <- make_files_df(c("README.md", "RawDataDictionary.pdf", "Materials/RawConsentForm.pdf", "raw_data/scan_01.tif"),
                     data_type = c("documentation", "documentation", "materials", "materials"),
                     doc_role = c("readme", NA_character_, NA_character_, NA_character_))
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_equal(comp$paths$codebook, "RawDataDictionary.pdf")
  expect_equal(comp$paths$raw_data, "raw_data/scan_01.tif")
  expect_false("Materials/RawConsentForm.pdf" %in% comp$paths$raw_data)
  expect_false("RawDataDictionary.pdf" %in% comp$paths$raw_data)
})

test_that("documents in a data folder are data (interview transcripts in raw_data/)", {
  f <- make_files_df(c("README.md", "raw_data/interview_01.docx", "raw_data/interview_02.pdf",
                       "processed_data/coded_interviews.pdf", "RawDataNotes.pdf"),
                     data_type = "documentation",
                     doc_role = c("readme", NA_character_, NA_character_, NA_character_, NA_character_))
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_setequal(comp$paths$raw_data, c("raw_data/interview_01.docx", "raw_data/interview_02.pdf"))
  expect_equal(comp$paths$processed_data, "processed_data/coded_interviews.pdf")
  # a document's own name does not make it data
  expect_false("RawDataNotes.pdf" %in% comp$paths$raw_data)
  tbl <- comp$table
  expect_equal(tbl$found[tbl$component == "raw_data"], "found")
  expect_false(any(grepl("holds no data at all", tbl$note)))
})

test_that(".tdc_check_components matches compound archive segments (Zenodo 13136174 pattern)", {
  f <- make_files_df(
    c("SpecimIQ-Absolute-Radiance-Calibration-1.0.0-rawData.zip/20230804/capture/a.raw",
      "SpecimIQ-Absolute-Radiance-Calibration-1.0.0-code.zip/SpecimIQ-Absolute-Radiance-Calibration-1.0.0/data/processedData/b.mat",
      "SpecimIQ-Absolute-Radiance-Calibration-1.0.0-code.zip/SpecimIQ-Absolute-Radiance-Calibration-1.0.0/src/calibrate.m"),
    data_type = c("unknown", "data", "code")
  )
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_equal(comp$paths$raw_data,
               "SpecimIQ-Absolute-Radiance-Calibration-1.0.0-rawData.zip/20230804/capture/a.raw")
  expect_equal(comp$paths$processed_data,
               "SpecimIQ-Absolute-Radiance-Calibration-1.0.0-code.zip/SpecimIQ-Absolute-Radiance-Calibration-1.0.0/data/processedData/b.mat")
  expect_equal(comp$paths$code,
               "SpecimIQ-Absolute-Radiance-Calibration-1.0.0-code.zip/SpecimIQ-Absolute-Radiance-Calibration-1.0.0/src/calibrate.m")
})

test_that(".tdc_check_layout recognises CamelCase component folders", {
  f <- make_files_df(c("rawData/a.csv", "processedData/b.csv", "UnProcessedData/c.csv", "code/run.R"),
                     data_type = c("data", "data", "data", "code"))
  out <- tdc$.tdc_check_layout(f, c("rawData", "processedData", "UnProcessedData", "code"), rules)
  expect_equal(out$status, "pass")
})

test_that(".tdc_check_layout takes non_PreProcessed for a component folder, as the components do", {
  f <- make_files_df(c("non_PreProcessed/a.csv", "processed_data/b.csv", "code/run.R"),
                     data_type = c("data", "data", "code"))
  out <- tdc$.tdc_check_layout(f, c("non_PreProcessed", "processed_data", "code"), rules)
  expect_equal(out$status, "pass")
  comp <- tdc$.tdc_check_components(f, readme_sections = character(0), rules = rules)
  expect_equal(comp$paths$raw_data, "non_PreProcessed/a.csv")
})

test_that("subfolder and nested-zip READMEs are found in components and checked in section 1.2", {
  # 1. Subfolder README
  f_sub <- make_files_df(c("docs/README.md", "raw_data/a.csv"),
                         data_type = c("documentation", "data"),
                         doc_role = c("readme", NA))
  comp_sub <- tdc$.tdc_check_components(f_sub, readme_sections = character(0), rules = rules)
  rd_row <- comp_sub$table[comp_sub$table$component == "readme", ]
  expect_equal(rd_row$found, "found")
  expect_equal(rd_row$files, "`docs/README.md`")
  expect_match(rd_row$note, "Not at the top")

  # 2. Nested-zip README in a local folder
  no_llm()
  src <- make_package(list("inner/README.md" = c("# Study", "", "Contacts: a@tue.nl, b@tue.nl")))
  outer <- withr::local_tempdir()
  zip_path <- file.path(outer, "bundle.zip")
  withr::with_dir(src, utils::zip(zip_path, "inner/README.md", flags = "-q"))
  writeLines("x\n1", file.path(outer, "raw_data.csv"))

  out <- metacheck::module_run(metacheck::test_paper(), mod_file, local_path = outer,
                               human_participants = FALSE, readme_revised_dir = withr::local_tempdir())
  rd_comp <- out$components[out$components$component == "readme", ]
  expect_equal(rd_comp$found, "found")
  expect_match(rd_comp$files, "bundle\\.zip/inner/README\\.md")
  expect_match(rd_comp$note, "Not at the top")
  rd_ex <- out$table[out$table$item == "readme_exists", ]
  expect_equal(rd_ex$status, "warn")
  expect_match(rd_ex$found, "bundle\\.zip/inner/README\\.md")
  expect_equal(out$table$status[out$table$item == "readme_contacts"], "pass")

  # 3. Binary ReadMe.pdf triggers manual readme_template without garbage parsing
  pdf_dir <- withr::local_tempdir()
  writeBin(charToRaw("%PDF-1.7\n%binary stream\n1 0 obj\n<< /Title (Study) >>\nendobj\n"),
           file.path(pdf_dir, "ReadMe.pdf"))
  writeLines("a\n1", file.path(pdf_dir, "raw_data.csv"))
  out_pdf <- metacheck::module_run(metacheck::test_paper(), mod_file, local_path = pdf_dir,
                                   human_participants = FALSE, readme_revised_dir = withr::local_tempdir())
  expect_equal(out_pdf$table$status[out_pdf$table$item == "readme_exists"], "warn")
  expect_equal(out_pdf$table$status[out_pdf$table$item == "readme_template"], "manual")
  expect_null(out_pdf$readme_revised)

  # 4. Top-level README.pdf + readable docs/README.md: warn on placement, still inspect docs/README.md
  mix_dir <- withr::local_tempdir()
  writeBin(charToRaw("%PDF-1.7\nbinary\n"), file.path(mix_dir, "README.pdf"))
  dir.create(file.path(mix_dir, "docs"))
  writeLines(c("# Mixed Study", "", "Contacts: a@tue.nl, b@tue.nl"), file.path(mix_dir, "docs", "README.md"))
  writeLines("a\n1", file.path(mix_dir, "raw_data.csv"))
  out_mix <- metacheck::module_run(metacheck::test_paper(), mod_file, local_path = mix_dir,
                                   human_participants = FALSE, readme_revised_dir = withr::local_tempdir())
  expect_equal(out_mix$table$status[out_mix$table$item == "readme_exists"], "warn")
  expect_false(grepl("The only README", out_mix$table$found[out_mix$table$item == "readme_exists"], fixed = TRUE))
  expect_equal(out_mix$table$status[out_mix$table$item == "readme_contacts"], "pass")

  # 5. Nested zip DataReadMe.txt recognised via metacheck's rule, and oversized/NA/over-budget members refused
  src2 <- make_package(list("DataReadMe.txt" = "# Nested data readme", "second.txt" = "0123456789abcdefghij"))
  z2 <- file.path(withr::local_tempdir(), "pkg.zip")
  withr::with_dir(src2, utils::zip(z2, c("DataReadMe.txt", "second.txt"), flags = "-q"))
  fz <- data.frame(path = "pkg.zip", name = "pkg.zip", ext = "zip",
                   data_type = "unknown", location = z2)
  mem <- tdc$.tdc_zip_members(fz)
  rd_m <- mem[mem$name == "DataReadMe.txt", , drop = FALSE]
  expect_equal(rd_m$doc_role, "readme")
  expect_gt(rd_m$size, 0)
  expect_null(tdc$.tdc_local_copy(rd_m, max_bytes = 5))

  # Cumulative extraction budget & cleanup: first succeeds, second exceeds remaining budget
  bud <- tdc$.tdc_extract_budget(max_bytes = rd_m$size + 5)
  p1 <- tdc$.tdc_local_copy(rd_m, budget = bud)
  expect_true(!is.null(p1) && file.exists(p1))
  expect_null(tdc$.tdc_local_copy(mem[mem$name == "second.txt", , drop = FALSE], budget = bud))
  tdc$.tdc_cleanup_budget(bud)
  expect_false(file.exists(p1))

  # Unresolved NA member size refused when zip listing lacks finite size
  na_row <- rd_m
  na_row$size <- NA_real_
  testthat::with_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (isTRUE(list)) data.frame(Name = "DataReadMe.txt", Length = NA_real_)
      else stop("should not extract")
    },
    .package = "utils",
    expect_null(tdc$.tdc_local_copy(na_row))
  )

  # Pre-flight local archive gating refuses over-budget zips, nested archive-in-archive, and non-zip archives
  expect_true(tdc$.tdc_local_archives_within_budget(fz, max_total_bytes = 1000))
  expect_false(tdc$.tdc_local_archives_within_budget(fz, max_total_bytes = 5))

  nested_dir <- withr::local_tempdir()
  writeLines("x,y\n1,2", file.path(nested_dir, "inner.csv"))
  inner_z <- file.path(nested_dir, "inner.zip")
  withr::with_dir(nested_dir, utils::zip(inner_z, "inner.csv", flags = "-q"))
  outer_z <- file.path(withr::local_tempdir(), "outer.zip")
  withr::with_dir(nested_dir, utils::zip(outer_z, "inner.zip", flags = "-q"))
  f_nest <- data.frame(path = "outer.zip", name = "outer.zip", ext = "zip",
                       data_type = "unknown", location = outer_z, repo_url = "local")
  rc_nest <- list(table = data.frame(file_path = "outer.zip", file_name = "outer.zip",
                                     file_location = outer_z, file_url = NA_character_, repo_url = "local"))
  expect_false(tdc$.tdc_local_archives_within_budget(f_nest))
  g_nest <- tdc$.tdc_gate_local_archives(rc_nest, f_nest)
  expect_equal(g_nest$gated, "outer.zip")
  expect_true(is.na(g_nest$rc$table$file_location[[1]]))

  tgz_path <- file.path(withr::local_tempdir(), "data.tar.gz")
  writeBin(as.raw(c(0x1f, 0x8b, 0x08, 0x00)), tgz_path)
  f_tgz <- data.frame(path = "data.tar.gz", name = "data.tar.gz", ext = "gz",
                      data_type = "unknown", location = tgz_path, repo_url = "local")
  rc_tgz <- list(table = data.frame(file_path = "data.tar.gz", file_name = "data.tar.gz",
                                    file_location = tgz_path, file_url = NA_character_, repo_url = "local"))
  expect_false(tdc$.tdc_local_archives_within_budget(f_tgz))
  g_tgz <- tdc$.tdc_gate_local_archives(rc_tgz, f_tgz)
  expect_equal(g_tgz$gated, "data.tar.gz")
  expect_true(is.na(g_tgz$rc$table$file_location[[1]]))

  # Module-level: nested zip-in-zip is gated before data_check and reflected in opaque_archives
  no_llm()
  mod_nest <- withr::local_tempdir()
  writeLines("# Study\nNested archive package.", file.path(mod_nest, "README.md"))
  file.copy(outer_z, file.path(mod_nest, "outer.zip"))
  res_nest <- metacheck::module_run(metacheck::test_paper(text = "nested zip test"),
                                    mod_file, local_path = mod_nest,
                                    human_participants = FALSE,
                                    readme_revised_dir = withr::local_tempdir())
  st_nest <- stats::setNames(res_nest$table$status, res_nest$table$item)
  expect_true("outer.zip" %in% res_nest$acquisition$opaque_archives)
  expect_equal(st_nest[["personal_data"]], "manual")
  expect_equal(st_nest[["data_readable"]], "manual")

  # 6. .tdc_find_readme skips empty/binary-disguised (PDF & GIF)/LFS/unfetched README.md to read docs/README.txt
  skip_dir <- withr::local_tempdir()
  dir.create(file.path(skip_dir, "docs"))
  writeLines(c("# Real Docs README", "", "Contacts: a@tue.nl, b@tue.nl"), file.path(skip_dir, "docs", "README.txt"))
  for (kind in c("empty", "binary", "gif", "lfs", "unfetched")) {
    top_loc <- if (kind == "unfetched") NA_character_ else file.path(skip_dir, paste0("README_", kind, ".md"))
    if (kind == "empty") writeLines("   ", top_loc)
    if (kind == "binary") writeBin(charToRaw("%PDF-1.7\nbinary\n"), top_loc)
    if (kind == "gif") writeBin(c(charToRaw("GIF89a"), as.raw(c(0x01, 0x00, 0x01, 0x00, 0x80, 0x00, 0x00, 0x3b))), top_loc)
    if (kind == "lfs") writeLines(c("version https://git-lfs.github.com/spec/v1",
                                    "oid sha256:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef",
                                    "size 12345"), top_loc)
    f_cand <- make_files_df(c("README.md", "docs/README.txt"),
                            data_type = c("documentation", "documentation"),
                            doc_role = c("readme", "readme"))
    f_cand$location <- c(top_loc, file.path(skip_dir, "docs", "README.txt"))
    rd_sel <- tdc$.tdc_find_readme(f_cand)
    expect_equal(rd_sel$path, "README.md", info = kind)
    expect_equal(rd_sel$content_path, "docs/README.txt", info = kind)
    expect_equal(rd_sel$location, file.path(skip_dir, "docs", "README.txt"), info = kind)
  }
})
