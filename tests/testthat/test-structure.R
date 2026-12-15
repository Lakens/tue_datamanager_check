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
