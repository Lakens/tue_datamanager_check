# Section 1.3: human participants, the ERB letter and the consent forms.
# No test reads a scientific document, so GROBID and the SURF API are never
# called; the LLM is set to a model the module refuses.

personal_none <- data.frame(path = character(0), column = character(0), kind = character(0))
files0 <- data.frame(path = "README.md", name = "README.md", ext = "md", data_type = "documentation",
                     doc_role = "readme", size = 1, location = NA_character_, repo_url = NA_character_)

people <- function(...) {
  args <- list(human_participants = NA, paper = metacheck::test_paper(),
               readme_text = NULL, component_paths = list(), files = files0,
               personal = personal_none, pkg_info = "", rules = rules)
  given <- list(...)
  args[names(given)] <- given
  do.call(tdc$.tdc_people, args)
}

test_that(".tdc_people: the data steward's answer, and personal data over a no", {
  no_llm()
  expect_equal(people(human_participants = TRUE)$answer, "yes")
  expect_equal(people(human_participants = FALSE)$answer, "no")
  pd <- data.frame(path = "raw.csv", column = "email", kind = "personal information")
  out <- people(human_participants = FALSE, personal = pd)
  expect_equal(out$answer, "yes")
  expect_match(out$item$detail, "overrules")
  expect_equal(out$item$status, "pass")
})

test_that(".tdc_people: data collection described in the README", {
  no_llm()
  out <- people(readme_text = "In this study, 40 students completed an online questionnaire. Participants were recruited via the participant pool and gave informed consent.")
  expect_equal(out$answer, "yes")
  expect_equal(out$source, "the README")
  expect_match(out$quote, "Participants were recruited")
})

test_that(".tdc_ethics_statements: ethics_check's statements, in its newer and older output", {
  p <- metacheck::test_paper(text = c("In this study, 40 students completed an online questionnaire.",
                                      "Participants were recruited via the participant pool and gave informed consent."))
  expect_match(tdc$.tdc_ethics_statements(p)$live, "Participants were recruited")
  # metacheck before 0.4.4.37: the statements in the summary table
  testthat::local_mocked_bindings(
    module_run = function(paper, module, ...) {
      list(summary_table = data.frame(paper_id = "x", live_data_statements = I(list("We recruited 20 people.")),
                                      ethics_statements = I(list(NA_character_))))
    },
    .package = "metacheck")
  out <- tdc$.tdc_ethics_statements(p)
  expect_equal(out$live, "We recruited 20 people.")
  expect_equal(out$ethics, character(0))
})

test_that(".tdc_people: without a local model and without evidence, unclear", {
  no_llm()
  out <- people(readme_text = "The data of the measurements.")
  expect_equal(out$answer, "unclear")
  expect_equal(out$item$status, "manual")
  expect_match(out$item$detail, "not a local Ollama model")
})

test_that(".tdc_people_ai drops a quote that is not in the texts", {
  no_llm()
  expect_length(tdc$.tdc_people_ai(list("the README" = "x")), 0)   # refused: not a local model
})

test_that(".tdc_short_quote and the summary line without a quote", {
  expect_equal(tdc$.tdc_short_quote(NA_character_), "")
  expect_equal(tdc$.tdc_short_quote("a  b"), "a b")
  # the model's "unclear" without a quote (NA) stopped the report
  expect_equal(tdc$.tdc_people_result(list(answer = "unclear", source = NA_character_, quote = "")),
               "unclear, decide by hand")
})

test_that(".tdc_science_docs: order, exclusions", {
  f <- data.frame(path = c("manuscript_v2.pdf", "1 Scientific documents/Smith_2024.pdf",
                           "1 Scientific documents/Protocols & methodologies.txt", "poster.pdf",
                           "2 Administrative documents/ERB approval letter.pdf", "data/values.csv"),
                  data_type = c("documentation", "documentation", "documentation", "documentation",
                                "documentation", "data"),
                  doc_role = NA_character_, size = c(10, 50, 1, 30, 5, 1), location = NA_character_,
                  ext = c("pdf", "pdf", "txt", "pdf", "pdf", "csv"))
  f$name <- basename(f$path)
  paths <- list(manuscript = "manuscript_v2.pdf",
                methodology = "1 Scientific documents/Protocols & methodologies.txt",
                ethics = "2 Administrative documents/ERB approval letter.pdf")
  docs <- tdc$.tdc_science_docs(paths, f)
  expect_equal(docs$path, c("manuscript_v2.pdf", "1 Scientific documents/Smith_2024.pdf",
                            "1 Scientific documents/Protocols & methodologies.txt", "poster.pdf"))
})

test_that(".tdc_check_ethics_docs", {
  f <- data.frame(path = c("admin/ERB letter.pdf", "admin/consent_form_template.pdf", "admin/consent.docx"),
                  ext = c("pdf", "pdf", "docx"))
  st <- function(answer, paths, statements = list()) {
    out <- tdc$.tdc_check_ethics_docs(answer, paths, f, statements, rules)
    stats::setNames(out$status, out$item)
  }
  none <- list(ethics = character(0), consent = character(0))
  expect_equal(st("yes", none), c(ethics = "fail", consent = "fail"))
  expect_equal(st("no", none), c(ethics = "na", consent = "na"))
  expect_equal(st("unclear", none), c(ethics = "manual", consent = "manual"))
  found <- list(ethics = "admin/ERB letter.pdf", consent = "admin/consent.docx")
  expect_equal(st("yes", found), c(ethics = "pass", consent = "warn"))   # consent not PDF
  blank <- list(ethics = "admin/ERB letter.pdf", consent = "admin/consent_form_template.pdf")
  expect_equal(st("yes", blank)[["consent"]], "manual")                   # a blank form
  expect_equal(st("no", blank)[["consent"]], "pass")
  # an approval only mentioned in a text is no letter
  out <- tdc$.tdc_check_ethics_docs("yes", none, f, list("the README" = "Approved by the ERB (ERB2024.1)."), rules)
  expect_equal(out$status[out$item == "ethics"], "fail")
  expect_match(out$detail[out$item == "ethics"], "An approval is mentioned")
})

test_that("materials consent PDF (OSF sx86c pattern) is matched as manual, and Materials/approval or InformedChoice are not misclassified", {
  f <- data.frame(
    path = c("Materials/Qualtrics_Informationletter_Consentform_Baseline.pdf",
             "Materials/approval_ratings.pdf",
             "Materials/consent_logo.png",
             "Materials/InformedChoice.pdf",
             "admin/BlankConsentForm.pdf",
             "admin/signed_consent.pdf",
             "data/raw.csv"),
    name = c("Qualtrics_Informationletter_Consentform_Baseline.pdf",
             "approval_ratings.pdf",
             "consent_logo.png",
             "InformedChoice.pdf",
             "BlankConsentForm.pdf",
             "signed_consent.pdf",
             "raw.csv"),
    ext = c("pdf", "pdf", "png", "pdf", "pdf", "pdf", "csv"),
    data_type = c("materials", "materials", "materials", "materials", "documentation", "documentation", "data"),
    doc_role = rep(NA_character_, 7),
    size = rep(100, 7),
    location = rep(NA_character_, 7),
    repo_url = rep(NA_character_, 7)
  )
  # Only the materials files (no signed_consent.pdf yet)
  f_mat <- f[c(1, 2, 3, 4, 7), , drop = FALSE]
  comp <- tdc$.tdc_check_components(f_mat, readme_sections = character(0), rules = rules)
  expect_equal(comp$paths$consent, "Materials/Qualtrics_Informationletter_Consentform_Baseline.pdf")
  expect_length(comp$paths$ethics, 0)  # Materials/approval_ratings.pdf must NOT match ethics
  expect_false("Materials/consent_logo.png" %in% comp$paths$consent)
  expect_false("Materials/InformedChoice.pdf" %in% comp$paths$consent)

  # In section 1.3, a materials consent PDF is NEVER a false pass when answer != "no"
  res_yes <- tdc$.tdc_check_ethics_docs("yes", comp$paths, f_mat, list(), rules)
  expect_equal(res_yes$status[res_yes$item == "consent"], "manual")
  expect_match(res_yes$found[res_yes$item == "consent"], "study materials")
  expect_match(res_yes$todo[res_yes$item == "consent"], "recorded digitally")
  res_unc <- tdc$.tdc_check_ethics_docs("unclear", comp$paths, f_mat, list(), rules)
  expect_equal(res_unc$status[res_unc$item == "consent"], "manual")

  # Materials consent + CamelCase BlankConsentForm.pdf must STILL be manual (not pass!)
  f_blank <- f[c(1, 5, 7), , drop = FALSE]
  comp_blank <- tdc$.tdc_check_components(f_blank, readme_sections = character(0), rules = rules)
  res_blank <- tdc$.tdc_check_ethics_docs("yes", comp_blank$paths, f_blank, list(), rules)
  expect_equal(res_blank$status[res_blank$item == "consent"], "manual")

  # When a documentation signed consent form is ALSO present (without blank), consent passes
  f_signed <- f[c(1, 6, 7), , drop = FALSE]
  comp_both <- tdc$.tdc_check_components(f_signed, readme_sections = character(0), rules = rules)
  res_both <- tdc$.tdc_check_ethics_docs("yes", comp_both$paths, f_signed, list(), rules)
  expect_equal(res_both$status[res_both$item == "consent"], "pass")

  # Weak, negated, withdrawal, informational, or unverified secondary docs must
  # NEVER clear manual review alongside materials consent (for both yes & unclear)
  for (weak_path in c("admin/UnsignedConsentForm.pdf",
                      "admin/NotSignedConsentForm.pdf",
                      "admin/ConsentWithdrawal.pdf",
                      "admin/ConsentInformationSheet.pdf",
                      "admin/NoConsent.pdf",
                      "admin/ConsentForm.pdf",
                      "admin/templates/ConsentForm.pdf",
                      "admin/InformedChoice.pdf",
                      "admin/InformationLetter_Consent.pdf")) {
    f_weak <- rbind(
      f[c(1, 7), , drop = FALSE],
      data.frame(path = weak_path, name = basename(weak_path), ext = "pdf",
                 data_type = "documentation", doc_role = NA_character_,
                 size = 100, location = NA_character_, repo_url = NA_character_)
    )
    comp_w <- tdc$.tdc_check_components(f_weak, readme_sections = character(0), rules = rules)
    for (ans in c("yes", "unclear")) {
      res_w <- tdc$.tdc_check_ethics_docs(ans, comp_w$paths, f_weak, list(), rules)
      expect_equal(res_w$status[res_w$item == "consent"], "manual", info = paste(ans, weak_path))
    }
  }
  # Negative/withdrawal/informational consent docs alone (without materials) also stay manual
  for (solo_path in c("admin/NotSignedConsentForm.pdf",
                      "admin/ConsentWithdrawal.pdf",
                      "admin/ConsentInformationSheet.pdf",
                      "admin/NoConsent.pdf")) {
    f_solo <- rbind(
      f[7, , drop = FALSE],
      data.frame(path = solo_path, name = basename(solo_path), ext = "pdf",
                 data_type = "documentation", doc_role = NA_character_,
                 size = 100, location = NA_character_, repo_url = NA_character_)
    )
    comp_s <- tdc$.tdc_check_components(f_solo, readme_sections = character(0), rules = rules)
    res_s <- tdc$.tdc_check_ethics_docs("yes", comp_s$paths, f_solo, list(), rules)
    expect_equal(res_s$status[res_s$item == "consent"], "manual", info = solo_path)
  }
})

test_that(".tdc_read_doc: tdc.bibr_fallback = FALSE never sends a PDF to bibr", {
  # GROBID fails; bibr must not be called with the option off, and is called
  # (as before) with it on. Both are replaced, so nothing goes online.
  pdf <- withr::local_tempfile(fileext = ".pdf")
  writeLines("%PDF-1.4", pdf)
  doc <- data.frame(path = "paper.pdf", location = pdf, ext = "pdf")
  out <- withr::local_tempfile(fileext = ".json")
  bibr_called <- FALSE
  testthat::local_mocked_bindings(
    convert = function(...) stop("GROBID is down"),
    convert_bibr = function(...) { bibr_called <<- TRUE; stop("bibr is down too") },
    .package = "metacheck")

  withr::with_options(list(tdc.bibr_fallback = FALSE), {
    rd <- tdc$.tdc_read_doc(doc, out)
  })
  expect_null(rd$paper)
  expect_match(rd$why, "GROBID server could not convert it (GROBID is down)", fixed = TRUE)
  expect_false(bibr_called)

  rd2 <- tdc$.tdc_read_doc(doc, out)   # default: the fallback is tried
  expect_true(bibr_called)
  expect_null(rd2$paper)
  expect_match(rd2$why, "neither TU/e's GROBID server")
})
