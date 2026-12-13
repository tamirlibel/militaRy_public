test_that("mp_filter_records filters generic provider data without hard-coding PME", {
  x <- data.frame(
    military_id = paste0("mil_fhs_diva_diva2_", 1:4),
    provider_id = c("fhs_diva", "fhs_diva", "fhs_diva", "other"),
    corporate_source_code = c("012200", "416090", "999999", "x"),
    pme_org_ids = c("us_af_afit", "us_army_cgsc; us_army_sams", "custom_org", "other_org"),
    pme_confidence_tier = c("tier_1_confirmed", "tier_3_org_plus_genre", "tier_5_candidate_descriptor", "tier_1_confirmed"),
    pme_core_v1 = c(1L, 1L, 0L, 1L),
    pdf_status_v1 = c("available_live", "failed_http_na", "not_attempted_metadata_only", "available_live"),
    pdf_coverage_group = c("available", "attempted_unavailable", "not_attempted", "available"),
    title = c("A", "B", "Cyber logistics", "D"),
    stringsAsFactors = FALSE
  )

  expect_equal(nrow(mp_filter_records(x, provider = "fhs_diva")), 3L)
  expect_equal(nrow(mp_filter_records(x, source_codes = "012200")), 1L)
  expect_equal(nrow(mp_filter_records(x, org_ids = "us_army_sams")), 1L)
  expect_equal(nrow(mp_filter_records(x, core_only = TRUE, provider = "fhs_diva")), 2L)
  expect_equal(nrow(mp_filter_records(x, custom_filter = function(d) grepl("Cyber", d$title))), 1L)
})

test_that("mp_summarize_collection reports stable core counts", {
  x <- data.frame(
    military_id = c("a", "b", "b"),
    provider_id = c("fhs_diva", "fhs_diva", "fhs_diva"),
    pme_confidence_tier = c("tier_1_confirmed", "tier_5_candidate_descriptor", "tier_5_candidate_descriptor"),
    pdf_status_v1 = c("available_live", "failed_http_na", "failed_http_na"),
    pdf_coverage_group = c("available", "attempted_unavailable", "attempted_unavailable"),
    stringsAsFactors = FALSE
  )

  summary <- mp_summarize_collection(x)

  expect_equal(summary$n[summary$section == "overview" & summary$value == "records"], 3L)
  expect_equal(summary$n[summary$section == "overview" & summary$value == "duplicate_military_id"], 1L)
})

test_that("generic filters expose AUL dimensions directly", {
  x <- data.frame(
    military_id = paste0("mil_aul_primo_alma_mms_id_", 1:3),
    provider_id = "aul_primo",
    creation_year = c(1950L, 2000L, 2000L),
    resource_type = c("book", "dissertation", "book"),
    collection_ids = c("root; awc", "root; afit", "root; awc"),
    delivery_access_status = c("resolved_pdf", "no_digital_service", "resolved_pdf"),
    has_digital_claim = c(TRUE, FALSE, TRUE),
    stringsAsFactors = FALSE
  )

  out <- mp_filter_records(
    x, provider = "aul_primo", years = 2000L,
    resource_types = "book", collection_ids = "awc",
    delivery_status = "resolved_pdf", digital_only = TRUE
  )
  expect_equal(nrow(out), 1L)
  expect_equal(out$military_id, "mil_aul_primo_alma_mms_id_3")
})

test_that("collection summary includes AUL year, type, collection, and delivery", {
  x <- data.frame(
    military_id = c("a", "b"), provider_id = "aul_primo",
    provider_id_type = "alma_mms_id", creation_year = c(1990L, 2000L),
    resource_type = c("book", "dissertation"),
    collection_ids = c("root; awc", "root; afit"),
    delivery_access_status = c("resolved_pdf", "no_digital_service"),
    stringsAsFactors = FALSE
  )
  summary <- mp_summarize_collection(x)

  expect_true(all(c("year", "resource_type", "collection_id", "delivery_access_status") %in% summary$section))
  expect_equal(summary$n[summary$section == "collection_id" & summary$value == "root"], 2L)
})
