test_that("Primo V1 audit summarizes stable metadata coverage", {
  records <- data.frame(
    military_id = c(
      "mil_usmcu_primo_alma_mms_id_1",
      "mil_usmcu_primo_alma_mms_id_2",
      "mil_usmcu_primo_alma_mms_id_2"
    ),
    provider_id = "usmcu_primo",
    provider_record_id = c("1", "2", "2"),
    record_id = c("alma1", "alma2", "alma2"),
    native_id = c("1", "2", "2"),
    title = c("First paper", "", "Duplicate second paper"),
    creator = c("Author, One", NA, "Author, Two"),
    creation_year = c(2024L, NA, 2025L),
    resource_type = "STUDENT_PAPER",
    collection_ids = c("csc", "saw", "saw"),
    collection_titles = c("CSC", "SAW", "SAW"),
    has_digital_claim = c(TRUE, FALSE, TRUE),
    delivery_access_status = c("open", "missing", "open"),
    delivery_candidate_url = c("https://example.test/1", "", "https://example.test/2"),
    full_record_url = c("https://example.test/r1", "https://example.test/r2", "https://example.test/r2"),
    stringsAsFactors = FALSE
  )

  audit <- mp_audit_primo_v1(records, sample_size = 2)

  expect_equal(audit$summary$value[audit$summary$metric == "records"], "3")
  expect_equal(audit$summary$value[audit$summary$metric == "unique_military_ids"], "2")
  expect_equal(audit$summary$value[audit$summary$metric == "duplicate_military_id_rows"], "1")
  expect_equal(audit$summary$value[audit$summary$metric == "digital_claims"], "2")
  expect_equal(nrow(audit$missing_required), 13L)
  expect_equal(audit$missing_required$missing_rows[audit$missing_required$field == "title"], 1L)
  expect_equal(nrow(audit$duplicates), 4L)
  expect_equal(audit$by_collection$records[audit$by_collection$collection_id == "saw"], 2L)
  expect_equal(nrow(audit$digital_candidates), 2L)
  expect_lte(nrow(audit$representative_sample), 2L)
})

test_that("Primo V1 audit writer creates latest local artifacts", {
  export_dir <- file.path(tempdir(), "primo-v1-audit")
  audit <- mp_audit_primo_v1(data.frame(
    military_id = "mil_usmcu_primo_alma_mms_id_1",
    provider_id = "usmcu_primo",
    provider_record_id = "1",
    record_id = "alma1",
    native_id = "1",
    title = "First paper",
    creator = "Author, One",
    creation_year = 2024L,
    resource_type = "STUDENT_PAPER",
    collection_ids = "csc",
    has_digital_claim = TRUE,
    delivery_candidate_url = "https://example.test/1",
    full_record_url = "https://example.test/r1",
    stringsAsFactors = FALSE
  ))

  result <- mp_write_primo_v1_audit(
    audit,
    export_dir = export_dir,
    stem = "test_primo_v1_audit",
    timestamp = "20260101_000000"
  )

  expect_true(file.exists(result$rds_path))
  expect_true(file.exists(result$latest_rds))
  expect_true(file.exists(result$csv_paths[["summary"]]))
  expect_true(file.exists(result$latest_csv_paths[["digital_candidates"]]))
})
