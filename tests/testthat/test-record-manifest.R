test_that("record manifest keeps metadata-only rows and links local PDFs", {
  records <- data.frame(
    military_id = c("mil_a", "mil_b"),
    provider_id = "usmcu_primo",
    provider_record_id = c("991", "992"),
    provider_id_type = "alma_mms_id",
    title = c("With PDF", "No service"),
    has_digital_claim = TRUE,
    delivery_candidate_url = c("https://example.test/delivery/991", ""),
    stringsAsFactors = FALSE
  )
  files <- data.frame(
    repository = "USMCU",
    record_military_id = "mil_a",
    file_military_id = "mil_file_a",
    provider_file_id = "file-a",
    local_path = "D:/x/a.pdf",
    stringsAsFactors = FALSE
  )
  status <- data.frame(
    military_id = "mil_b",
    final_gap_class = "no_digital_service",
    resolver_status = "no_digital_service",
    stringsAsFactors = FALSE
  )

  out <- mp_build_record_manifest(
    records, files,
    repository = "USMCU",
    collection_label = "Test",
    collection_id = "test",
    metadata_scope = "test_scope",
    status_overrides = status
  )

  expect_equal(nrow(out), 2L)
  expect_true(out$has_local_pdf[out$record_military_id == "mil_a"])
  expect_true(out$has_local_file[out$record_military_id == "mil_a"])
  expect_equal(out$local_file_count[out$record_military_id == "mil_a"], 1L)
  expect_equal(out$pdf_status[out$record_military_id == "mil_a"], "verified_local_pdf")
  expect_equal(out$file_status[out$record_military_id == "mil_a"], "verified_local_pdf")
  expect_equal(out$file_extensions[out$record_military_id == "mil_a"], "pdf")
  expect_false(out$has_local_pdf[out$record_military_id == "mil_b"])
  expect_false(out$has_local_file[out$record_military_id == "mil_b"])
  expect_equal(out$pdf_status[out$record_military_id == "mil_b"], "no_digital_service")
})

test_that("record manifest labels non-PDF local attachments as files", {
  records <- data.frame(
    military_id = "mil_fak_esploro_mms_991",
    provider_id = "fak_esploro",
    provider_record_id = "991",
    provider_id_type = "mms",
    title = "With Word file",
    has_digital_claim = TRUE,
    url_fulltext = "https://example.test/file",
    stringsAsFactors = FALSE
  )
  files <- data.frame(
    repository = "FAK",
    record_military_id = "mil_fak_esploro_mms_991",
    file_military_id = "mil_fak_esploro_file_991_133",
    provider_file_id = "133",
    local_path = "F:/x/991_133.docx",
    file_extension = "docx",
    stringsAsFactors = FALSE
  )

  out <- mp_build_record_manifest(records, files, repository = "FAK")

  expect_true(out$has_local_file)
  expect_equal(out$file_status, "verified_local_file")
  expect_equal(out$pdf_status, "verified_local_file")
  expect_equal(out$file_reason, "local_file_manifested")
})

test_that("record manifest treats USMCU non-Primo inventory rows as metadata-only source records", {
  records <- data.frame(
    military_id = "mil_usmcu_non_primo_metadata_fingerprint_abc123",
    provider_id = "usmcu_non_primo",
    provider_record_id = "ews_abc123",
    provider_id_type = "metadata_fingerprint",
    title = "Inventory source paper",
    creation_year = 2020L,
    has_digital_claim = TRUE,
    delivery_access_status = "inventory_pdf_claim",
    source_system = "usmcu_libguides_inventory",
    stringsAsFactors = FALSE
  )

  out <- mp_build_record_manifest(
    records,
    repository = "USMCU",
    collection_label = "USMCU Broader Sources",
    collection_id = "usmcu_broader_sources",
    metadata_scope = "usmcu_broader_sources"
  )

  expect_equal(out$pdf_status, "metadata_only_pdf_claim_no_direct_url")
  expect_equal(out$pdf_reason, "inventory_claims_pdf_but_no_direct_pdf_url")
})
