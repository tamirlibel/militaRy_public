test_that("mp_prepare_public_metadata removes local path and error columns", {
  x <- data.frame(
    military_id = "mil_fhs_diva_diva2_1",
    provider_id = "fhs_diva",
    provider_record_id = "1",
    title = "A title",
    abstract = "An abstract",
    pdf_path = "C:/local/file.pdf",
    pdf_error = "local error",
    pdf_status_v1 = "available_live",
    stringsAsFactors = FALSE
  )

  public <- mp_prepare_public_metadata(x)

  expect_true("abstract" %in% names(public))
  expect_false("pdf_path" %in% names(public))
  expect_false("pdf_error" %in% names(public))
})

test_that("mp_prepare_public_metadata can omit abstracts", {
  x <- data.frame(
    military_id = "mil_fhs_diva_diva2_1",
    provider_id = "fhs_diva",
    provider_record_id = "1",
    abstract = "An abstract",
    stringsAsFactors = FALSE
  )

  public <- mp_prepare_public_metadata(x, include_abstract = FALSE)

  expect_false("abstract" %in% names(public))
})

test_that("public metadata preserves the AUL bibliographic contract", {
  x <- data.frame(
    schema_version = "aul_v1", dataset_id = "aul_air_university_research",
    military_id = "mil_aul_primo_alma_mms_id_991",
    provider_id = "aul_primo", provider_record_id = "991",
    provider_id_type = "alma_mms_id", record_id = "alma991", native_id = "991",
    title = "AUL paper", creator = "Author", creation_year = 2020L,
    resource_type = "dissertation", collection_ids = "root; awc",
    collection_titles = "Air University Research; AWC Student Papers",
    delivery_access_status = "resolved_pdf",
    full_record_url = "https://aul.example/record/991",
    delivery_candidate_url = "https://temporary.example/signed",
    stringsAsFactors = FALSE
  )
  public <- mp_prepare_public_metadata(x)

  expect_true(all(c(
    "schema_version", "dataset_id", "military_id", "native_id", "creator", "creation_year", "resource_type",
    "collection_ids", "delivery_access_status", "full_record_url"
  ) %in% names(public)))
  expect_false("delivery_candidate_url" %in% names(public))
})
