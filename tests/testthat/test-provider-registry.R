test_that("provider registry exposes the implemented generic providers", {
  providers <- mp_get_provider_registry()

  expect_true("aul_primo" %in% providers$provider_id)
  expect_true("usmcu_primo" %in% providers$provider_id)
  expect_true("usmcu_non_primo" %in% providers$provider_id)
  expect_true("nduc_nva" %in% providers$provider_id)
  expect_true("aul_primo" %in% mp_available_providers())
  expect_true("usmcu_primo" %in% mp_available_providers())
  expect_true("usmcu_non_primo" %in% mp_available_providers())
  expect_true("nduc_nva" %in% mp_available_providers())
  expect_true(providers$supports_metadata[providers$provider_id == "aul_primo"])
  expect_true(providers$supports_metadata[providers$provider_id == "usmcu_primo"])
  expect_true(providers$supports_metadata[providers$provider_id == "usmcu_non_primo"])
  expect_true(providers$supports_metadata[providers$provider_id == "nduc_nva"])
  expect_true(providers$supports_pdf[providers$provider_id == "aul_primo"])
  expect_true(providers$supports_pdf[providers$provider_id == "usmcu_primo"])
  expect_false(providers$supports_pdf[providers$provider_id == "usmcu_non_primo"])
  expect_true(providers$supports_pdf[providers$provider_id == "nduc_nva"])
  expect_equal(providers$native_id_type[providers$provider_id == "aul_primo"], "alma_mms_id")
  expect_equal(providers$native_id_type[providers$provider_id == "usmcu_primo"], "alma_mms_id")
  expect_equal(providers$native_id_type[providers$provider_id == "usmcu_non_primo"], "metadata_fingerprint")
  expect_equal(providers$native_id_type[providers$provider_id == "nduc_nva"], "publication")
})

test_that("generic collection reader supports AUL V1 artifacts", {
  export_dir <- file.path(tempdir(), "provider-aul-v1")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "aul_v1",
    record_id = "alma1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "aul_v1_latest.rds"))

  actual <- mp_read_collection("aul_v1", export_dir = export_dir)

  expect_equal(actual, expected)
})

test_that("generic collection reader supports broader AUL Primo artifacts", {
  export_dir <- file.path(tempdir(), "provider-aul-all-v1")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "aul_v1",
    dataset_id = "aul_primo_all_collections",
    record_id = "alma1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "aul_primo_all_v1_latest.rds"))

  actual <- mp_read_collection("aul_primo_all", export_dir = export_dir)

  expect_equal(actual, expected)
})

test_that("generic collection reader supports USMCU superset aliases", {
  export_dir <- file.path(tempdir(), "provider-usmcu-superset")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "usmcu_v1",
    provider_id = "usmcu_primo",
    record_id = "alma1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "usmcu_metadata_superset_v1_latest.rds"))

  actual <- mp_read_collection("usmcu_student_papers_superset", export_dir = export_dir)

  expect_equal(actual, expected)
})

test_that("generic collection reader supports USMCU four-school aliases", {
  export_dir <- file.path(tempdir(), "provider-usmcu-four-school")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "usmcu_v1",
    dataset_id = "usmcu_four_school_collections",
    provider_id = "usmcu_primo",
    record_id = "alma1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "usmcu_four_school_collections_v1_latest.rds"))

  actual <- mp_read_collection("usmcu_four_school_collections_v1", export_dir = export_dir)

  expect_equal(actual, expected)
})

test_that("unknown collections are rejected", {
  expect_error(mp_read_collection("not_a_collection"), "collection must be one of")
})
