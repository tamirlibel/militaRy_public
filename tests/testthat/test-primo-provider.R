test_that("Primo provider registry exposes AUL and USMCU configurations", {
  registry <- mp_get_primo_provider_registry()

  expect_equal(registry$provider_id, c("aul_primo", "usmcu_primo"))
  expect_equal(mp_available_primo_providers(), c("aul_primo", "usmcu_primo"))
  expect_equal(
    registry$base_url[registry$provider_id == "aul_primo"],
    "https://aul.primo.exlibrisgroup.com"
  )
  expect_equal(
    registry$base_url[registry$provider_id == "usmcu_primo"],
    "https://usmc.primo.exlibrisgroup.com"
  )
  expect_equal(
    registry$inst[registry$provider_id == "usmcu_primo"],
    "01USMCU_INST"
  )
  expect_equal(
    registry$vid[registry$provider_id == "usmcu_primo"],
    "01USMCU_INST:USMC"
  )
  expect_equal(
    registry$root_collection_id[registry$provider_id == "usmcu_primo"],
    "8146690000005241"
  )
})

test_that("single Primo provider configs can be read as data frames or lists", {
  aul <- mp_get_primo_provider_config("aul_primo")
  usmcu <- mp_get_primo_provider_config("usmcu_primo", as_list = TRUE)

  expect_s3_class(aul, "data.frame")
  expect_equal(nrow(aul), 1L)
  expect_equal(aul$native_id_type, "alma_mms_id")
  expect_type(usmcu, "list")
  expect_equal(usmcu$provider_id, "usmcu_primo")
  expect_equal(usmcu$file_id_type, "alma_file")
})

test_that("Primo provider config overrides are explicit and validated", {
  config <- mp_get_primo_provider_config(
    "usmcu_primo",
    overrides = list(lang = "fr", default_tab = "mcustp")
  )

  expect_equal(config$lang, "fr")
  expect_equal(config$default_tab, "mcustp")
  expect_error(
    mp_get_primo_provider_config("usmcu_primo", overrides = list(nope = "x")),
    "Unknown Primo provider config override"
  )
  expect_error(
    mp_get_primo_provider_config("missing"),
    "provider must be one of"
  )
})
