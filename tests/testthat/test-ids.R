test_that("canonical IDs follow the provider_type_native rule", {
  expect_equal(
    mp_make_id("fhs_diva", "429481", provider_id_type = "diva2"),
    "mil_fhs_diva_diva2_429481"
  )
})

test_that("canonical IDs assign AUL MMS and file identities", {
  expect_equal(
    mp_make_id("aul_primo", "995990484406836", provider_id_type = "alma_mms_id"),
    "mil_aul_primo_alma_mms_id_995990484406836"
  )
  expect_equal(
    mp_make_id(
      "aul_primo", "995990484406836:13115376200006836",
      provider_id_type = "alma_file"
    ),
    "mil_aul_primo_alma_file_995990484406836_13115376200006836"
  )
})

test_that("mp_add_ids prepends the shared identity contract", {
  data <- data.frame(native_id = "995990484406836", title = "Example", stringsAsFactors = FALSE)
  out <- mp_add_ids(
    data, provider_id = "aul_primo", provider_record_id_col = "native_id",
    title_col = "title", provider_id_type = "alma_mms_id"
  )
  expect_equal(
    names(out)[1:4],
    c("military_id", "provider_id", "provider_record_id", "provider_id_type")
  )
  expect_equal(out$military_id, "mil_aul_primo_alma_mms_id_995990484406836")
})
