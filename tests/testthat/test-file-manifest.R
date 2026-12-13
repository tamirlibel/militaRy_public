test_that("AUL file manifests link MMS records to canonical file IDs", {
  path <- tempfile(fileext = ".pdf")
  writeBin(charToRaw("%PDF-test"), path)
  renamed <- file.path(dirname(path), "991_456.pdf")
  file.rename(path, renamed)
  records <- data.frame(
    military_id = "mil_aul_primo_alma_mms_id_991", provider_id = "aul_primo",
    provider_record_id = "991", record_id = "alma991", title = "AUL paper",
    collection_titles = "ACSC Student Papers", stringsAsFactors = FALSE
  )

  out <- mp_build_file_manifest(records, renamed)

  expect_equal(out$repository, "AUL")
  expect_equal(out$record_military_id, "mil_aul_primo_alma_mms_id_991")
  expect_equal(out$file_military_id, "mil_aul_primo_alma_file_991_456")
  expect_equal(out$provider_file_id, "456")
})

test_that("FAK file manifests keep non-PDF file metadata", {
  path <- tempfile(fileext = ".docx")
  writeBin(charToRaw("word-ish"), path)
  renamed <- file.path(dirname(path), "991_133.docx")
  file.rename(path, renamed)
  records <- data.frame(
    military_id = "mil_fak_esploro_mms_991",
    provider_id = "fak_esploro",
    provider_record_id = "991",
    record_id = "mms:991",
    title = "FAK Word paper",
    stringsAsFactors = FALSE
  )

  out <- mp_build_file_manifest(records, renamed, repository = "FAK")

  expect_equal(out$record_military_id, "mil_fak_esploro_mms_991")
  expect_equal(out$provider_file_id, "133")
  expect_equal(out$file_extension, "docx")
  expect_equal(out$file_status, "available_local")
  expect_equal(out$pdf_status, "available_local_non_pdf")
})

test_that("USMCU file manifests link MMS records to canonical Alma file IDs", {
  path <- tempfile(fileext = ".pdf")
  writeBin(charToRaw("%PDF-test"), path)
  renamed <- file.path(dirname(path), "991003735899105241_usmcu-file-1.pdf")
  file.rename(path, renamed)
  records <- data.frame(
    military_id = "mil_usmcu_primo_alma_mms_id_991003735899105241",
    provider_id = "usmcu_primo",
    provider_record_id = "991003735899105241",
    record_id = "alma991003735899105241",
    title = "USMCU paper",
    collection_titles = "CSC Student Papers AY 2025",
    stringsAsFactors = FALSE
  )

  out <- mp_build_file_manifest(records, renamed, repository = "USMCU")

  expect_equal(out$repository, "USMCU")
  expect_equal(out$record_military_id, "mil_usmcu_primo_alma_mms_id_991003735899105241")
  expect_equal(
    out$file_military_id,
    "mil_usmcu_primo_alma_file_991003735899105241_usmcu_file_1"
  )
  expect_equal(out$provider_file_id, "usmcu-file-1")
})

test_that("file manifest updates replace matching IDs and preserve repositories", {
  path <- tempfile(fileext = ".csv")
  first <- .mp_empty_file_manifest()
  first[1L, ] <- NA
  first$file_military_id <- "one"
  first$repository <- "FHS"
  mp_update_file_manifest(first, path)
  second <- first
  second$repository <- "AUL"
  mp_update_file_manifest(second, path)

  out <- utils::read.csv(path, stringsAsFactors = FALSE)
  expect_equal(nrow(out), 1L)
  expect_equal(out$repository, "AUL")
})
