# End-to-end adapter tests against recorded provider responses (no network).

expect_valid_documents <- function(docs, provider, n = 3L) {
  expect_identical(names(docs), .mp_document_columns)
  expect_equal(nrow(docs), n)
  expect_silent(.mp_validate_documents(docs))
  expect_true(all(docs$provider == provider))
  expect_false(anyNA(docs$title))
  expect_false(anyNA(docs$url_landing))
}

replay_harvest <- function(provider) {
  local_http_fixtures(provider, env = parent.frame())
  a <- .mp_adapter(provider)
  recs <- a$harvest(max_records = 3)
  list(adapter = a, records = recs, documents = a$normalise(recs))
}

replay_download <- function(provider, records, documents) {
  with_file <- records[documents$has_file %in% TRUE, , drop = FALSE]
  .mp_download_documents(with_file[1, , drop = FALSE], provider, dir = withr::local_tempdir(.local_envir = parent.frame()),
                         sleep = 0, verbose = FALSE)
}

test_that("FHS DiVA: OAI harvest, normalise and download replay", {
  local_http_fixtures("fhs_diva")
  r <- replay_harvest("fhs_diva")
  expect_valid_documents(r$documents, "fhs_diva")
  expect_true(all(r$documents$doc_type == "thesis"))
  expect_true(all(r$documents$has_file))
  expect_true(all(grepl("^mil_fhs_diva_diva2_", r$documents$doc_id)))
  res <- replay_download("fhs_diva", r$records, r$documents)
  expect_equal(res$results$result_status, "available_live")
})

test_that("FNDU Doria: OAI harvest over both collections and download replay", {
  local_http_fixtures("fndu_doria")
  r <- replay_harvest("fndu_doria")
  expect_valid_documents(r$documents, "fndu_doria")
  expect_true(all(r$documents$doc_type == "thesis"))
  expect_true(all(grepl("^mil_fndu_doria_handle_", r$documents$doc_id)))
  res <- replay_download("fndu_doria", r$records, r$documents)
  expect_equal(res$results$result_status, "available_live")
})

test_that("NDUC NVA: API harvest of theses and reports, signed-link download replay", {
  local_http_fixtures("nduc_nva")
  r <- replay_harvest("nduc_nva")
  expect_valid_documents(r$documents, "nduc_nva")
  expect_true(all(r$documents$doc_type %in% c("thesis", "report")))
  res <- replay_download("nduc_nva", r$records, r$documents)
  expect_equal(res$results$result_status, "available_live")
})

test_that("FAK Esploro: search and viewer harvest replay", {
  local_http_fixtures("fak_esploro")
  r <- replay_harvest("fak_esploro")
  expect_valid_documents(r$documents, "fak_esploro")
  expect_true(all(r$documents$doc_type %in% .mp_doc_types))
  expect_true(all(grepl("^mil_fak_esploro_mms_", r$documents$doc_id)))
})

test_that("AUL Primo: research-subtree harvest and delivery resolution replay", {
  local_http_fixtures("aul_primo")
  r <- replay_harvest("aul_primo")
  expect_valid_documents(r$documents, "aul_primo")
  expect_true(all(r$documents$doc_type %in% c("research_paper", "thesis", "report")))
  cand <- r$adapter$files(r$records[1, , drop = FALSE], dir = withr::local_tempdir(), timeout = 30, sleep = 0)
  # Signed file URLs expire, so only the resolution step is checked here.
  expect_s3_class(cand, "data.frame")
  expect_true("parent_military_id" %in% names(cand))
})

test_that("USMCU Primo: student-papers subtree harvest replay", {
  local_http_fixtures("usmcu_primo")
  r <- replay_harvest("usmcu_primo")
  expect_valid_documents(r$documents, "usmcu_primo")
  expect_true(all(r$documents$doc_type %in% c("research_paper", "thesis")))
})

test_that("every request made by a replayed harvest was recorded", {
  for (p in .mp_adapter_ids()) {
    expect_no_error(replay_harvest(p))
  }
})
