test_that("every provider has an adapter with the four steps", {
  for (id in .mp_adapter_ids()) {
    a <- .mp_adapter(id)
    expect_s3_class(a, "mp_adapter")
    expect_equal(a$id, id)
    for (step in c("harvest", "normalise", "files", "resolve")) {
      expect_true(is.function(a[[step]]), info = paste(id, step))
    }
  }
})

test_that("unknown providers are rejected with the available list", {
  expect_error(.mp_adapter("not_a_provider"), "Unknown provider: not_a_provider")
  expect_error(.mp_adapter(c("fhs_diva", "fndu_doria")), "Unknown provider")
})

test_that("every adapter provider has readable provider info", {
  info <- .mp_provider_info()
  expect_setequal(info$provider, .mp_adapter_ids())
  expect_false(anyNA(info$organisation))
  expect_false(anyNA(info$country))
})

test_that("direct file step keeps only records with a file URL", {
  x <- data.frame(military_id = c("a", "b", "c"), url_fulltext = c("https://x/1.pdf", NA, ""),
                  stringsAsFactors = FALSE)
  expect_equal(.mp_files_direct(x)$military_id, "a")
  expect_equal(nrow(.mp_files_direct(x[, "military_id", drop = FALSE])), 0L)
})

test_that("the engine requires a directory", {
  expect_error(.mp_download_documents(data.frame(), "fhs_diva"), "dir must be")
  expect_error(.mp_download_documents(data.frame(), "fhs_diva", dir = NA_character_), "dir must be")
})

test_that("the engine downloads through the adapter into dir/provider", {
  dir <- withr::local_tempdir()
  recs <- data.frame(
    military_id = c("mil_fhs_diva_diva2_1", "mil_fhs_diva_diva2_2"),
    provider_id = "fhs_diva",
    provider_record_id = c("1", "2"),
    native_id = c("1", "2"),
    url_fulltext = c("https://fhs.diva-portal.org/smash/get/1.pdf", NA),
    stringsAsFactors = FALSE
  )
  seen <- character()
  local_mocked_bindings(.mp_download_file = function(url, dest, timeout = 120, accept = NULL, validate_pdf = TRUE) {
    seen <<- c(seen, url)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw("%PDF-1.4 test"), dest)
    list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
  })
  res <- .mp_download_documents(recs, "fhs_diva", dir = dir, sleep = 0, verbose = FALSE)
  expect_equal(seen, "https://fhs.diva-portal.org/smash/get/1.pdf")
  expect_equal(res$results$result_status, "available_live")
  expect_true(all(startsWith(normalizePath(res$results$target_file, winslash = "/"),
                             normalizePath(file.path(dir, "fhs_diva"), winslash = "/"))))
  expect_false(res$use_wayback)
})

test_that("a dry run selects files without downloading", {
  dir <- withr::local_tempdir()
  recs <- data.frame(
    military_id = "mil_fhs_diva_diva2_1", provider_id = "fhs_diva", provider_record_id = "1",
    native_id = "1", url_fulltext = "https://fhs.diva-portal.org/smash/get/1.pdf",
    stringsAsFactors = FALSE
  )
  local_mocked_bindings(.mp_download_file = function(...) stop("should not download"))
  res <- .mp_download_documents(recs, "fhs_diva", dir = dir, dry_run = TRUE, verbose = FALSE)
  expect_true(res$dry_run)
  expect_equal(res$selected_rows, 1L)
})

test_that("Primo harvests are limited to the research subtree", {
  cols <- data.frame(
    collection_id = c("root", "a", "a1", "other", "other1"),
    parent_collection_id = c(NA, "root", "a", NA, "other"),
    stringsAsFactors = FALSE
  )
  expect_equal(.mp_primo_subtree(cols, "root")$collection_id, c("root", "a", "a1"))
  expect_error(.mp_primo_subtree(cols, "missing"), "not in the collection tree")
})

test_that("engine maps per-file rows back to their documents", {
  cand <- data.frame(
    military_id = c("mil_aul_primo_alma_file_1_9", "mil_fhs_diva_diva2_2"),
    parent_military_id = c("mil_aul_primo_alma_mms_id_1", NA),
    stringsAsFactors = FALSE
  )
  expect_equal(unname(.mp_file_document_map(cand)), c("mil_aul_primo_alma_mms_id_1", "mil_fhs_diva_diva2_2"))
})
