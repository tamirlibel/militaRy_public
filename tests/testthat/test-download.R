plant_download_catalogue <- function(n = 4, envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  withr::local_options(militaRy.catalogue_dir = dir, .local_envir = envir)
  recs <- data.frame(
    military_id = paste0("mil_fhs_diva_diva2_", seq_len(n)),
    provider_id = "fhs_diva",
    provider_record_id = as.character(seq_len(n)),
    native_id = as.character(seq_len(n)),
    title = paste("Thesis", seq_len(n)),
    creator = "Author, A",
    year = "2020",
    url_fulltext = c(paste0("https://fhs.diva-portal.org/smash/get/", seq_len(n - 1), ".pdf"), NA),
    stringsAsFactors = FALSE
  )
  .mp_write_catalogue_entry(
    list(documents = .mp_as_documents(recs), records = recs,
         meta = list(provider = "fhs_diva", fetched_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                     schema_version = .mp_schema_version, n_documents = n, complete = TRUE, mode = "full")),
    .mp_catalogue_path("fhs_diva", dir)
  )
  recs
}

# A fake downloader: "fails" any URL containing "/2.pdf", writes a PDF otherwise.
mock_file_download <- function(env = parent.frame()) {
  calls <- new.env()
  calls$urls <- character()
  local_mocked_bindings(
    .mp_download_file = function(url, dest, timeout = 120, accept = NULL, validate_pdf = TRUE) {
      calls$urls <- c(calls$urls, url)
      if (grepl("/2.pdf", url, fixed = TRUE)) {
        return(list(ok = FALSE, status = "failed_http_404", size = NA_real_, error = "HTTP 404"))
      }
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      writeBin(charToRaw("%PDF-1.4 test"), dest)
      list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
    },
    .env = env
  )
  calls
}

test_that("download_documents reports one row per document", {
  plant_download_catalogue()
  calls <- mock_file_download()
  out <- withr::local_tempdir()
  ids <- paste0("mil_fhs_diva_diva2_", 1:4)
  res <- download_documents(ids, dir = out, sleep = 0, verbose = FALSE)

  expect_identical(class(res), c("tbl_df", "tbl", "data.frame"))
  expect_equal(res$doc_id, ids)
  expect_equal(res$provider, rep("FHS", 4))
  expect_equal(res$status, c("downloaded", "failed", "downloaded", "no_file"))
  expect_match(res$error[2], "404")
  expect_true(all(file.exists(res$files[c(1, 3)])))
  expect_true(all(startsWith(normalizePath(res$files[c(1, 3)], winslash = "/"), normalizePath(file.path(out, "fhs_diva"), winslash = "/"))))
  expect_length(calls$urls, 3L)
})

test_that("download_documents accepts search results and skips files already there", {
  plant_download_catalogue()
  calls <- mock_file_download()
  out <- withr::local_tempdir()
  hits <- suppressMessages(search_documents(providers = "FHS", has_file = TRUE))
  first <- download_documents(hits[hits$doc_id == "mil_fhs_diva_diva2_1", ], dir = out, sleep = 0, verbose = FALSE)
  expect_equal(first$status, "downloaded")
  again <- download_documents("mil_fhs_diva_diva2_1", dir = out, sleep = 0, verbose = FALSE)
  expect_equal(again$status, "downloaded")
  expect_length(calls$urls, 1L)
})

test_that("download_documents needs a dir and known documents", {
  plant_download_catalogue()
  expect_error(download_documents("mil_fhs_diva_diva2_1"), "dir must be")
  out <- withr::local_tempdir()
  expect_error(download_documents("mil_nope_1", dir = out), "not in the local catalogue")
  expect_error(download_documents(data.frame(id = 1), dir = out), "doc_id column")
  expect_error(download_documents(character(), dir = out), "no document IDs")
})

test_that("bulk_download works through the targets in resumable batches", {
  plant_download_catalogue(n = 6)
  calls <- mock_file_download()
  out <- withr::local_tempdir()
  ids <- paste0("mil_fhs_diva_diva2_", c(1, 3, 4, 5))
  expect_message(st <- bulk_download(ids, dir = out, batch_size = 2, sleep = 0, verbose = FALSE),
                 "2 attempted.*2 of 4 documents downloaded; 2 still to do")
  expect_equal(st$downloaded, 2L)
  expect_equal(st$pending, 2L)

  # x = NULL continues the existing manifest rather than adding everything.
  st <- suppressMessages(bulk_download(dir = out, batch_size = 10, sleep = 0, verbose = FALSE))
  expect_equal(st$documents, 4L)
  expect_equal(st$downloaded, 4L)
  expect_equal(st$pending, 0L)
  expect_length(calls$urls, 4L)
})

test_that("failed documents are retried only when asked", {
  plant_download_catalogue()
  calls <- mock_file_download()
  out <- withr::local_tempdir()
  suppressMessages(bulk_download(c("mil_fhs_diva_diva2_1", "mil_fhs_diva_diva2_2"), dir = out, sleep = 0, verbose = FALSE))
  expect_equal(download_status(out, quiet = TRUE)$failed, 1L)
  suppressMessages(bulk_download(dir = out, sleep = 0, verbose = FALSE))
  expect_length(calls$urls, 2L)
  suppressMessages(bulk_download(dir = out, retry_failed = TRUE, sleep = 0, verbose = FALSE))
  expect_length(calls$urls, 3L)
  m <- .mp_read_manifest(out)
  expect_equal(m$attempts[m$doc_id == "mil_fhs_diva_diva2_2"], 2L)
})

test_that("bulk_download with no x and no manifest takes every document with a file", {
  plant_download_catalogue(n = 4)
  mock_file_download()
  out <- withr::local_tempdir()
  st <- suppressMessages(bulk_download(dir = out, providers = "FHS", batch_size = 1, sleep = 0, verbose = FALSE))
  expect_equal(st$documents, 3L)
  expect_equal(st$downloaded, 1L)
})

test_that("bulk_download validates batch_size", {
  plant_download_catalogue()
  out <- withr::local_tempdir()
  expect_error(bulk_download("mil_fhs_diva_diva2_1", dir = out, batch_size = 0), "batch_size")
})

test_that("download_status summarises the manifest by provider", {
  plant_download_catalogue()
  mock_file_download()
  out <- withr::local_tempdir()
  expect_error(download_status(out), "No download manifest")
  download_documents(paste0("mil_fhs_diva_diva2_", 1:4), dir = out, sleep = 0, verbose = FALSE)
  expect_message(st <- download_status(out), "2 of 4 documents downloaded .*1 failed, 0 pending, 1 without a public file")
  expect_s3_class(st, "tbl_df")
  expect_equal(st$provider, "FHS")
  expect_equal(c(st$downloaded, st$failed, st$no_file, st$pending), c(2L, 1L, 1L, 0L))
  expect_true(file.exists(file.path(out, "militaRy_manifest.csv")))
})

test_that("the manifest survives a round trip with its column types", {
  out <- withr::local_tempdir()
  m <- .mp_empty_manifest()
  m[1, ] <- list("id1", "FHS", "Täst, \"quoted\"", 2020L, "downloaded", "a.pdf", 12, 1L, "2026-11-15T10:00:00Z", NA)
  .mp_write_manifest(m, out)
  back <- .mp_read_manifest(out)
  expect_equal(back$title, m$title)
  expect_type(back$year, "integer")
  expect_type(back$bytes, "double")
  expect_type(back$attempts, "integer")
})
