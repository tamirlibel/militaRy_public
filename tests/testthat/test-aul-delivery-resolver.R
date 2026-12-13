test_that("delivery response parser identifies PDFs and manifest candidates", {
  pdf <- mp_parse_aul_delivery_response(
    charToRaw("%PDF-1.7\n"), "application/octet-stream",
    "https://files.example/report", "alma991", 206L
  )
  manifest <- mp_parse_aul_delivery_response(
    '{"files":[{"url":"https://files.example/report.pdf"}]}',
    "application/json", "https://alma.example/viewer", "alma991", 200L
  )

  expect_true(pdf$verified_pdf)
  expect_equal(pdf$resolution_status, "resolved_pdf")
  expect_false(manifest$verified_pdf)
  expect_equal(manifest$resolution_status, "candidate_found")
  expect_equal(manifest$url_fulltext, "https://files.example/report.pdf")
})

test_that("delivery response parser resolves relative manifest URLs", {
  manifest <- mp_parse_aul_delivery_response(
    '{"url":"/digital/file/991.pdf"}', "application/json",
    "https://alma.example/view/delivery/991", "alma991", 200L
  )
  expect_equal(manifest$url_fulltext, "https://alma.example/digital/file/991.pdf")
})

test_that("delivery response parser classifies authentication and denials", {
  auth <- mp_parse_aul_delivery_response(
    "<html>Please sign in</html>", "text/html", "https://alma.example/viewer", "alma991", 200L
  )
  denied <- mp_parse_aul_delivery_response(
    "denied", "text/plain", "https://alma.example/viewer", "alma991", 403L
  )

  expect_equal(auth$resolution_status, "authentication_required")
  expect_equal(denied$resolution_status, "access_denied")
})

test_that("HAR parser extracts record-linked PDF responses", {
  har_path <- tempfile(fileext = ".har")
  har <- list(log = list(entries = list(list(
    request = list(
      url = "https://files.example/report.pdf?token=abc",
      headers = list(list(
        name = "Referer",
        value = "https://na91.alma.exlibrisgroup.com/view/delivery/01AUL_INST/991439853406836"
      ))
    ),
    response = list(status = 200L, content = list(mimeType = "application/pdf"))
  ))))
  jsonlite::write_json(har, har_path, auto_unbox = TRUE)

  links <- mp_extract_aul_har_links(har_path)
  expect_equal(nrow(links), 1L)
  expect_equal(links$record_id, "alma991439853406836")
  expect_true(links$verified_pdf)
})

test_that("delivery resolver uses Primo APIs, preserves files, and resumes locally", {
  records <- data.frame(
    record_id = "alma991439853406836",
    delivery_candidate_url = "https://alma.example/viewer/991439853406836",
    stringsAsFactors = FALSE
  )
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  fetcher <- function(url, timeout) {
    calls$n <- calls$n + 1L
    if (grepl("/edelivery/", url, fixed = TRUE)) {
      return(list(
        http_status = 200L, content_type = "application/json", final_url = url,
        body = charToRaw(paste0(
          '{"electronicServices":[{"serviceType":"DIGITAL",',
          '"ilsApiId":"12115376210006836",',
          '"serviceUrl":"/discovery/delivery/01AUL_INST:AUL/12115376210006836"}]}'
        ))
      ))
    }
    list(
      http_status = 200L, content_type = "application/json", final_url = url,
      body = charToRaw(paste0(
        '{"status":"ok","allowDownload":true,"restrictDigitalImageDownload":false,',
        '"data":{"files":[',
        '{"downloadUrl":"https://files.example/one.pdf?X-Amz-Date=20990101T000000Z&X-Amz-Expires=3600",',
        '"contentType":"application/pdf","pid":"file1","label":"Part 1",',
        '"fileSize":"100","isAccessRightsOk":true},',
        '{"downloadUrl":"https://files.example/two.pdf?X-Amz-Date=20990101T000000Z&X-Amz-Expires=3600",',
        '"contentType":"application/pdf","pid":"file2","label":"Part 2",',
        '"fileSize":"200","isAccessRightsOk":true}]}}'
      ))
    )
  }
  cache <- tempfile()
  first <- mp_resolve_aul_delivery(
    records, cache_dir = cache, batch_size = 1L, sleep = 0,
    dry_run = FALSE, verbose = FALSE, fetcher = fetcher
  )
  second <- mp_resolve_aul_delivery(
    records, cache_dir = cache, batch_size = 1L, sleep = 0,
    dry_run = FALSE, verbose = FALSE, fetcher = fetcher
  )

  expect_equal(calls$n, 2L)
  expect_equal(nrow(first$results), 2L)
  expect_true(all(first$results$verified_pdf))
  expect_equal(first$results$file_id, c("file1", "file2"))
  expect_equal(nrow(second$selected), 0L)
  expect_true(file.exists(first$checkpoint_path))
})

test_that("generic Primo delivery resolver uses provider-specific USMCU parameters", {
  records <- data.frame(
    record_id = "alma991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    stringsAsFactors = FALSE
  )
  seen_urls <- character()
  fetcher <- function(url, timeout) {
    seen_urls <<- c(seen_urls, url)
    if (grepl("/edelivery/", url, fixed = TRUE)) {
      return(list(
        http_status = 200L, content_type = "application/json", final_url = url,
        body = charToRaw(paste0(
          '{"electronicServices":[{"serviceType":"DIGITAL",',
          '"ilsApiId":"usmcu-rep-1",',
          '"serviceUrl":"/discovery/delivery/01USMCU_INST:USMC/usmcu-rep-1"}]}'
        ))
      ))
    }
    list(
      http_status = 200L, content_type = "application/json", final_url = url,
      body = charToRaw(paste0(
        '{"status":"ok","allowDownload":true,"restrictDigitalImageDownload":false,',
        '"data":{"files":[{"downloadUrl":"https://files.example/usmcu.pdf?',
        'X-Amz-Date=20990101T000000Z&X-Amz-Expires=3600",',
        '"contentType":"application/pdf","pid":"usmcu-file-1",',
        '"label":"PDF","fileSize":"100","isAccessRightsOk":true}]}}'
      ))
    )
  }

  result <- mp_resolve_primo_delivery(
    records,
    provider = "usmcu_primo",
    cache_dir = tempfile(),
    batch_size = 1L,
    sleep = 0,
    dry_run = FALSE,
    verbose = FALSE,
    fetcher = fetcher
  )

  expect_equal(result$provider_id, "usmcu_primo")
  expect_match(seen_urls[[1L]], "https://usmc.primo.exlibrisgroup.com/primaws/rest/pub/edelivery/alma991003735899105241", fixed = TRUE)
  expect_match(seen_urls[[1L]], "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
  expect_match(seen_urls[[2L]], "representationInfo?inst=01USMCU_INST", fixed = TRUE)
  expect_match(seen_urls[[2L]], "lang=en", fixed = TRUE)
  expect_equal(basename(result$checkpoint_path), "usmcu_primo_delivery_resolution_checkpoint.rds")
  expect_equal(result$results$provider_id, "usmcu_primo")
  expect_true(result$results$verified_pdf)
  expect_equal(result$results$file_id, "usmcu-file-1")
})

test_that("USMCU delivery resolver wrapper uses stable checkpoint naming", {
  records <- data.frame(
    record_id = "alma991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    stringsAsFactors = FALSE
  )

  result <- mp_resolve_usmcu_delivery(
    records,
    cache_dir = tempfile(),
    batch_size = 1L,
    dry_run = TRUE,
    verbose = FALSE
  )

  expect_true(result$dry_run)
  expect_equal(result$provider_id, "usmcu_primo")
  expect_equal(basename(result$checkpoint_path), "usmcu_delivery_resolution_checkpoint.rds")
  expect_match(result$selected$primo_base_url, "https://usmc.primo.exlibrisgroup.com", fixed = TRUE)
})

test_that("delivery resolver follows explicit attachment URLs but restricts viewer-only URLs", {
  records <- data.frame(record_id = "alma991", stringsAsFactors = FALSE)
  fetcher <- function(url, timeout) {
    body <- if (grepl("/edelivery/", url, fixed = TRUE)) {
      '{"electronicServices":[{"serviceType":"DIGITAL","ilsApiId":"rep1"}]}'
    } else {
      paste0(
        '{"status":"ok","allowDownload":false,"restrictDigitalImageDownload":true,',
        '"data":{"files":[',
        '{"downloadUrl":"https://files.example/manual-download.pdf",',
        '"contentType":"application/pdf","pid":"file1","isAccessRightsOk":true},',
        '{"url":"https://files.example/viewer-only.pdf",',
        '"contentType":"application/pdf","pid":"file2","isAccessRightsOk":true}]}}'
      )
    }
    list(http_status = 200L, content_type = "application/json", final_url = url, body = charToRaw(body))
  }
  result <- mp_resolve_aul_delivery(
    records, cache_dir = tempfile(), batch_size = 1L, sleep = 0,
    dry_run = FALSE, verbose = FALSE, fetcher = fetcher
  )

  expect_equal(result$results$resolution_status, c("resolved_pdf", "view_only_restricted"))
  expect_equal(result$results$verified_pdf, c(TRUE, FALSE))
  expect_equal(result$results$download_allowed, c(TRUE, FALSE))
  expect_equal(result$results$download_url_source, c("downloadUrl", "url"))
  expect_true(is.na(result$results$url_fulltext[[2L]]))
})

test_that("stratified sampler recognizes normalized AUL V1 columns", {
  records <- data.frame(
    record_id = c("alma1", "alma2"), native_id = c("1", "2"),
    collection_titles = c("Collection A", "Collection B"),
    creation_date = c("1985", "2005"), resource_type = c("text", "text"),
    has_digital_claim = TRUE, stringsAsFactors = FALSE
  )
  sample <- mp_stratify_aul_record_sample(records, max_records = 2L)
  expect_setequal(sample$sample_collection, c("Collection A", "Collection B"))
  expect_setequal(sample$sample_decade, c("1980s", "2000s"))
})
