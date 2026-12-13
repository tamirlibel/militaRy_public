test_that("mp_build_pdf_queue builds provider-specific target paths", {
  x <- data.frame(
    military_id = c("mil_fhs_diva_diva2_1", "mil_fhs_diva_diva2_2", "other"),
    provider_id = c("fhs_diva", "fhs_diva", "other"),
    provider_record_id = c("1", "2", "X1"),
    url_fulltext = c("https://example.org/a.pdf", "", "https://example.org/x.pdf"),
    pdf_status_v1 = c("not_attempted_metadata_only", "not_attempted_metadata_only", "available_live"),
    pdf_coverage_group = c("not_attempted", "no_fulltext_url", "available"),
    stringsAsFactors = FALSE
  )

  q <- mp_build_pdf_queue(x, provider = "fhs_diva", cache_dir = tempdir())

  expect_equal(nrow(q), 2L)
  expect_equal(q$queue_status, c("pending", "missing_url"))
  expect_true(all(grepl("fhs_diva", q$target_file, fixed = TRUE)))
})

test_that("mp_download_pdfs dry run returns queue summary and selected rows", {
  x <- data.frame(
    military_id = "mil_fhs_diva_diva2_1",
    provider_id = "fhs_diva",
    provider_record_id = "1",
    url_fulltext = "https://example.org/a.pdf",
    pdf_status_v1 = "not_attempted_metadata_only",
    pdf_coverage_group = "not_attempted",
    stringsAsFactors = FALSE
  )

  out <- mp_download_pdfs(x, provider = "fhs_diva", cache_dir = tempdir(), dry_run = TRUE)

  expect_true(out$dry_run)
  expect_equal(out$selected_rows, 1L)
  expect_true("queue_summary" %in% names(out))
})

test_that("mp_download_pdfs handles an empty live queue", {
  x <- data.frame(
    military_id = "mil_aul_primo_alma_mms_id_1",
    provider_id = "aul_primo", provider_record_id = "1",
    url_fulltext = NA_character_, pdf_coverage_group = "no_fulltext_url",
    stringsAsFactors = FALSE
  )
  out <- mp_download_pdfs(
    x, provider = "aul_primo", cache_dir = tempfile(),
    batch_size = 1L, dry_run = FALSE, use_wayback = FALSE, verbose = FALSE
  )
  expect_false(out$dry_run)
  expect_equal(nrow(out$results), 0L)
  expect_true(file.exists(out$checkpoint_path))
})

test_that("mp_summarize_pdf_queue handles a zero-row queue", {
  queue <- mp_build_pdf_queue(
    data.frame(
      military_id = character(),
      provider_id = character(),
      provider_record_id = character(),
      url_fulltext = character(),
      stringsAsFactors = FALSE
    ),
    provider = "nduc_nva",
    cache_dir = tempdir()
  )

  summary <- mp_summarize_pdf_queue(queue)

  expect_equal(nrow(summary), 1L)
  expect_equal(summary$section, "overview")
  expect_equal(summary$value, "queue_rows")
  expect_equal(summary$n, 0L)
})

test_that("mp_download_pdfs uses Wayback fallback after live failure", {
  x <- data.frame(
    military_id = "mil_fhs_diva_diva2_1",
    provider_id = "fhs_diva",
    provider_record_id = "1",
    url_fulltext = "https://example.org/a.pdf",
    pdf_status_v1 = "not_attempted_metadata_only",
    pdf_coverage_group = "not_attempted",
    stringsAsFactors = FALSE
  )

  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  downloader <- function(url, dest, timeout) {
    calls$n <- calls$n + 1L
    if (calls$n == 1L) {
      return(list(ok = FALSE, status = "failed_http_404", size = NA_real_, error = "404"))
    }
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw("PDF"), dest)
    list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
  }
  wayback <- function(url, timeout) {
    list(url = "https://web.archive.org/web/1id_/https://example.org/a.pdf", error = NA_character_)
  }

  out <- mp_download_pdfs(
    x,
    provider = "fhs_diva",
    cache_dir = tempfile(),
    batch_size = 1,
    sleep = 0,
    dry_run = FALSE,
    verbose = FALSE,
    downloader = downloader,
    wayback_lookup = wayback,
    use_wayback = TRUE
  )

  expect_false(out$dry_run)
  expect_equal(out$results$result_status, "available_wayback")
  expect_equal(calls$n, 2L)
})

test_that("mp_download_pdfs can run Wayback-only without retrying live URL", {
  x <- data.frame(
    military_id = "mil_fhs_diva_diva2_1",
    provider_id = "fhs_diva",
    provider_record_id = "1",
    url_fulltext = "https://example.org/a.pdf",
    pdf_status_v1 = "not_attempted_metadata_only",
    pdf_coverage_group = "not_attempted",
    stringsAsFactors = FALSE
  )

  seen <- character()
  downloader <- function(url, dest, timeout) {
    seen <<- c(seen, url)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw("%PDF-1.7\nbody"), dest)
    list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
  }
  wayback <- function(url, timeout) {
    list(url = "https://web.archive.org/web/1id_/https://example.org/a.pdf", error = NA_character_)
  }

  out <- mp_download_pdfs(
    x,
    provider = "fhs_diva",
    cache_dir = tempdir(),
    batch_size = 1,
    sleep = 0,
    dry_run = FALSE,
    verbose = FALSE,
    downloader = downloader,
    wayback_lookup = wayback,
    use_wayback = TRUE,
    try_live = FALSE
  )

  expect_equal(out$results$result_status, "available_wayback")
  expect_equal(seen, "https://web.archive.org/web/1id_/https://example.org/a.pdf")
})

test_that("curl process timeout errors are classified as timeouts", {
  expect_equal(
    .mp_download_error_status("curl process timed out after 90 seconds"),
    "failed_timeout"
  )
})

test_that("PDF validation rejects HTML and accepts a PDF signature", {
  html <- tempfile()
  pdf <- tempfile()
  writeBin(charToRaw("<html>viewer</html>"), html)
  writeBin(charToRaw("%PDF-1.7\nbody"), pdf)

  expect_equal(.mp_validate_pdf_file(html)$status, "failed_not_pdf")
  expect_true(.mp_validate_pdf_file(pdf)$ok)
})

test_that("FAK queues and downloads non-PDF attachments when allowed", {
  x <- data.frame(
    military_id = "mil_fak_esploro_mms_991",
    provider_id = "fak_esploro",
    provider_record_id = "991",
    url_fulltext = "https://example.org/file",
    pdf_file_pid = "133",
    pdf_content_type = "application/msword",
    stringsAsFactors = FALSE
  )

  q <- mp_build_pdf_queue(x, provider = "fak_esploro", cache_dir = tempdir())
  expect_true(endsWith(q$target_file, ".doc"))

  downloader <- function(url, dest, timeout) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(c(0xD0, 0xCF, 0x11, 0xE0)), dest)
    list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
  }
  out <- mp_download_pdfs(
    x,
    provider = "fak_esploro",
    cache_dir = tempdir(),
    queue = q,
    batch_size = 1,
    sleep = 0,
    dry_run = FALSE,
    verbose = FALSE,
    downloader = downloader,
    use_wayback = FALSE,
    allow_non_pdf = TRUE
  )

  expect_equal(out$results$result_status, "available_live")
  expect_true(file.exists(out$results$target_file))
})

test_that("AUL download adapter keeps viewer candidates opt-in", {
  records <- data.frame(
    provider_id = "aul_primo",
    record_id = "alma991",
    native_id = "991",
    delivery_candidate_url = "https://alma.example/view/delivery/inst/991",
    stringsAsFactors = FALSE
  )
  conservative <- mp_prepare_aul_pdf_candidates(records)
  experimental <- mp_prepare_aul_pdf_candidates(records, include_viewer_candidates = TRUE)

  expect_true(is.na(conservative$url_fulltext))
  expect_equal(experimental$aul_candidate_source, "unresolved_alma_viewer")
  expect_equal(experimental$url_fulltext, records$delivery_candidate_url)
})

test_that("AUL download adapter accepts only explicitly verified resolved links", {
  records <- data.frame(
    provider_id = rep("aul_primo", 2),
    record_id = c("alma991", "alma992"),
    native_id = c("991", "992"),
    delivery_candidate_url = NA_character_,
    stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = c("alma991", "alma992"),
    url_fulltext = c("https://example.org/991.pdf", "https://example.org/992.pdf"),
    verified_pdf = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  out <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)

  expect_equal(out$url_fulltext[[1]], links$url_fulltext[[1]])
  expect_true(is.na(out$url_fulltext[[2]]))
  expect_equal(out$aul_candidate_source, c("verified_direct_pdf", "none"))
})

test_that("AUL download adapter rejects a verified row without an HTTP URL", {
  records <- data.frame(
    provider_id = "aul_primo",
    record_id = "alma991",
    native_id = "991",
    delivery_candidate_url = NA_character_,
    stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = "alma991",
    url_fulltext = "",
    verified_pdf = TRUE,
    stringsAsFactors = FALSE
  )

  out <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)
  expect_true(is.na(out$url_fulltext))
  expect_equal(out$aul_candidate_source, "none")
})

test_that("AUL download adapter expands multiple permitted files", {
  records <- data.frame(
    provider_id = "aul_primo", record_id = "alma991", native_id = "991",
    delivery_candidate_url = "https://alma.example/viewer", stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = rep("alma991", 2),
    url_fulltext = c("https://example.org/one.pdf", "https://example.org/two.pdf"),
    verified_pdf = TRUE, download_allowed = TRUE,
    file_id = c("file1", "file2"), file_label = c("One", "Two"),
    url_expires_at = "2099-01-01T01:00:00Z", resolution_status = "resolved_pdf",
    stringsAsFactors = FALSE
  )
  out <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)

  expect_equal(nrow(out), 2L)
  expect_equal(out$provider_record_id, c("991:file1", "991:file2"))
  expect_equal(
    out$military_id,
    c(
      "mil_aul_primo_alma_file_991_file1",
      "mil_aul_primo_alma_file_991_file2"
    )
  )
  expect_true(all(out$parent_military_id == "mil_aul_primo_alma_mms_id_991"))
  expect_equal(out$url_fulltext, links$url_fulltext)
})

test_that("generic Primo download adapter creates USMCU Alma file IDs", {
  records <- data.frame(
    provider_id = "usmcu_primo",
    record_id = "alma991003735899105241",
    native_id = "991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    full_record_url = "https://usmc.primo.exlibrisgroup.com/discovery/fulldisplay?docid=alma991003735899105241",
    title = "SOF Serving at the Nexus of Great Power Competition and Conflict.",
    creator = "Dudeck, Brendan J.",
    creation_year = 2025L,
    stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = "alma991003735899105241",
    url_fulltext = "https://files.example/CSC_2025_Dudeck_BJ.pdf",
    verified_pdf = TRUE,
    download_allowed = TRUE,
    file_id = "usmcu-file-1",
    file_label = "CSC_2025_Dudeck_BJ.pdf",
    url_expires_at = "2099-01-01T01:00:00Z",
    resolution_status = "resolved_pdf",
    stringsAsFactors = FALSE
  )

  out <- mp_prepare_primo_pdf_candidates(
    records,
    provider = "usmcu_primo",
    resolved_links = links
  )

  expect_equal(nrow(out), 1L)
  expect_equal(out$provider_id, "usmcu_primo")
  expect_equal(out$provider_record_id, "991003735899105241:usmcu-file-1")
  expect_equal(out$provider_id_type, "alma_file")
  expect_equal(
    out$military_id,
    "mil_usmcu_primo_alma_file_991003735899105241_usmcu_file_1"
  )
  expect_equal(
    out$parent_military_id,
    "mil_usmcu_primo_alma_mms_id_991003735899105241"
  )
  expect_equal(out$primo_file_id, "usmcu-file-1")
  expect_false("aul_file_id" %in% names(out))
})

test_that("USMCU download adapter exposes compatibility columns", {
  records <- data.frame(
    provider_id = "usmcu_primo",
    record_id = "alma991003735899105241",
    native_id = "991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    full_record_url = "https://usmc.primo.exlibrisgroup.com/discovery/fulldisplay?docid=alma991003735899105241",
    stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = "alma991003735899105241",
    url_fulltext = "https://files.example/CSC_2025_Dudeck_BJ.pdf",
    verified_pdf = TRUE,
    download_allowed = TRUE,
    file_id = "usmcu-file-1",
    file_label = "CSC_2025_Dudeck_BJ.pdf",
    url_expires_at = "2099-01-01T01:00:00Z",
    resolution_status = "resolved_pdf",
    stringsAsFactors = FALSE
  )

  out <- mp_prepare_usmcu_pdf_candidates(records, resolved_links = links)

  expect_equal(out$usmcu_candidate_source, "verified_direct_pdf")
  expect_equal(out$usmcu_file_id, "usmcu-file-1")
  expect_equal(out$usmcu_resolution_status, "resolved_pdf")
})

test_that("generic Primo download adapter keeps viewer candidates opt-in", {
  records <- data.frame(
    provider_id = "usmcu_primo",
    record_id = "alma991003735899105241",
    native_id = "991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    stringsAsFactors = FALSE
  )

  conservative <- mp_prepare_primo_pdf_candidates(records, provider = "usmcu_primo")
  experimental <- mp_prepare_primo_pdf_candidates(
    records,
    provider = "usmcu_primo",
    include_viewer_candidates = TRUE
  )

  expect_true(is.na(conservative$url_fulltext))
  expect_equal(conservative$primo_candidate_source, "none")
  expect_equal(experimental$primo_candidate_source, "unresolved_alma_viewer")
  expect_equal(experimental$url_fulltext, records$delivery_candidate_url)
})

test_that("generic Primo download adapter rejects mixed providers", {
  records <- data.frame(
    provider_id = "aul_primo",
    record_id = "alma991",
    native_id = "991",
    delivery_candidate_url = NA_character_,
    stringsAsFactors = FALSE
  )

  expect_error(
    mp_prepare_primo_pdf_candidates(records, provider = "usmcu_primo"),
    "records must contain only usmcu_primo rows"
  )
})

test_that("mp_download_aul exposes the integrated package workflow", {
  records <- data.frame(
    provider_id = "aul_primo", record_id = "alma991", native_id = "991",
    delivery_candidate_url = "https://alma.example/viewer",
    full_record_url = "https://aul.primo.exlibrisgroup.com/discovery/fulldisplay?docid=alma991",
    title = "Example", creator = "Author", creation_year = 2020L,
    collection_titles = "Collection", resource_type = "text",
    stringsAsFactors = FALSE
  )
  result <- mp_download_aul(
    records = records, mode = "full", resolve_batch = 1L, download_batch = 1L,
    resolution_cache_dir = tempfile(), pdf_cache_dir = tempfile(),
    output_dir = tempfile(), dry_run = TRUE, verbose = FALSE
  )

  expect_true(result$dry_run)
  expect_equal(result$candidates$military_id, "mil_aul_primo_alma_mms_id_991")
  expect_equal(result$candidates$provider_record_id, "991")
  expect_true(result$downloads$dry_run)
})

test_that("mp_download_usmcu exposes the integrated package workflow", {
  records <- data.frame(
    provider_id = "usmcu_primo",
    record_id = "alma991003735899105241",
    native_id = "991003735899105241",
    delivery_candidate_url = "https://na91.alma.exlibrisgroup.com/view/delivery/01USMCU_INST/991003735899105241",
    full_record_url = "https://usmc.primo.exlibrisgroup.com/discovery/fulldisplay?docid=alma991003735899105241",
    title = "Example MCU paper", creator = "Author", creation_year = 2025L,
    collection_titles = "CSC Student Papers AY 2025", resource_type = "STUDENT_PAPER",
    stringsAsFactors = FALSE
  )

  result <- mp_download_usmcu(
    records = records, mode = "full", resolve_batch = 1L, download_batch = 1L,
    resolution_cache_dir = tempfile(), pdf_cache_dir = tempfile(),
    output_dir = tempfile(), dry_run = TRUE, verbose = FALSE
  )

  expect_true(result$dry_run)
  expect_equal(result$provider_id, "usmcu_primo")
  expect_equal(result$candidates$military_id, "mil_usmcu_primo_alma_mms_id_991003735899105241")
  expect_equal(result$candidates$provider_record_id, "991003735899105241")
  expect_true("usmcu_candidate_source" %in% names(result$candidates))
  expect_true(result$downloads$dry_run)
})

test_that("AUL download adapter excludes expired signed URLs", {
  records <- data.frame(
    provider_id = "aul_primo", record_id = "alma991", native_id = "991",
    delivery_candidate_url = NA_character_, stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = "alma991", url_fulltext = "https://example.org/old.pdf",
    verified_pdf = TRUE, download_allowed = TRUE,
    url_expires_at = "2000-01-01T00:00:00Z", stringsAsFactors = FALSE
  )
  out <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)

  expect_equal(out$aul_candidate_source, "none")
  expect_true(is.na(out$url_fulltext))
})

test_that("AUL download adapter classifies restricted records explicitly", {
  records <- data.frame(
    provider_id = "aul_primo", record_id = "alma991", native_id = "991",
    delivery_candidate_url = NA_character_, stringsAsFactors = FALSE
  )
  links <- data.frame(
    record_id = "alma991", url_fulltext = NA_character_, verified_pdf = FALSE,
    download_allowed = FALSE, resolution_status = "view_only_restricted",
    stringsAsFactors = FALSE
  )
  adapted <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)
  queue <- mp_build_pdf_queue(adapted, provider = "aul_primo")

  expect_equal(adapted$pdf_coverage_group, "restricted")
  expect_equal(adapted$pdf_status_v1, "restricted_view_only")
  expect_equal(nrow(queue), 0L)
})

test_that("AUL download adapter ignores stale resolver interpretations", {
  records <- data.frame(
    provider_id = "aul_primo", record_id = "alma991", native_id = "991",
    delivery_candidate_url = NA_character_, stringsAsFactors = FALSE
  )
  links <- data.frame(
    resolver_version = "primo_delivery_v2", record_id = "alma991",
    url_fulltext = "https://example.org/report.pdf", verified_pdf = TRUE,
    download_allowed = TRUE, stringsAsFactors = FALSE
  )
  out <- mp_prepare_aul_pdf_candidates(records, resolved_links = links)

  expect_equal(out$aul_candidate_source, "none")
  expect_true(is.na(out$url_fulltext))
})
