# Cached, resumable resolution of AUL Alma delivery endpoints.

mp_parse_aul_delivery_response <- function(body,
                                           content_type = NA_character_,
                                           response_url = NA_character_,
                                           record_id = NA_character_,
                                           http_status = 200L) {
  raw_body <- if (is.raw(body)) body else charToRaw(paste(as.character(body), collapse = "\n"))
  signature <- if (length(raw_body) >= 5L) rawToChar(raw_body[seq_len(5L)]) else ""
  content_type <- tolower(.mp_aul_first_nonempty(content_type, ""))
  response_url <- .mp_aul_first_nonempty(response_url)
  http_status <- suppressWarnings(as.integer(http_status))

  if (identical(signature, "%PDF-") || grepl("application/pdf", content_type, fixed = TRUE)) {
    return(.mp_aul_resolution_row(
      record_id, response_url, response_url, "resolved_pdf", TRUE,
      http_status, content_type, 1L, NA_character_
    ))
  }
  if (!is.na(http_status) && http_status %in% c(401L, 403L)) {
    return(.mp_aul_resolution_row(
      record_id, response_url, NA_character_, "access_denied", FALSE,
      http_status, content_type, 0L, paste("HTTP", http_status)
    ))
  }

  text <- if (length(raw_body)) {
    tryCatch(rawToChar(raw_body, multiple = FALSE), error = function(e) "")
  } else {
    ""
  }
  lower <- tolower(text)
  if (grepl("sign[ -]?in|log[ -]?in|authentication required|access denied", lower, perl = TRUE)) {
    status <- if (grepl("access denied", lower, fixed = TRUE)) "access_denied" else "authentication_required"
    return(.mp_aul_resolution_row(
      record_id, response_url, NA_character_, status, FALSE,
      http_status, content_type, 0L, NA_character_
    ))
  }

  urls <- character(0L)
  if (nzchar(text) && requireNamespace("jsonlite", quietly = TRUE) &&
      (grepl("json", content_type, fixed = TRUE) || grepl("^[[:space:]]*(\\{|\\[)", text))) {
    parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(parsed)) urls <- .mp_aul_collect_urls(parsed)
  }
  matches <- gregexpr("https?://[^\"'<>[:space:]]+", text, perl = TRUE)
  html_urls <- regmatches(text, matches)[[1L]]
  urls <- unique(c(urls, html_urls))
  urls <- gsub("\\\\/", "/", urls)
  urls <- gsub("&amp;", "&", urls, fixed = TRUE)
  urls <- sub("[),.;]+$", "", urls)
  urls <- .mp_aul_absolutize_urls(urls, response_url)
  urls <- urls[grepl("^https?://", urls, ignore.case = TRUE)]
  urls <- urls[!grepl("thumbnail|favicon|google.*books|\\.js([?#]|$)|\\.css([?#]|$)", urls, ignore.case = TRUE)]

  if (!length(urls)) {
    return(.mp_aul_resolution_row(
      record_id, response_url, NA_character_, "no_candidate", FALSE,
      http_status, content_type, 0L, NA_character_
    ))
  }
  score <- 100L * grepl("[.]pdf([?#]|$)", urls, ignore.case = TRUE) +
    20L * grepl("download|representation|digital|delivery", urls, ignore.case = TRUE) +
    5L * grepl("file|stream|content", urls, ignore.case = TRUE)
  urls <- urls[order(-score, nchar(urls))]
  .mp_aul_resolution_row(
    record_id, response_url, urls[[1L]], "candidate_found", FALSE,
    http_status, content_type, length(urls), NA_character_
  )
}

mp_extract_aul_har_links <- function(path) {
  if (!file.exists(path)) stop("HAR file not found: ", path, call. = FALSE)
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("The jsonlite package is required to inspect HAR files.", call. = FALSE)
  }
  har <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  entries <- har$log$entries
  if (is.null(entries) || !length(entries)) return(.mp_aul_empty_har_links())

  rows <- lapply(seq_along(entries), function(i) {
    entry <- entries[[i]]
    request_url <- .mp_aul_first_nonempty(entry$request$url)
    headers <- .mp_aul_har_headers(entry$request$headers)
    referer <- .mp_aul_first_nonempty(headers[["referer"]])
    status <- suppressWarnings(as.integer(entry$response$status))
    mime <- tolower(.mp_aul_first_nonempty(entry$response$content$mimeType, ""))
    context <- paste(request_url, referer)
    relevant <- grepl("exlibrisgroup|/delivery/|/representation/|[.]pdf([?#]|$)", context, ignore.case = TRUE) ||
      grepl("application/pdf", mime, fixed = TRUE)
    if (!relevant) return(NULL)
    mms <- .mp_aul_extract_mms(context)
    verified <- !is.na(status) && status >= 200L && status < 300L &&
      grepl("application/pdf", mime, fixed = TRUE)
    data.frame(
      record_id = if (is.na(mms)) NA_character_ else paste0("alma", mms),
      mms_id = mms,
      url_fulltext = request_url,
      verified_pdf = verified,
      evidence = if (verified) "har_response_content_type" else "har_candidate_request",
      http_status = status,
      content_type = if (nzchar(mime)) mime else NA_character_,
      referer = referer,
      har_entry = i,
      stringsAsFactors = FALSE
    )
  })
  out <- Filter(Negate(is.null), rows)
  if (!length(out)) return(.mp_aul_empty_har_links())
  out <- do.call(rbind, out)
  out <- out[order(!out$verified_pdf, out$record_id, out$har_entry), , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_resolve_aul_delivery <- function(records,
                                    cache_dir = .mp_user_path("cache", "aul_delivery_cache"),
                                    batch_size = 25L,
                                    timeout = 30,
                                    sleep = 1,
                                    dry_run = TRUE,
                                    resume = TRUE,
                                    retry_errors = FALSE,
                                    verbose = TRUE,
                                    fetcher = NULL) {
  mp_resolve_primo_delivery(
    records = records,
    provider = "aul_primo",
    cache_dir = cache_dir,
    batch_size = batch_size,
    timeout = timeout,
    sleep = sleep,
    dry_run = dry_run,
    resume = resume,
    retry_errors = retry_errors,
    verbose = verbose,
    fetcher = fetcher,
    checkpoint_stem = "aul_delivery_resolution"
  )
}

mp_resolve_usmcu_delivery <- function(records,
                                      cache_dir = .mp_user_path("cache", "usmcu_delivery_cache"),
                                      batch_size = 25L,
                                      timeout = 30,
                                      sleep = 1,
                                      dry_run = TRUE,
                                      resume = TRUE,
                                      retry_errors = FALSE,
                                      verbose = TRUE,
                                      fetcher = NULL) {
  mp_resolve_primo_delivery(
    records = records,
    provider = "usmcu_primo",
    cache_dir = cache_dir,
    batch_size = batch_size,
    timeout = timeout,
    sleep = sleep,
    dry_run = dry_run,
    resume = resume,
    retry_errors = retry_errors,
    verbose = verbose,
    fetcher = fetcher,
    checkpoint_stem = "usmcu_delivery_resolution"
  )
}

mp_resolve_primo_delivery <- function(records,
                                      provider = "aul_primo",
                                      cache_dir = NULL,
                                      base_url = NULL,
                                      vid = NULL,
                                      inst = NULL,
                                      lang = NULL,
                                      batch_size = 25L,
                                      timeout = 30,
                                      sleep = 1,
                                      dry_run = TRUE,
                                      resume = TRUE,
                                      retry_errors = FALSE,
                                      verbose = TRUE,
                                      fetcher = NULL,
                                      checkpoint_stem = NULL,
                                      write_checkpoint_csv = TRUE) {
  config <- .mp_primo_config(
    provider,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang
  )
  cache_dir <- .mp_aul_first_nonempty(cache_dir, config$default_delivery_cache_dir)
  checkpoint_stem <- .mp_aul_first_nonempty(
    checkpoint_stem,
    paste0(provider, "_delivery_resolution")
  )
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  required <- "record_id"
  missing <- setdiff(required, names(records))
  if (length(missing)) stop("records is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  batch_size <- as.integer(batch_size)
  if (is.na(batch_size) || batch_size < 1L) stop("batch_size must be positive.", call. = FALSE)
  if (is.na(timeout) || timeout < 1) stop("timeout must be positive.", call. = FALSE)
  if (is.na(sleep) || sleep < 0) stop("sleep must be non-negative.", call. = FALSE)

  record_id <- unname(trimws(as.character(records$record_id)))
  eligible <- !is.na(record_id) & nzchar(record_id)
  viewer <- if ("delivery_candidate_url" %in% names(records)) {
    unname(as.character(records$delivery_candidate_url))
  } else {
    rep(NA_character_, nrow(records))
  }
  full_record <- if ("full_record_url" %in% names(records)) {
    unname(as.character(records$full_record_url))
  } else {
    rep(NA_character_, nrow(records))
  }
  primo_base <- unname(vapply(
    full_record,
    .mp_primo_base_url,
    character(1L),
    default_base_url = config$base_url
  ))
  planned <- data.frame(
    record_id = record_id[eligible],
    viewer_url = viewer[eligible],
    primo_base_url = primo_base[eligible],
    stringsAsFactors = FALSE
  )
  planned <- planned[!duplicated(planned$record_id), , drop = FALSE]
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  checkpoint_path <- file.path(cache_dir, paste0(checkpoint_stem, "_checkpoint.rds"))
  checkpoint_csv <- file.path(cache_dir, paste0(checkpoint_stem, "_checkpoint.csv"))
  previous <- .mp_read_aul_resolution_checkpoint(
    checkpoint_path,
    checkpoint_csv,
    resume = resume
  )
  done <- .mp_aul_fresh_resolution_ids(previous, retry_errors = retry_errors)
  planned <- planned[!planned$record_id %in% done, , drop = FALSE]
  selected <- utils::head(planned, batch_size)
  if (isTRUE(dry_run)) {
    return(list(provider_id = provider, dry_run = TRUE, planned = planned, selected = selected, previous = previous,
                checkpoint_path = checkpoint_path, checkpoint_csv = checkpoint_csv))
  }
  if (is.null(fetcher)) {
    cookie_file <- file.path(cache_dir, paste0(.mp_safe_filename(provider), "_delivery_cookies.txt"))
    fetcher <- function(url, timeout) {
      .mp_fetch_aul_delivery_response(url, timeout, cookie_file = cookie_file)
    }
  }

  current <- vector("list", nrow(selected))
  for (i in seq_len(nrow(selected))) {
    row <- selected[i, , drop = FALSE]
    if (isTRUE(verbose)) cat(sprintf("[%d/%d] Resolve %s\n", i, nrow(selected), row$record_id))
    started <- Sys.time()
    resolution <- .mp_resolve_aul_primo_record(
      row,
      fetcher = fetcher,
      timeout = timeout,
      cache_dir = cache_dir,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang
    )
    resolution$provider_id <- provider
    resolution$attempted_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    resolution$elapsed_seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
    current[[i]] <- resolution
    combined <- .mp_merge_aul_resolutions(previous, do.call(rbind, Filter(Negate(is.null), current)))
    .mp_write_rds(combined, checkpoint_path)
    if (isTRUE(write_checkpoint_csv)) {
      .mp_write_csv(combined, checkpoint_csv)
    }
    if (isTRUE(verbose)) {
      summary_status <- paste(sort(unique(resolution$resolution_status)), collapse = ", ")
      cat(sprintf("  -> %s\n", summary_status))
    }
    if (i < nrow(selected) && sleep > 0) Sys.sleep(sleep)
  }
  results <- if (length(current)) do.call(rbind, current) else .mp_aul_empty_resolution()
  checkpoint <- .mp_merge_aul_resolutions(previous, results)
  if (nrow(results) && !"provider_id" %in% names(results)) {
    results$provider_id <- provider
  }
  if (nrow(checkpoint) && !"provider_id" %in% names(checkpoint)) {
    checkpoint$provider_id <- provider
  }
  list(provider_id = provider, dry_run = FALSE, planned = planned, selected = selected, results = results,
       checkpoint = checkpoint, checkpoint_path = checkpoint_path, checkpoint_csv = checkpoint_csv)
}

.mp_resolve_aul_primo_record <- function(row, fetcher, timeout, cache_dir,
                                         vid = .mp_aul_default_vid(),
                                         inst = .mp_aul_default_inst(),
                                         lang = "en") {
  record_id <- as.character(row$record_id)
  base <- sub("/+$", "", as.character(row$primo_base_url))
  edelivery_url <- paste0(
    base, "/primaws/rest/pub/edelivery/", utils::URLencode(record_id, reserved = TRUE),
    "?vid=", utils::URLencode(vid, reserved = TRUE),
    "&lang=", utils::URLencode(lang, reserved = TRUE),
    "&googleScholar=false"
  )
  edelivery <- tryCatch(fetcher(edelivery_url, timeout), error = function(e) e)
  if (inherits(edelivery, "error")) {
    return(.mp_aul_primo_resolution_row(
      record_id, row$viewer_url, status = "request_error", error = conditionMessage(edelivery)
    ))
  }
  .mp_cache_aul_delivery_response(edelivery, record_id, edelivery_url, cache_dir, "edelivery")
  if (is.na(edelivery$http_status) || edelivery$http_status < 200L || edelivery$http_status >= 300L) {
    return(.mp_aul_primo_resolution_row(
      record_id, row$viewer_url, status = paste0("edelivery_http_", edelivery$http_status),
      http_status = edelivery$http_status
    ))
  }
  parsed <- .mp_aul_parse_json_response(edelivery$body)
  if (is.null(parsed)) {
    return(.mp_aul_primo_resolution_row(
      record_id, row$viewer_url, status = "invalid_edelivery_response",
      http_status = edelivery$http_status, content_type = edelivery$content_type
    ))
  }
  services <- .mp_aul_object_list(parsed$electronicServices)
  services <- Filter(function(service) {
    identical(toupper(.mp_aul_first_nonempty(service$serviceType, "")), "DIGITAL") &&
      !is.na(.mp_aul_first_nonempty(service$ilsApiId))
  }, services)
  if (!length(services)) {
    return(.mp_aul_primo_resolution_row(
      record_id, row$viewer_url, status = "no_digital_service",
      http_status = edelivery$http_status, content_type = edelivery$content_type
    ))
  }
  representation_ids <- vapply(services, function(x) .mp_aul_first_nonempty(x$ilsApiId), character(1L))
  services <- services[!duplicated(representation_ids)]
  representation_ids <- representation_ids[!duplicated(representation_ids)]
  rows <- Map(function(service, representation_id) {
    .mp_resolve_aul_representation(
      record_id, row$viewer_url, base, service, representation_id,
      fetcher = fetcher, timeout = timeout, cache_dir = cache_dir,
      inst = inst, lang = lang
    )
  }, services, representation_ids)
  do.call(rbind, rows)
}

.mp_resolve_aul_representation <- function(record_id, viewer_url, base, service,
                                           representation_id, fetcher, timeout,
                                           cache_dir,
                                           inst = .mp_aul_default_inst(),
                                           lang = "en") {
  representation_url <- paste0(
    base, "/primaws/rest/priv/delivery/representationInfo?inst=",
    utils::URLencode(inst, reserved = TRUE),
    "&lang=", utils::URLencode(lang, reserved = TRUE),
    "&mmsId=&pid=", utils::URLencode(representation_id, reserved = TRUE),
    "&repId="
  )
  response <- tryCatch(fetcher(representation_url, timeout), error = function(e) e)
  if (inherits(response, "error")) {
    return(.mp_aul_primo_resolution_row(
      record_id, viewer_url, representation_id = representation_id,
      service_url = .mp_aul_first_nonempty(service$serviceUrl),
      status = "representation_request_error", error = conditionMessage(response)
    ))
  }
  .mp_cache_aul_delivery_response(
    response, record_id, representation_url, cache_dir,
    paste0("representation_", .mp_safe_filename(representation_id))
  )
  if (is.na(response$http_status) || response$http_status < 200L || response$http_status >= 300L) {
    return(.mp_aul_primo_resolution_row(
      record_id, viewer_url, representation_id = representation_id,
      service_url = .mp_aul_first_nonempty(service$serviceUrl),
      status = paste0("representation_http_", response$http_status),
      http_status = response$http_status
    ))
  }
  parsed <- .mp_aul_parse_json_response(response$body)
  if (is.null(parsed) || !identical(tolower(.mp_aul_first_nonempty(parsed$status, "")), "ok")) {
    return(.mp_aul_primo_resolution_row(
      record_id, viewer_url, representation_id = representation_id,
      service_url = .mp_aul_first_nonempty(service$serviceUrl),
      status = "invalid_representation_response", http_status = response$http_status,
      content_type = response$content_type
    ))
  }
  files <- .mp_aul_object_list(parsed$data$files)
  if (!length(files)) {
    return(.mp_aul_primo_resolution_row(
      record_id, viewer_url, representation_id = representation_id,
      service_url = .mp_aul_first_nonempty(service$serviceUrl),
      status = "representation_has_no_files", http_status = response$http_status,
      content_type = response$content_type, file_count = 0L,
      download_allowed = isTRUE(parsed$allowDownload)
    ))
  }
  service_access <- !identical(service$hasAccess, FALSE) && !isTRUE(service$registrationRequired)
  viewer_policy_allows <- isTRUE(parsed$allowDownload) &&
    !isTRUE(parsed$restrictDigitalImageDownload)
  rows <- lapply(seq_along(files), function(i) {
    file <- files[[i]]
    attachment_url <- .mp_aul_first_nonempty(file$downloadUrl)
    download_url <- .mp_aul_first_nonempty(attachment_url, file$url)
    file_type <- .mp_aul_first_nonempty(file$contentType, file$fileType, file$format)
    is_pdf <- grepl("pdf", .mp_aul_first_nonempty(file_type, ""), ignore.case = TRUE) ||
      grepl("[.]pdf([?#]|$)", .mp_aul_first_nonempty(file$path, download_url, ""), ignore.case = TRUE)
    access_ok <- !identical(file$isAccessRightsOk, FALSE)
    has_url <- !is.na(download_url) && grepl("^https?://", download_url, ignore.case = TRUE)
    has_attachment_url <- !is.na(attachment_url) &&
      grepl("^https?://", attachment_url, ignore.case = TRUE)
    permitted <- service_access && access_ok && has_url &&
      (has_attachment_url || viewer_policy_allows)
    status <- if (!service_access || !access_ok) {
      "access_denied"
    } else if (!has_attachment_url && !viewer_policy_allows) {
      "view_only_restricted"
    } else if (!has_url) {
      "download_url_missing"
    } else if (!is_pdf) {
      "downloadable_non_pdf"
    } else {
      "resolved_pdf"
    }
    .mp_aul_primo_resolution_row(
      record_id, viewer_url, url_fulltext = if (permitted) download_url else NA_character_,
      status = status, verified_pdf = permitted && is_pdf,
      http_status = response$http_status, content_type = file_type,
      representation_id = representation_id,
      service_url = .mp_aul_first_nonempty(service$serviceUrl),
      file_id = .mp_aul_first_nonempty(file$pid), file_index = i,
      file_count = length(files), file_label = .mp_aul_first_nonempty(file$label),
      file_size = .mp_aul_first_nonempty(file$size),
      file_size_bytes = suppressWarnings(as.numeric(.mp_aul_first_nonempty(file$fileSize))),
      download_allowed = permitted, access_rights_ok = access_ok,
      api_allow_download = isTRUE(parsed$allowDownload),
      api_restrict_digital_image_download = isTRUE(parsed$restrictDigitalImageDownload),
      download_url_source = if (has_attachment_url) "downloadUrl" else "url",
      url_expires_at = if (permitted) .mp_aul_signed_url_expiry(download_url) else NA_character_
    )
  })
  do.call(rbind, rows)
}

.mp_aul_primo_resolution_row <- function(record_id, viewer_url,
                                          url_fulltext = NA_character_, status,
                                          verified_pdf = FALSE,
                                          http_status = NA_integer_,
                                          content_type = NA_character_,
                                          error = NA_character_,
                                          representation_id = NA_character_,
                                          service_url = NA_character_,
                                          file_id = NA_character_,
                                          file_index = NA_integer_,
                                          file_count = NA_integer_,
                                          file_label = NA_character_,
                                          file_size = NA_character_,
                                          file_size_bytes = NA_real_,
                                          download_allowed = FALSE,
                                          access_rights_ok = NA,
                                          api_allow_download = NA,
                                          api_restrict_digital_image_download = NA,
                                          download_url_source = NA_character_,
                                          url_expires_at = NA_character_) {
  out <- .mp_aul_resolution_row(
    record_id, viewer_url, url_fulltext, status, verified_pdf,
    http_status, content_type, file_count %||% 0L, error
  )
  out$resolver_version <- .mp_aul_resolver_version()
  out$representation_id <- as.character(representation_id)
  out$service_url <- as.character(service_url)
  out$file_id <- as.character(file_id)
  out$file_index <- as.integer(file_index)
  out$file_count <- as.integer(file_count)
  out$file_label <- as.character(file_label)
  out$file_size <- as.character(file_size)
  out$file_size_bytes <- as.numeric(file_size_bytes)
  out$download_allowed <- as.logical(download_allowed)
  out$access_rights_ok <- as.logical(access_rights_ok)
  out$api_allow_download <- as.logical(api_allow_download)
  out$api_restrict_digital_image_download <- as.logical(api_restrict_digital_image_download)
  out$download_url_source <- as.character(download_url_source)
  out$url_expires_at <- as.character(url_expires_at)
  out
}

.mp_aul_parse_json_response <- function(body) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) return(NULL)
  if (is.raw(body)) {
    connection <- rawConnection(body)
    on.exit(close(connection), add = TRUE)
    return(tryCatch(
      jsonlite::fromJSON(connection, simplifyVector = FALSE),
      error = function(e) NULL
    ))
  }
  text <- paste(as.character(body), collapse = "\n")
  tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
}

.mp_aul_primo_base_url <- function(full_record_url) {
  .mp_primo_base_url(full_record_url, default_base_url = "https://aul.primo.exlibrisgroup.com")
}

.mp_primo_base_url <- function(full_record_url,
                               default_base_url = "https://aul.primo.exlibrisgroup.com") {
  value <- .mp_aul_first_nonempty(full_record_url)
  if (is.na(value) || !grepl("^https?://", value)) {
    return(default_base_url)
  }
  sub("^(https?://[^/]+).*$", "\\1", value)
}

.mp_aul_signed_url_expiry <- function(url) {
  get_param <- function(name) {
    pattern <- paste0("[?&]", name, "=([^&]+)")
    hit <- regexec(pattern, url, perl = TRUE, ignore.case = TRUE)
    value <- regmatches(url, hit)[[1L]]
    if (length(value) < 2L) NA_character_ else utils::URLdecode(value[[2L]])
  }
  amz_date <- get_param("X-Amz-Date")
  amz_seconds <- suppressWarnings(as.numeric(get_param("X-Amz-Expires")))
  expiry <- as.POSIXct(NA)
  if (!is.na(amz_date) && !is.na(amz_seconds)) {
    started <- as.POSIXct(amz_date, format = "%Y%m%dT%H%M%SZ", tz = "UTC")
    expiry <- started + amz_seconds
  } else {
    epoch <- suppressWarnings(as.numeric(get_param("Expires")))
    if (!is.na(epoch)) expiry <- as.POSIXct(epoch, origin = "1970-01-01", tz = "UTC")
  }
  if (is.na(expiry)) NA_character_ else format(expiry, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

.mp_aul_fresh_resolution_ids <- function(previous, retry_errors = FALSE) {
  if (!is.data.frame(previous) || !nrow(previous) || !"resolver_version" %in% names(previous)) {
    return(character(0L))
  }
  current <- previous[previous$resolver_version == .mp_aul_resolver_version(), , drop = FALSE]
  if (!nrow(current)) return(character(0L))
  groups <- split(seq_len(nrow(current)), current$record_id)
  fresh <- vapply(groups, function(index) {
    rows <- current[index, , drop = FALSE]
    retryable <- grepl(
      "request_error$|^invalid_.*_response$|_http_5[0-9][0-9]$",
      rows$resolution_status
    )
    if (isTRUE(retry_errors) && any(retryable)) return(FALSE)
    verified <- !is.na(rows$verified_pdf) & rows$verified_pdf
    if (!any(verified)) return(TRUE)
    expiry <- suppressWarnings(as.POSIXct(rows$url_expires_at[verified], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    all(is.na(expiry) | expiry > Sys.time() + 300)
  }, logical(1L))
  names(fresh)[fresh]
}

.mp_aul_resolver_version <- function() "primo_delivery_v3"

.mp_fetch_aul_delivery_response <- function(url, timeout, cookie_file = NULL) {
  .mp_http_fetch(
    url,
    accept = "application/json,text/html,application/pdf,*/*;q=0.8",
    timeout = timeout,
    cookie_file = cookie_file
  )
}

.mp_aul_resolution_row <- function(record_id, viewer_url, url_fulltext, status,
                                    verified_pdf, http_status, content_type,
                                    candidate_count, error) {
  data.frame(
    record_id = as.character(record_id), viewer_url = as.character(viewer_url),
    url_fulltext = as.character(url_fulltext), verified_pdf = as.logical(verified_pdf),
    resolution_status = as.character(status), http_status = as.integer(http_status),
    content_type = as.character(content_type), candidate_count = as.integer(candidate_count),
    error = as.character(error), stringsAsFactors = FALSE
  )
}

.mp_aul_collect_urls <- function(x) {
  if (is.character(x)) return(x[grepl("^(https?://|/)", x, ignore.case = TRUE)])
  if (!is.list(x)) return(character(0L))
  unique(unlist(lapply(x, .mp_aul_collect_urls), use.names = FALSE))
}

.mp_aul_absolutize_urls <- function(urls, base_url) {
  if (!length(urls)) return(urls)
  urls <- trimws(urls)
  relative <- grepl("^/", urls)
  if (any(relative) && !is.na(base_url) && grepl("^https?://", base_url)) {
    origin <- sub("^(https?://[^/]+).*$", "\\1", base_url)
    urls[relative] <- paste0(origin, urls[relative])
  }
  unique(urls)
}

.mp_aul_extract_mms <- function(x) {
  hit <- regexpr("(?:alma)?([0-9]{12,18})", x, perl = TRUE, ignore.case = TRUE)
  if (hit[[1L]] < 0L) return(NA_character_)
  sub("^alma", "", regmatches(x, hit), ignore.case = TRUE)
}

.mp_aul_har_headers <- function(headers) {
  out <- list()
  for (header in headers %||% list()) {
    name <- tolower(.mp_aul_first_nonempty(header$name, ""))
    if (nzchar(name)) out[[name]] <- .mp_aul_first_nonempty(header$value)
  }
  out
}

.mp_cache_aul_delivery_response <- function(response, record_id, url, cache_dir, stage) {
  cache_key <- paste(record_id, stage, sep = "_")
  path <- file.path(cache_dir, paste0("raw_", .mp_short_cache_token(cache_key), ".rds"))
  body <- response$body
  if (is.raw(body) && length(body) > 1048576L) body <- body[seq_len(1048576L)]
  cached <- tryCatch(
    {
      .mp_write_rds(
        list(
          url = url, fetched_at = Sys.time(), http_status = response$http_status,
          content_type = response$content_type, final_url = response$final_url, body = body
        ),
        path
      )
      TRUE
    },
    error = function(e) FALSE
  )
  if (!isTRUE(cached)) {
    return(invisible(NA_character_))
  }
  invisible(path)
}

.mp_short_cache_token <- function(x) {
  ints <- utf8ToInt(as.character(x))
  if (!length(ints)) return("00000000")
  value1 <- sum(as.numeric(ints) * seq_along(ints)) %% 2147483647
  value2 <- sum((as.numeric(ints) + 17) ^ 2 * seq_along(ints)) %% 2147483647
  paste0(sprintf("%08x", as.integer(value1)), sprintf("%08x", as.integer(value2)))
}

.mp_merge_aul_resolutions <- function(previous, current) {
  if (!nrow(previous)) return(current)
  if (!nrow(current)) return(previous)
  previous <- previous[!previous$record_id %in% current$record_id, , drop = FALSE]
  columns <- union(names(previous), names(current))
  rbind(.mp_aul_align_columns(previous, columns), .mp_aul_align_columns(current, columns))
}

.mp_read_aul_resolution_checkpoint <- function(checkpoint_path, checkpoint_csv, resume = TRUE) {
  if (!isTRUE(resume)) return(.mp_aul_empty_resolution())
  if (file.exists(checkpoint_path) && file.info(checkpoint_path)$size > 0) {
    rds <- tryCatch(readRDS(checkpoint_path), error = function(e) e)
    if (is.data.frame(rds)) return(rds)
  }
  if (file.exists(checkpoint_csv) && file.info(checkpoint_csv)$size > 0) {
    csv <- tryCatch(
      utils::read.csv(checkpoint_csv, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) e
    )
    if (is.data.frame(csv)) {
      template <- .mp_aul_empty_resolution()
      columns <- union(names(template), names(csv))
      return(.mp_aul_align_columns(csv, columns))
    }
  }
  .mp_aul_empty_resolution()
}

.mp_aul_empty_resolution <- function() {
  out <- .mp_aul_resolution_row(NA, NA, NA, NA, FALSE, NA, NA, 0L, NA)
  out$attempted_at <- NA_character_
  out$elapsed_seconds <- NA_real_
  out[0, , drop = FALSE]
}

.mp_aul_empty_har_links <- function() {
  data.frame(record_id = character(), mms_id = character(), url_fulltext = character(),
             verified_pdf = logical(), evidence = character(), http_status = integer(),
             content_type = character(), referer = character(), har_entry = integer(),
             stringsAsFactors = FALSE)
}
