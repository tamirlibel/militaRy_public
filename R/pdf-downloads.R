# Generic PDF queue and downloader helpers.

mp_build_pdf_queue <- function(data,
                               provider,
                               cache_dir = file.path(.mp_default_cache_dir(), provider),
                               include_attempted = FALSE,
                               include_available = FALSE) {
  provider <- .mp_match_arg(provider, mp_available_providers(), "provider")
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  required <- c("military_id", "provider_id", "provider_record_id", "url_fulltext")
  missing <- setdiff(required, names(data))
  if (length(missing) > 0L) {
    stop("data is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }

  df <- data[data$provider_id == provider, , drop = FALSE]
  if (!include_available && "pdf_coverage_group" %in% names(df)) {
    df <- df[df$pdf_coverage_group != "available", , drop = FALSE]
  }
  if (!include_attempted && "pdf_coverage_group" %in% names(df)) {
    df <- df[df$pdf_coverage_group %in% c("not_attempted", "no_fulltext_url") |
      is.na(df$pdf_coverage_group), , drop = FALSE]
  }
  if (!nrow(df)) {
    return(data.frame(
      queue_id = integer(), military_id = character(), provider_id = character(),
      provider_record_id = character(), url_fulltext = character(),
      target_file = character(), has_url = logical(), already_downloaded = logical(),
      prior_pdf_status_v1 = character(), prior_pdf_coverage_group = character(),
      queue_status = character(), stringsAsFactors = FALSE
    ))
  }

  provider_record_id <- trimws(as.character(df$provider_record_id))
  file_stem <- .mp_safe_filename(provider_record_id)
  if (identical(provider, "fak_esploro") && "pdf_file_pid" %in% names(df)) {
    pid <- trimws(as.character(df$pdf_file_pid))
    has_pid <- !is.na(pid) & nzchar(pid)
    file_stem[has_pid] <- paste(.mp_safe_filename(provider_record_id[has_pid]), .mp_safe_filename(pid[has_pid]), sep = "_")
  }
  if (identical(provider, "nduc_nva") && "nva_file_identifier" %in% names(df)) {
    file_id <- trimws(as.character(df$nva_file_identifier))
    has_file_id <- !is.na(file_id) & nzchar(file_id)
    file_stem[has_file_id] <- paste(.mp_safe_filename(provider_record_id[has_file_id]), .mp_safe_filename(file_id[has_file_id]), sep = "_")
  }
  extension <- rep("pdf", nrow(df))
  if (identical(provider, "fak_esploro") && "pdf_content_type" %in% names(df)) {
    ext <- .mp_file_extension_from_content_type(df$pdf_content_type)
    extension[!is.na(ext) & nzchar(ext)] <- ext[!is.na(ext) & nzchar(ext)]
  }
  if (identical(provider, "nduc_nva")) {
    content_type <- if ("nva_file_mime_type" %in% names(df)) df$nva_file_mime_type else if ("pdf_content_type" %in% names(df)) df$pdf_content_type else NA_character_
    ext <- .mp_file_extension_from_content_type(content_type)
    extension[!is.na(ext) & nzchar(ext)] <- ext[!is.na(ext) & nzchar(ext)]
    if ("nva_file_name" %in% names(df)) {
      name_ext <- tolower(tools::file_ext(as.character(df$nva_file_name)))
      use_name_ext <- (is.na(ext) | !nzchar(ext)) & !is.na(name_ext) & nzchar(name_ext)
      extension[use_name_ext] <- name_ext[use_name_ext]
    }
  }
  target_file <- file.path(cache_dir, provider, paste0(file_stem, ".", extension))
  has_url <- !is.na(df$url_fulltext) & trimws(df$url_fulltext) != ""
  already_downloaded <- file.exists(target_file) & file.info(target_file)$size > 0

  out <- data.frame(
    queue_id = seq_len(nrow(df)),
    military_id = df$military_id,
    provider_id = df$provider_id,
    provider_record_id = provider_record_id,
    url_fulltext = df$url_fulltext,
    target_file = target_file,
    has_url = has_url,
    already_downloaded = already_downloaded,
    prior_pdf_status_v1 = if ("pdf_status_v1" %in% names(df)) df$pdf_status_v1 else rep(NA_character_, nrow(df)),
    prior_pdf_coverage_group = if ("pdf_coverage_group" %in% names(df)) df$pdf_coverage_group else rep(NA_character_, nrow(df)),
    queue_status = ifelse(
      already_downloaded,
      "already_downloaded",
      ifelse(has_url, "pending", "missing_url")
    ),
    stringsAsFactors = FALSE
  )

  rownames(out) <- NULL
  out
}

mp_summarize_pdf_queue <- function(queue) {
  if (!is.data.frame(queue)) {
    stop("queue must be a data frame.", call. = FALSE)
  }
  stack <- function(column, section) {
    if (!column %in% names(queue)) {
      return(data.frame(section = character(0L), value = character(0L), n = integer(0L)))
    }
    tab <- sort(table(queue[[column]], useNA = "ifany"), decreasing = TRUE)
    if (!length(tab)) {
      return(data.frame(section = character(0L), value = character(0L), n = integer(0L)))
    }
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  rbind(
    data.frame(section = "overview", value = "queue_rows", n = nrow(queue), stringsAsFactors = FALSE),
    stack("queue_status", "queue_status"),
    stack("prior_pdf_coverage_group", "prior_pdf_coverage_group"),
    stack("prior_pdf_status_v1", "prior_pdf_status_v1")
  )
}

mp_download_pdfs <- function(data,
                             provider,
                             cache_dir = file.path(.mp_default_cache_dir(), provider),
                             queue = NULL,
                             batch_size = 25L,
                             sleep = 2,
                             timeout = 120,
                             use_wayback = FALSE,
                             try_live = TRUE,
                             dry_run = TRUE,
                             log_dir = cache_dir,
                             verbose = TRUE,
                             downloader = NULL,
                             wayback_lookup = NULL,
                             stop_status = "failed_http_403",
                             stop_after_status = Inf,
                             checkpoint_every = 1L,
                             allow_non_pdf = FALSE) {
  provider <- .mp_match_arg(provider, mp_available_providers(), "provider")
  if (is.null(queue)) {
    queue <- mp_build_pdf_queue(data, provider = provider, cache_dir = cache_dir)
  }
  if (!is.data.frame(queue)) {
    stop("queue must be a data frame.", call. = FALSE)
  }
  if (is.na(batch_size) || batch_size < 1L) {
    stop("batch_size must be a positive integer.", call. = FALSE)
  }
  if (is.na(sleep) || sleep < 0) {
    stop("sleep must be a non-negative number.", call. = FALSE)
  }
  if (is.na(timeout) || timeout < 1L) {
    stop("timeout must be a positive number.", call. = FALSE)
  }
  if (is.na(stop_after_status) || stop_after_status < 1) {
    stop("stop_after_status must be a positive number.", call. = FALSE)
  }
  checkpoint_every <- as.integer(checkpoint_every)
  if (is.na(checkpoint_every) || checkpoint_every < 1L) {
    stop("checkpoint_every must be a positive integer.", call. = FALSE)
  }

  pending <- queue[queue$queue_status == "pending", , drop = FALSE]
  pending <- pending[seq_len(min(nrow(pending), as.integer(batch_size))), , drop = FALSE]

  if (isTRUE(dry_run)) {
    return(list(
      dry_run = TRUE,
      use_wayback = use_wayback,
      try_live = try_live,
      batch_size = as.integer(batch_size),
      selected_rows = nrow(pending),
      queue_summary = mp_summarize_pdf_queue(queue),
      selected_queue = pending
    ))
  }

  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  log_path <- file.path(log_dir, paste0("militaRy_pdf_download_log_", timestamp, ".csv"))
  checkpoint_path <- file.path(log_dir, "militaRy_pdf_download_queue_checkpoint.rds")
  if (!nrow(pending)) {
    .mp_save_pdf_queue_checkpoint(queue, checkpoint_path)
    return(list(
      dry_run = FALSE,
      use_wayback = use_wayback,
      log_path = NA_character_,
      checkpoint_path = checkpoint_path,
      results = data.frame(
        attempted_at = character(), queue_id = integer(), military_id = character(),
        provider_id = character(), provider_record_id = character(),
        url_fulltext = character(), target_file = character(),
        result_source = character(), result_status = character(),
        result_size = numeric(), result_error = character(),
        wayback_url = character(), elapsed_seconds = numeric(),
        stringsAsFactors = FALSE
      ),
      queue = queue
    ))
  }

  if (is.null(downloader)) {
    downloader <- function(url, dest, timeout) {
      if (identical(provider, "nduc_nva")) {
        return(.mp_download_nduc_nva_filelink(url, dest, timeout = timeout, validate_pdf = !isTRUE(allow_non_pdf)))
      }
      .mp_download_file(url, dest, timeout = timeout, validate_pdf = !isTRUE(allow_non_pdf))
    }
  }
  if (is.null(wayback_lookup)) {
    wayback_lookup <- .mp_wayback_lookup
  }

  results <- vector("list", nrow(pending))
  consecutive_stop_status <- 0L
  for (i in seq_len(nrow(pending))) {
    row <- pending[i, , drop = FALSE]
    if (isTRUE(verbose)) {
      cat(sprintf(
        "[%s] PDF %d/%d: %s\n",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        i,
        nrow(pending),
        row$provider_record_id
      ))
      utils::flush.console()
    }
    started_at <- Sys.time()
    live <- if (isTRUE(try_live)) {
      downloader(row$url_fulltext, row$target_file, timeout = timeout)
    } else {
      list(ok = FALSE, status = "skipped_live", size = NA_real_, error = "Live download skipped.")
    }
    final <- live
    source <- if (isTRUE(try_live)) "live" else "wayback"
    wayback_url <- NA_character_

    if (!isTRUE(live$ok) && isTRUE(use_wayback)) {
      if (isTRUE(verbose)) {
        cat(sprintf("  live failed: %s; trying Wayback\n", live$status %||% "failed"))
        utils::flush.console()
      }
      wb <- wayback_lookup(row$url_fulltext, timeout = timeout)
      if (!is.na(wb$url) && nzchar(wb$url)) {
        wayback_url <- wb$url
        archived <- downloader(wb$url, row$target_file, timeout = timeout)
        final <- archived
        source <- "wayback"
      } else {
        final <- list(ok = FALSE, status = "failed_no_wayback_snapshot", size = NA_real_, error = wb$error %||% "No Wayback snapshot found.")
        source <- "wayback"
      }
    }

    result <- data.frame(
      attempted_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      queue_id = row$queue_id,
      military_id = row$military_id,
      provider_id = row$provider_id,
      provider_record_id = row$provider_record_id,
      url_fulltext = row$url_fulltext,
      target_file = row$target_file,
      result_source = source,
      result_status = if (isTRUE(final$ok)) paste0("available_", source) else final$status,
      result_size = final$size %||% NA_real_,
      result_error = final$error %||% NA_character_,
      wayback_url = wayback_url,
      elapsed_seconds = round(as.numeric(difftime(Sys.time(), started_at, units = "secs")), 2),
      stringsAsFactors = FALSE
    )
    results[[i]] <- result
    .mp_append_csv(result, log_path)

    if (isTRUE(verbose)) {
      cat(sprintf("  -> %s", result$result_status))
      if (!is.na(result$result_size)) {
        cat(sprintf(" (%s bytes)", format(result$result_size, big.mark = ",")))
      }
      if (!is.na(result$result_error) && nzchar(result$result_error)) {
        cat(sprintf(" [%s]", result$result_error))
      }
      cat("\n")
      utils::flush.console()
    }

    queue$queue_status[queue$queue_id == row$queue_id] <- result$result_status
    if (i %% checkpoint_every == 0L || i == nrow(pending)) {
      .mp_save_pdf_queue_checkpoint(queue, checkpoint_path)
    }

    if (!is.null(stop_status) && identical(result$result_status, stop_status)) {
      consecutive_stop_status <- consecutive_stop_status + 1L
    } else {
      consecutive_stop_status <- 0L
    }
    if (is.finite(stop_after_status) && consecutive_stop_status >= stop_after_status) {
      if (isTRUE(verbose)) {
        cat(sprintf(
          "Stopping after %d consecutive %s results. Checkpoint saved.\n",
          consecutive_stop_status,
          stop_status
        ))
        utils::flush.console()
      }
      break
    }

    if (i < nrow(pending) && sleep > 0) {
      Sys.sleep(sleep)
    }
  }

  out <- do.call(rbind, Filter(Negate(is.null), results))
  rownames(out) <- NULL
  list(
    dry_run = FALSE,
    use_wayback = use_wayback,
    log_path = log_path,
    checkpoint_path = checkpoint_path,
    results = out,
    queue = queue
  )
}

.mp_save_pdf_queue_checkpoint <- function(queue, path) {
  if (exists(".mp_write_rds", mode = "function")) {
    return(.mp_write_rds(queue, path))
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(basename(path), "_"), tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(queue, tmp)
  if (file.exists(path)) unlink(path)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
  }
  invisible(path)
}

.mp_default_cache_dir <- function() {
  Sys.getenv(
    "MILITARY_PDF_CACHE_DIR",
    unset = .mp_user_path("data", "pdf_cache")
  )
}

.mp_safe_filename <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9._-]+", "_", x)
  x[x == "" | is.na(x)] <- "missing_id"
  x
}

.mp_download_file <- function(url, dest, timeout = 120, accept = NULL, validate_pdf = TRUE) {
  accept <- accept %||% "application/pdf,application/octet-stream,*/*;q=0.8"
  tmp <- paste0(dest, ".tmp")
  res <- .mp_http_download(url, tmp, accept = accept, timeout = timeout)
  if (!isTRUE(res$ok)) {
    return(list(ok = FALSE, status = .mp_download_error_status(res$error), size = NA_real_, error = res$error))
  }

  if (!file.exists(tmp) || file.info(tmp)$size <= 0) {
    if (file.exists(tmp)) {
      unlink(tmp)
    }
    return(list(ok = FALSE, status = "failed_empty_file", size = NA_real_, error = "Downloaded file was empty."))
  }

  if (isTRUE(validate_pdf)) {
    validation <- .mp_validate_pdf_file(tmp)
    if (!isTRUE(validation$ok)) {
      unlink(tmp)
      return(validation)
    }
  }

  if (file.exists(dest)) unlink(dest)
  file.rename(tmp, dest)
  list(ok = TRUE, status = "available_live", size = file.info(dest)$size, error = NA_character_)
}

.mp_validate_pdf_file <- function(path) {
  if (!file.exists(path) || file.info(path)$size < 5) {
    return(list(
      ok = FALSE,
      status = "failed_not_pdf",
      size = if (file.exists(path)) file.info(path)$size else NA_real_,
      error = "Downloaded response is too short to be a PDF."
    ))
  }
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  signature <- rawToChar(readBin(con, what = "raw", n = 5L))
  if (!identical(signature, "%PDF-")) {
    return(list(
      ok = FALSE,
      status = "failed_not_pdf",
      size = file.info(path)$size,
      error = "Downloaded response does not begin with the PDF signature."
    ))
  }
  list(ok = TRUE, status = "valid_pdf", size = file.info(path)$size, error = NA_character_)
}

.mp_file_extension_from_content_type <- function(content_type) {
  content_type <- tolower(trimws(as.character(content_type)))
  content_type <- sub(";.*$", "", content_type)
  out <- rep(NA_character_, length(content_type))
  out[content_type %in% "application/pdf"] <- "pdf"
  out[content_type %in% "application/msword"] <- "doc"
  out[content_type %in% "application/vnd.openxmlformats-officedocument.wordprocessingml.document"] <- "docx"
  out[content_type %in% "application/vnd.ms-excel"] <- "xls"
  out[content_type %in% "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"] <- "xlsx"
  out[content_type %in% "application/vnd.ms-powerpoint"] <- "ppt"
  out[content_type %in% "application/vnd.openxmlformats-officedocument.presentationml.presentation"] <- "pptx"
  out[content_type %in% "text/plain"] <- "txt"
  out[content_type %in% "text/html"] <- "html"
  out[content_type %in% "image/jpeg"] <- "jpg"
  out[content_type %in% "image/png"] <- "png"
  out[content_type %in% "image/gif"] <- "gif"
  out[content_type %in% "application/zip"] <- "zip"
  out[content_type %in% "application/octet-stream"] <- "bin"
  out
}

.mp_download_response_file <- function(url, dest, timeout = 120, accept = NULL) {
  accept <- accept %||% "*/*"
  tmp <- paste0(dest, ".tmp")
  res <- .mp_http_download(url, tmp, accept = accept, timeout = timeout)
  if (!isTRUE(res$ok)) {
    return(list(ok = FALSE, status = .mp_download_error_status(res$error), size = NA_real_,
                error = res$error, content_type = res$content_type))
  }

  if (!file.exists(tmp) || file.info(tmp)$size <= 0) {
    if (file.exists(tmp)) {
      unlink(tmp)
    }
    return(list(ok = FALSE, status = "failed_empty_file", size = NA_real_,
                error = "Downloaded file was empty.", content_type = res$content_type))
  }

  if (file.exists(dest)) unlink(dest)
  file.rename(tmp, dest)
  list(ok = TRUE, status = "available_response", size = file.info(dest)$size,
       error = NA_character_, content_type = res$content_type)
}

.mp_wayback_lookup <- function(url, timeout = 30, max_snapshots = 3L) {
  cdx_url <- paste0(
    "https://web.archive.org/cdx/search/cdx",
    "?url=", utils::URLencode(url, reserved = TRUE),
    "&output=json",
    "&limit=", as.integer(max_snapshots),
    "&filter=statuscode:200",
    "&fl=timestamp,statuscode,original",
    "&collapse=digest"
  )

  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  dl <- .mp_download_response_file(
    cdx_url,
    tmp,
    timeout = timeout,
    accept = "application/json,text/plain,*/*;q=0.8"
  )
  if (!isTRUE(dl$ok)) {
    return(list(url = NA_character_, error = dl$error))
  }

  txt <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
  if (length(txt) == 0L || !requireNamespace("jsonlite", quietly = TRUE)) {
    return(list(url = NA_character_, error = "Wayback lookup returned no parseable JSON."))
  }

  parsed <- tryCatch(jsonlite::fromJSON(paste(txt, collapse = "\n")), error = function(e) e)
  if (inherits(parsed, "error") || length(parsed) < 2L) {
    return(list(url = NA_character_, error = "No Wayback HTTP 200 snapshot found."))
  }

  rows <- parsed[-1L, , drop = FALSE]
  ts <- rows[, 1L]
  original <- rows[, 3L]
  list(url = paste0("https://web.archive.org/web/", ts[[1L]], "id_/", original[[1L]]), error = NA_character_)
}

.mp_download_error_status <- function(error) {
  error <- as.character(error)
  if (grepl("404", error, fixed = TRUE)) {
    return("failed_http_404")
  }
  if (grepl("403", error, fixed = TRUE)) {
    return("failed_http_403")
  }
  if (grepl("timeout|timed out", error, ignore.case = TRUE)) {
    return("failed_timeout")
  }
  "failed_download"
}

.mp_append_csv <- function(row, path) {
  write_header <- !file.exists(path)
  utils::write.table(
    row,
    file = path,
    sep = ",",
    row.names = FALSE,
    col.names = write_header,
    append = !write_header,
    qmethod = "double",
    fileEncoding = "UTF-8"
  )
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) y else x
}
