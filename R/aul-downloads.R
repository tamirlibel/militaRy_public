# AUL adapter for the generic PDF queue and downloader.

mp_prepare_aul_pdf_candidates <- function(records,
                                          resolved_links = NULL,
                                          include_viewer_candidates = FALSE) {
  mp_prepare_primo_pdf_candidates(
    records = records,
    provider = "aul_primo",
    resolved_links = resolved_links,
    include_viewer_candidates = include_viewer_candidates,
    compatibility_prefix = "aul"
  )
}

mp_prepare_usmcu_pdf_candidates <- function(records,
                                            resolved_links = NULL,
                                            include_viewer_candidates = FALSE) {
  mp_prepare_primo_pdf_candidates(
    records = records,
    provider = "usmcu_primo",
    resolved_links = resolved_links,
    include_viewer_candidates = include_viewer_candidates,
    compatibility_prefix = "usmcu"
  )
}

mp_prepare_primo_pdf_candidates <- function(records,
                                            provider = "aul_primo",
                                            resolved_links = NULL,
                                            include_viewer_candidates = FALSE,
                                            compatibility_prefix = NULL) {
  config <- .mp_primo_config(provider)
  if (!is.data.frame(records)) {
    stop("records must be a Primo metadata data frame.", call. = FALSE)
  }
  required <- c("provider_id", "record_id", "native_id", "delivery_candidate_url")
  missing <- setdiff(required, names(records))
  if (length(missing) > 0L) {
      stop("records is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (any(records$provider_id != provider, na.rm = TRUE)) {
    stop("records must contain only ", provider, " rows.", call. = FALSE)
  }
  identity <- c("military_id", "provider_record_id", "provider_id_type")
  if (!all(identity %in% names(records))) {
    records <- mp_add_ids(
      records, provider_id = provider, provider_record_id_col = "native_id",
      canonical_url_col = if ("full_record_url" %in% names(records)) "full_record_url" else NULL,
      title_col = if ("title" %in% names(records)) "title" else NULL,
      authors_col = if ("creator" %in% names(records)) "creator" else NULL,
      year_col = if ("creation_year" %in% names(records)) "creation_year" else NULL,
      provider_id_type = config$native_id_type
    )
  }

  links <- NULL
  resolution_status <- rep(NA_character_, nrow(records))
  if (!is.null(resolved_links)) {
    if (!is.data.frame(resolved_links)) {
      stop("resolved_links must be a data frame.", call. = FALSE)
    }
    link_required <- c("record_id", "url_fulltext", "verified_pdf")
    link_missing <- setdiff(link_required, names(resolved_links))
    if (length(link_missing) > 0L) {
      stop(
        "resolved_links is missing required column(s): ",
        paste(link_missing, collapse = ", "),
        call. = FALSE
      )
    }
    if ("resolver_version" %in% names(resolved_links)) {
      resolved_links <- resolved_links[
        !is.na(resolved_links$resolver_version) &
          resolved_links$resolver_version == .mp_aul_resolver_version(),
        , drop = FALSE
      ]
    }
    if ("resolution_status" %in% names(resolved_links)) {
      status_rows <- resolved_links[!duplicated(resolved_links$record_id), , drop = FALSE]
      status_match <- match(records$record_id, status_rows$record_id)
      present_status <- !is.na(status_match)
      resolution_status[present_status] <- as.character(
        status_rows$resolution_status[status_match[present_status]]
      )
    }
    link_url <- trimws(as.character(resolved_links$url_fulltext))
    verified <- !is.na(resolved_links$verified_pdf) &
      as.logical(resolved_links$verified_pdf) &
      !is.na(link_url) & grepl("^https?://", link_url, ignore.case = TRUE)
    if ("download_allowed" %in% names(resolved_links)) {
      verified <- verified & !is.na(resolved_links$download_allowed) &
        as.logical(resolved_links$download_allowed)
    }
    if ("url_expires_at" %in% names(resolved_links)) {
      expiry <- suppressWarnings(as.POSIXct(
        resolved_links$url_expires_at,
        format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
      ))
      verified <- verified & (is.na(expiry) | expiry > Sys.time() + 300)
    }
    links <- resolved_links[verified, , drop = FALSE]
    links$url_fulltext <- link_url[verified]
    file_key <- if ("file_id" %in% names(links)) as.character(links$file_id) else links$url_fulltext
    missing_key <- is.na(file_key) | !nzchar(file_key)
    file_key[missing_key] <- links$url_fulltext[missing_key]
    links <- links[!duplicated(paste(links$record_id, file_key, sep = "|")), , drop = FALSE]
  }

  viewer_url <- trimws(as.character(records$delivery_candidate_url))
  has_viewer <- !is.na(viewer_url) & nzchar(viewer_url)
  native_id <- trimws(as.character(records$native_id))
  missing_native <- is.na(native_id) | !nzchar(native_id)
  native_id[missing_native] <- as.character(records$record_id[missing_native])

  direct <- data.frame()
  direct_record_ids <- character(0L)
  if (!is.null(links) && nrow(links)) {
    matched <- match(as.character(links$record_id), as.character(records$record_id))
    links <- links[!is.na(matched), , drop = FALSE]
    matched <- matched[!is.na(matched)]
    if (nrow(links)) {
      direct_record_ids <- unique(as.character(links$record_id))
      file_id <- if ("file_id" %in% names(links)) as.character(links$file_id) else NA_character_
      missing_file <- is.na(file_id) | !nzchar(file_id)
      file_id[missing_file] <- stats::ave(seq_len(nrow(links)), links$record_id, FUN = seq_along)[missing_file]
      parent_provider_record_id <- as.character(records$provider_record_id[matched])
      provider_record_id <- paste(parent_provider_record_id, file_id, sep = ":")
      direct <- data.frame(
        military_id = mp_make_id(
          provider, provider_record_id,
          provider_id_type = config$file_id_type
        ),
        provider_id = rep(provider, nrow(links)),
        provider_record_id = provider_record_id,
        provider_id_type = rep(config$file_id_type, nrow(links)),
        parent_military_id = as.character(records$military_id[matched]),
        parent_provider_record_id = parent_provider_record_id,
        url_fulltext = as.character(links$url_fulltext),
        primo_candidate_source = "verified_direct_pdf",
        primo_record_id = as.character(links$record_id),
        primo_viewer_url = viewer_url[matched],
        primo_file_id = file_id,
        primo_file_label = if ("file_label" %in% names(links)) as.character(links$file_label) else NA_character_,
        primo_url_expires_at = if ("url_expires_at" %in% names(links)) as.character(links$url_expires_at) else NA_character_,
        primo_resolution_status = if ("resolution_status" %in% names(links)) as.character(links$resolution_status) else NA_character_,
        pdf_status_v1 = "not_attempted_verified_url",
        pdf_coverage_group = "not_attempted",
        stringsAsFactors = FALSE
      )
    }
  }

  keep_base <- !as.character(records$record_id) %in% direct_record_ids
  use_viewer <- has_viewer & isTRUE(include_viewer_candidates)
  n_base <- sum(keep_base)
  base_status <- resolution_status[keep_base]
  restricted <- base_status %in% c("view_only_restricted", "access_denied")
  base <- if (!n_base && nrow(direct)) {
    direct[0, , drop = FALSE]
  } else data.frame(
    military_id = as.character(records$military_id[keep_base]),
    provider_id = rep(provider, n_base),
    provider_record_id = as.character(records$provider_record_id[keep_base]),
    provider_id_type = as.character(records$provider_id_type[keep_base]),
    parent_military_id = rep(NA_character_, n_base),
    parent_provider_record_id = rep(NA_character_, n_base),
    url_fulltext = ifelse(use_viewer[keep_base], viewer_url[keep_base], NA_character_),
    primo_candidate_source = ifelse(use_viewer[keep_base], "unresolved_alma_viewer", "none"),
    primo_record_id = as.character(records$record_id[keep_base]),
    primo_viewer_url = viewer_url[keep_base],
    primo_file_id = rep(NA_character_, n_base),
    primo_file_label = rep(NA_character_, n_base),
    primo_url_expires_at = rep(NA_character_, n_base),
    primo_resolution_status = base_status,
    pdf_status_v1 = ifelse(restricted, "restricted_view_only", "not_attempted_metadata_only"),
    pdf_coverage_group = ifelse(
      restricted, "restricted",
      ifelse(use_viewer[keep_base], "not_attempted", "no_fulltext_url")
    ),
    stringsAsFactors = FALSE
  )
  out <- rbind(direct, base)
  out <- .mp_add_primo_candidate_compatibility_columns(out, compatibility_prefix)
  rownames(out) <- NULL
  out
}

.mp_add_primo_candidate_compatibility_columns <- function(out, prefix = NULL) {
  if (is.null(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix)) {
    return(out)
  }
  map <- c(
    candidate_source = "primo_candidate_source",
    record_id = "primo_record_id",
    viewer_url = "primo_viewer_url",
    file_id = "primo_file_id",
    file_label = "primo_file_label",
    url_expires_at = "primo_url_expires_at",
    resolution_status = "primo_resolution_status"
  )
  for (suffix in names(map)) {
    out[[paste(prefix, suffix, sep = "_")]] <- out[[map[[suffix]]]]
  }
  out
}

mp_download_primo <- function(records = NULL,
                              provider = "aul_primo",
                              export_dir = .mp_default_export_dir(),
                              collection = NULL,
                              mode = c("sample", "full"),
                              sample_size = 25L,
                              resolve_batch = 5L,
                              download_batch = 5L,
                              resolution_cache_dir = NULL,
                              pdf_cache_dir = .mp_user_path("data", paste0(provider, "_pdf_cache")),
                              output_dir = .mp_user_path("data", "results", paste0(provider, "_pdf_workflow")),
                              timeout = 120,
                              sleep = 1,
                              retry_errors = FALSE,
                              dry_run = TRUE,
                              verbose = TRUE,
                              compatibility_prefix = NULL,
                              checkpoint_stem = NULL,
                              checkpoint_every = 1L,
                              write_resolution_csv = TRUE) {
  provider <- .mp_match_arg(provider, mp_available_primo_providers(), "provider")
  mode <- match.arg(mode)
  config <- .mp_primo_config(provider)
  if (is.null(collection)) {
    collection <- switch(
      provider,
      aul_primo = "aul_v1",
      usmcu_primo = "usmcu_v1",
      stop("Unsupported Primo provider: ", provider, call. = FALSE)
    )
  }
  resolution_cache_dir <- .mp_aul_first_nonempty(
    resolution_cache_dir,
    config$default_delivery_cache_dir
  )
  if (is.null(records)) records <- mp_read_collection(collection, export_dir = export_dir)
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  target <- if (identical(mode, "sample")) {
    mp_stratify_aul_record_sample(records, n_per_stratum = 1L, max_records = sample_size)
  } else {
    records
  }
  resolution <- mp_resolve_primo_delivery(
    target,
    provider = provider,
    cache_dir = resolution_cache_dir,
    batch_size = resolve_batch,
    timeout = timeout,
    sleep = sleep,
    dry_run = dry_run,
    resume = TRUE,
    retry_errors = retry_errors,
    verbose = verbose,
    checkpoint_stem = checkpoint_stem,
    write_checkpoint_csv = write_resolution_csv
  )
  resolved_links <- if (isTRUE(resolution$dry_run)) resolution$previous else resolution$checkpoint
  candidates <- mp_prepare_primo_pdf_candidates(
    target,
    provider = provider,
    resolved_links = resolved_links,
    compatibility_prefix = compatibility_prefix
  )
  queue <- mp_build_pdf_queue(
    candidates, provider = provider, cache_dir = pdf_cache_dir,
    include_attempted = FALSE, include_available = FALSE
  )
  downloads <- mp_download_pdfs(
    candidates,
    provider = provider,
    cache_dir = pdf_cache_dir,
    queue = queue,
    batch_size = download_batch,
    sleep = sleep,
    timeout = timeout,
    use_wayback = FALSE,
    dry_run = dry_run,
    log_dir = output_dir,
    verbose = verbose,
    checkpoint_every = checkpoint_every
  )
  list(
    provider_id = provider,
    mode = mode,
    dry_run = dry_run,
    records = records,
    target = target,
    resolution = resolution,
    candidates = candidates,
    queue = queue,
    queue_summary = mp_summarize_pdf_queue(queue),
    downloads = downloads
  )
}

mp_download_aul <- function(records = NULL,
                            export_dir = .mp_default_export_dir(),
                            mode = c("sample", "full"),
                            sample_size = 25L,
                            resolve_batch = 5L,
                            download_batch = 5L,
                            resolution_cache_dir = .mp_user_path("cache", "aul_delivery_cache"),
                            pdf_cache_dir = .mp_user_path("data", "aul_pdf_cache"),
                            output_dir = .mp_user_path("data", "results", "aul_pdf_workflow"),
                            timeout = 120,
                            sleep = 1,
                            retry_errors = FALSE,
                            dry_run = TRUE,
                            verbose = TRUE,
                            checkpoint_every = 1L,
                            write_resolution_csv = TRUE) {
  mode <- match.arg(mode)
  mp_download_primo(
    records = records,
    provider = "aul_primo",
    export_dir = export_dir,
    collection = "aul_v1",
    mode = mode,
    sample_size = sample_size,
    resolve_batch = resolve_batch,
    download_batch = download_batch,
    resolution_cache_dir = resolution_cache_dir,
    pdf_cache_dir = pdf_cache_dir,
    output_dir = output_dir,
    timeout = timeout,
    sleep = sleep,
    retry_errors = retry_errors,
    dry_run = dry_run,
    verbose = verbose,
    compatibility_prefix = "aul",
    checkpoint_stem = "aul_delivery_resolution",
    checkpoint_every = checkpoint_every,
    write_resolution_csv = write_resolution_csv
  )
}

mp_download_usmcu <- function(records = NULL,
                              export_dir = Sys.getenv(
                                "MILITARY_USMCU_EXPORT_DIR",
                                unset = file.path(.mp_default_export_dir(), "usmcu_student_papers")
                              ),
                              collection = "usmcu_v1",
                              mode = c("sample", "full"),
                              sample_size = 25L,
                              resolve_batch = 5L,
                              download_batch = 5L,
                              resolution_cache_dir = .mp_user_path("cache", "usmcu_delivery_cache"),
                              pdf_cache_dir = .mp_user_path("data", "usmcu_pdf_cache"),
                              output_dir = .mp_user_path("data", "results", "usmcu_pdf_workflow"),
                              timeout = 120,
                              sleep = 1,
                              retry_errors = FALSE,
                              dry_run = TRUE,
                              verbose = TRUE,
                              checkpoint_every = 1L,
                              write_resolution_csv = TRUE) {
  mode <- match.arg(mode)
  mp_download_primo(
    records = records,
    provider = "usmcu_primo",
    export_dir = export_dir,
    collection = collection,
    mode = mode,
    sample_size = sample_size,
    resolve_batch = resolve_batch,
    download_batch = download_batch,
    resolution_cache_dir = resolution_cache_dir,
    pdf_cache_dir = pdf_cache_dir,
    output_dir = output_dir,
    timeout = timeout,
    sleep = sleep,
    retry_errors = retry_errors,
    dry_run = dry_run,
    verbose = verbose,
    compatibility_prefix = "usmcu",
    checkpoint_stem = "usmcu_delivery_resolution",
    checkpoint_every = checkpoint_every,
    write_resolution_csv = write_resolution_csv
  )
}
