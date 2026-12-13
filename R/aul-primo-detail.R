# Air University Library Primo record-detail and normalized metadata helpers.

mp_aul_record_search_url <- function(record_id = NULL,
                                     mms_id = NULL,
                                     base_url = .mp_aul_default_base_url(),
                                     vid = .mp_aul_default_vid(),
                                     inst = .mp_aul_default_inst(),
                                     lang = "en",
                                     scope = "browse_search",
                                     tab = "default_tab",
                                     skip_delivery = FALSE) {
  mms_id <- .mp_aul_resolve_mms_id(record_id, mms_id)
  params <- c(
    offset = 0L,
    inst = inst,
    limit = 10L,
    vid = vid,
    scope = scope,
    tab = tab,
    q = paste("any", "contains", mms_id, sep = ","),
    lang = lang,
    sort = "rank",
    rtaLinks = "true",
    skipDelivery = if (isTRUE(skip_delivery)) "Y" else "N"
  )
  paste0(
    sub("/+$", "", base_url),
    "/primaws/rest/pub/pnxs?",
    .mp_aul_query_string(params)
  )
}

mp_fetch_aul_record_detail <- function(record_id = NULL,
                                       mms_id = NULL,
                                       base_url = .mp_aul_default_base_url(),
                                       vid = .mp_aul_default_vid(),
                                       inst = .mp_aul_default_inst(),
                                       lang = "en",
                                       scope = "browse_search",
                                       tab = "default_tab",
                                       timeout = 120,
                                       cache_dir = getOption("militaRy.aul_cache_dir"),
                                       use_cache = getOption(
                                         "militaRy.aul_use_cache",
                                         !is.null(cache_dir)
                                       ),
                                       refresh = getOption(
                                         "militaRy.aul_refresh_cache",
                                         FALSE
                                       )) {
  mms_id <- .mp_aul_resolve_mms_id(record_id, mms_id)
  url <- mp_aul_record_search_url(
    record_id = record_id,
    mms_id = mms_id,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    scope = scope,
    tab = tab,
    skip_delivery = FALSE
  )
  page <- .mp_aul_fetch_json_url(
    url,
    timeout = timeout,
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh
  )
  docs <- .mp_aul_object_list(page$docs)
  matched <- Filter(function(doc) {
    control <- doc$pnx$control
    ids <- c(
      .mp_aul_pnx_values(control, "recordid"),
      .mp_aul_pnx_values(control, "sourcerecordid")
    )
    any(.mp_aul_strip_alma_prefix(ids) == mms_id)
  }, docs)
  if (!length(matched)) {
    stop("AUL record detail was not found for MMS ID: ", mms_id, call. = FALSE)
  }

  selected <- matched[[1L]]
  selected_page <- page
  selected_page$docs <- list(selected)
  list(
    record_id = .mp_aul_first_nonempty(
      .mp_aul_pnx_first(selected$pnx$control, "recordid"),
      paste0("alma", mms_id)
    ),
    mms_id = mms_id,
    request_url = url,
    cache_status = .mp_aul_attr_chr(page, "aul_cache_status"),
    cache_path = .mp_aul_attr_chr(page, "aul_cache_path"),
    raw = selected_page,
    metadata = mp_flatten_aul_pnxs_docs(
      selected_page,
      collection_id = NA_character_,
      base_url = base_url,
      vid = vid,
      lang = lang
    ),
    delivery = mp_flatten_aul_record_delivery(
      selected_page,
      inst = inst
    ),
    delivery_links = mp_flatten_aul_delivery_links(selected_page)
  )
}

mp_aul_alma_delivery_url <- function(mms_id,
                                     alma_base_url = "https://na91.alma.exlibrisgroup.com",
                                     inst = .mp_aul_default_inst()) {
  mms_id <- .mp_aul_resolve_mms_id(mms_id = mms_id)
  base <- sub("/+$", "", alma_base_url)
  path <- if (grepl("//[a-z]{2}[0-9]+[.]alma[.]exlibrisgroup[.]com$", base)) {
    paste(inst, mms_id, sep = "/")
  } else {
    mms_id
  }
  paste0(base, "/view/delivery/", path)
}

mp_aul_thumbnail_delivery_url <- function(mms_id,
                                           alma_base_url = "https://na91.alma.exlibrisgroup.com",
                                           inst = .mp_aul_default_inst()) {
  mms_id <- .mp_aul_resolve_mms_id(mms_id = mms_id)
  base <- sub("/+$", "", alma_base_url)
  paste0(base, "/view/delivery/thumbnail/", inst, "/", mms_id)
}

mp_flatten_aul_record_delivery <- function(page,
                                           inst = .mp_aul_default_inst()) {
  docs <- .mp_aul_object_list(page$docs)
  if (!length(docs)) {
    return(.mp_aul_empty_delivery())
  }

  rows <- lapply(docs, function(doc) {
    control <- doc$pnx$control
    display <- doc$pnx$display
    delivery <- doc$delivery
    best <- delivery$bestlocation
    record_id <- .mp_aul_first_nonempty(
      .mp_aul_pnx_first(control, "recordid"),
      .mp_aul_pnx_first(control, "sourcerecordid")
    )
    mms_id <- .mp_aul_first_nonempty(
      .mp_aul_pnx_first(display, "mms"),
      .mp_aul_pnx_first(control, "sourcerecordid"),
      .mp_aul_strip_alma_prefix(record_id)
    )
    alma_base <- .mp_aul_alma_base_url(.mp_aul_chr(doc[["@id"]]))
    links <- .mp_aul_delivery_links_for_doc(doc)
    online_links <- if (nrow(links)) {
      sum(links$is_online %in% TRUE)
    } else {
      0L
    }
    digital_claim <- isTRUE(delivery$hasD) ||
      "Alma-D" %in% unlist(delivery$deliveryCategory, use.names = FALSE)
    candidate <- if (isTRUE(digital_claim) && !is.na(mms_id) && nzchar(mms_id)) {
      mp_aul_alma_delivery_url(mms_id, alma_base_url = alma_base, inst = inst)
    } else {
      NA_character_
    }
    thumbnail <- if (isTRUE(digital_claim) && !is.na(mms_id) && nzchar(mms_id)) {
      mp_aul_thumbnail_delivery_url(mms_id, alma_base_url = alma_base, inst = inst)
    } else {
      NA_character_
    }
    access_status <- if (online_links > 0L) {
      "online_link_available"
    } else if (isTRUE(digital_claim)) {
      "digital_candidate_unresolved"
    } else if (length(.mp_aul_object_list(delivery$holding))) {
      "physical_only"
    } else {
      "unknown"
    }

    data.frame(
      provider_id = "aul_primo",
      record_id = record_id,
      mms_id = mms_id,
      delivery_has_digital = isTRUE(digital_claim),
      delivery_categories = .mp_aul_collapse(unlist(
        delivery$deliveryCategory,
        use.names = FALSE
      )),
      service_modes = .mp_aul_collapse(unlist(delivery$serviceMode, use.names = FALSE)),
      availability = .mp_aul_collapse(unlist(delivery$availability, use.names = FALSE)),
      availability_links = .mp_aul_collapse(unlist(
        delivery$availabilityLinks,
        use.names = FALSE
      )),
      physical_holding_count = length(.mp_aul_object_list(delivery$holding)),
      electronic_service_count = length(.mp_aul_object_list(delivery$electronicServices)) +
        length(.mp_aul_object_list(delivery$additionalElectronicServices)),
      online_link_count = as.integer(online_links),
      availability_status = .mp_aul_chr(best$availabilityStatus),
      library_code = .mp_aul_chr(best$libraryCode),
      main_location = .mp_aul_chr(best$mainLocation),
      sub_location = .mp_aul_chr(best$subLocation),
      call_number = .mp_aul_chr(best$callNumber),
      alma_base_url = alma_base,
      delivery_candidate_url = candidate,
      thumbnail_candidate_url = thumbnail,
      delivery_access_status = access_status,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

mp_flatten_aul_delivery_links <- function(page) {
  docs <- .mp_aul_object_list(page$docs)
  rows <- lapply(docs, .mp_aul_delivery_links_for_doc)
  .mp_aul_rbind_or_empty(rows, .mp_aul_empty_delivery_links())
}

mp_probe_aul_delivery <- function(url, timeout = 60) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("The httr2 package is required to probe AUL delivery URLs.", call. = FALSE)
  }
  if (length(url) != 1L || is.na(url) || !nzchar(url)) {
    stop("url must be a single non-empty string.", call. = FALSE)
  }

  started <- Sys.time()
  response <- tryCatch({
    httr2::req_perform(.mp_http_request(url, accept = "application/json", timeout = timeout))
  }, error = function(e) e)
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  if (inherits(response, "error")) {
    return(data.frame(
      url = url,
      http_status = NA_integer_,
      content_type = NA_character_,
      denied_message = NA_character_,
      access_status = "request_error",
      elapsed_seconds = elapsed,
      error = conditionMessage(response),
      stringsAsFactors = FALSE
    ))
  }

  status <- httr2::resp_status(response)
  access <- if (status >= 200L && status < 400L) {
    "reachable"
  } else if (status == 401L) {
    "authentication_required"
  } else if (status == 403L) {
    "access_restricted"
  } else if (status == 404L) {
    "not_found"
  } else {
    "http_error"
  }
  data.frame(
    url = url,
    http_status = status,
    content_type = .mp_aul_first_nonempty(
      httr2::resp_header(response, "content-type")
    ),
    denied_message = .mp_aul_first_nonempty(
      httr2::resp_header(response, "x-denied-message")
    ),
    access_status = access,
    elapsed_seconds = elapsed,
    error = NA_character_,
    stringsAsFactors = FALSE
  )
}

mp_sample_aul_records <- function(items,
                                  n_per_type = 1L,
                                  digital_first = TRUE,
                                  max_records = 25L) {
  if (!is.data.frame(items) || !nrow(items)) {
    return(items[0, , drop = FALSE])
  }
  n_per_type <- max(1L, as.integer(n_per_type))
  max_records <- max(1L, as.integer(max_records))
  keep <- !duplicated(.mp_aul_record_key(items))
  x <- items[keep, , drop = FALSE]
  type <- .mp_aul_column(x, "resource_type")
  type[is.na(type) | !nzchar(type)] <- "unknown"
  digital <- .mp_aul_column(x, "has_digital", default = FALSE)
  rank <- suppressWarnings(as.integer(.mp_aul_column(x, "result_rank", default = NA)))
  rank[is.na(rank)] <- .Machine$integer.max
  x <- x[order(type, if (isTRUE(digital_first)) !as.logical(digital) else FALSE, rank), , drop = FALSE]
  type <- type[order(type, if (isTRUE(digital_first)) !as.logical(digital) else FALSE, rank)]
  selected <- unlist(
    lapply(split(seq_len(nrow(x)), type), utils::head, n = n_per_type),
    use.names = FALSE
  )
  x[selected[seq_len(min(length(selected), max_records))], , drop = FALSE]
}

mp_stratify_aul_record_sample <- function(items,
                                          n_per_stratum = 1L,
                                          max_records = 120L,
                                          digital_first = TRUE) {
  if (!is.data.frame(items) || !nrow(items)) {
    return(items[0, , drop = FALSE])
  }
  n_per_stratum <- max(1L, as.integer(n_per_stratum))
  max_records <- max(1L, as.integer(max_records))
  keys <- .mp_aul_record_key(items)
  chosen <- .mp_aul_best_metadata_indices(items, keys)
  x <- items[chosen, , drop = FALSE]

  collection <- as.character(.mp_aul_column(x, "collection_title"))
  missing_collection <- is.na(collection) | !nzchar(collection)
  collection[missing_collection] <- as.character(.mp_aul_column(x, "collection_titles"))[missing_collection]
  collection[is.na(collection) | !nzchar(collection)] <- "unknown_collection"
  type <- as.character(.mp_aul_column(x, "resource_type"))
  type[is.na(type) | !nzchar(type)] <- "unknown_type"
  date <- as.character(.mp_aul_column(x, "sort_creation_date"))
  missing_date <- is.na(date) | !nzchar(date)
  date[missing_date] <- as.character(.mp_aul_column(x, "creation_date"))[missing_date]
  year <- vapply(date, .mp_aul_extract_year, integer(1L))
  decade <- ifelse(is.na(year), "unknown_decade", paste0(floor(year / 10L) * 10L, "s"))
  digital <- as.logical(.mp_aul_column(x, "has_digital", FALSE))
  if ("has_digital_claim" %in% names(x)) digital <- digital | as.logical(x$has_digital_claim)
  digital[is.na(digital)] <- FALSE
  rank <- suppressWarnings(as.integer(.mp_aul_column(x, "result_rank", NA)))
  rank[is.na(rank)] <- .Machine$integer.max
  stratum <- paste(collection, decade, type, sep = " | ")
  ordered <- order(stratum, if (isTRUE(digital_first)) !digital else FALSE, rank)
  x <- x[ordered, , drop = FALSE]
  stratum <- stratum[ordered]
  selected <- unlist(
    lapply(split(seq_len(nrow(x)), stratum), utils::head, n = n_per_stratum),
    use.names = FALSE
  )
  selected <- selected[seq_len(min(length(selected), max_records))]
  out <- x[selected, , drop = FALSE]
  out$sample_collection <- collection[ordered][selected]
  out$sample_decade <- decade[ordered][selected]
  out$sample_resource_type <- type[ordered][selected]
  out$sample_stratum <- stratum[selected]
  rownames(out) <- NULL
  out
}

mp_normalize_aul_metadata <- function(items,
                                      delivery = NULL,
                                      deduplicate = TRUE) {
  if (!is.data.frame(items)) {
    stop("items must be a data frame.", call. = FALSE)
  }
  if (!nrow(items)) {
    return(.mp_aul_empty_normalized())
  }
  keys <- .mp_aul_record_key(items)
  if (isTRUE(deduplicate)) {
    chosen_index <- .mp_aul_best_metadata_indices(items, keys)
    chosen_keys <- keys[chosen_index]
    groups <- split(seq_len(nrow(items)), keys)
    source_row_count <- lengths(groups[chosen_keys])
    collapse_group <- function(name, sep = "; ") {
      if (!name %in% names(items)) {
        return(rep(NA_character_, length(chosen_keys)))
      }
      values <- split(as.character(items[[name]]), keys)
      vapply(values[chosen_keys], .mp_aul_collapse, character(1L), sep = sep)
    }
    collection_ids <- collapse_group("collection_id")
    collection_titles <- collapse_group("collection_title")
    collection_paths <- collapse_group("collection_path", sep = " | ")
  } else {
    chosen_index <- seq_len(nrow(items))
    chosen_keys <- paste0(keys, "#", chosen_index)
    source_row_count <- rep(1L, nrow(items))
    collection_ids <- as.character(.mp_aul_column(items, "collection_id"))
    collection_titles <- as.character(.mp_aul_column(items, "collection_title"))
    collection_paths <- as.character(.mp_aul_column(items, "collection_path"))
  }
  chosen <- items[chosen_index, , drop = FALSE]
  record_id <- as.character(.mp_aul_column(chosen, "record_id"))
  mms_id <- as.character(.mp_aul_column(chosen, "mms_id"))
  missing_mms <- is.na(mms_id) | !nzchar(mms_id)
  mms_id[missing_mms] <- .mp_aul_strip_alma_prefix(record_id[missing_mms])

  creation_date <- as.character(.mp_aul_column(chosen, "creation_date"))
  sort_date <- as.character(.mp_aul_column(chosen, "sort_creation_date"))
  missing_creation <- is.na(creation_date) | !nzchar(creation_date)
  creation_date[missing_creation] <- sort_date[missing_creation]
  year_source <- sort_date
  missing_sort <- is.na(year_source) | !nzchar(year_source)
  year_source[missing_sort] <- creation_date[missing_sort]
  creation_year <- vapply(year_source, .mp_aul_extract_year, integer(1L))

  delivery_index <- .mp_aul_delivery_index(delivery)
  delivery_match <- rep(NA_integer_, nrow(chosen))
  if (!is.null(delivery_index)) {
    delivery_match <- match(record_id, delivery_index$record_id)
    missing_delivery <- is.na(delivery_match)
    delivery_match[missing_delivery] <- match(
      mms_id[missing_delivery],
      delivery_index$mms_id
    )
  }
  detail_column <- function(name, default = NA_character_) {
    out <- rep(default, nrow(chosen))
    if (!is.null(delivery_index) && name %in% names(delivery_index)) {
      matched <- !is.na(delivery_match)
      out[matched] <- delivery_index[[name]][delivery_match[matched]]
    }
    out
  }

  item_digital <- as.logical(.mp_aul_column(chosen, "has_digital", FALSE))
  item_digital[is.na(item_digital)] <- FALSE
  detail_digital <- as.logical(detail_column("delivery_has_digital", FALSE))
  detail_digital[is.na(detail_digital)] <- FALSE
  digital_claim <- item_digital | detail_digital
  pnx_api_id <- as.character(.mp_aul_column(chosen, "pnx_api_id"))
  alma_base <- vapply(pnx_api_id, .mp_aul_alma_base_url, character(1L))

  candidate <- as.character(detail_column("delivery_candidate_url"))
  missing_candidate <- (is.na(candidate) | !nzchar(candidate)) & digital_claim &
    !is.na(mms_id) & nzchar(mms_id)
  candidate[missing_candidate] <- .mp_aul_delivery_url_vector(
    mms_id[missing_candidate],
    alma_base[missing_candidate]
  )
  thumbnail <- as.character(.mp_aul_column(chosen, "thumbnail_url"))
  detail_thumbnail <- as.character(detail_column("thumbnail_candidate_url"))
  missing_thumbnail <- is.na(thumbnail) | !nzchar(thumbnail)
  thumbnail[missing_thumbnail] <- detail_thumbnail[missing_thumbnail]
  missing_thumbnail <- (is.na(thumbnail) | !nzchar(thumbnail)) & digital_claim &
    !is.na(mms_id) & nzchar(mms_id)
  thumbnail[missing_thumbnail] <- paste0(
    sub("/+$", "", alma_base[missing_thumbnail]),
    "/view/delivery/thumbnail/",
    .mp_aul_default_inst(),
    "/",
    mms_id[missing_thumbnail]
  )
  delivery_status <- as.character(detail_column("delivery_access_status"))
  missing_status <- is.na(delivery_status) | !nzchar(delivery_status)
  delivery_status[missing_status] <- ifelse(
    digital_claim[missing_status],
    "not_probed",
    "no_digital_claim"
  )

  out <- data.frame(
    provider_id = rep("aul_primo", nrow(chosen)),
    record_id = record_id,
    native_id = mms_id,
    mms_id = mms_id,
    title = .mp_aul_column(chosen, "title"),
    creator = .mp_aul_column(chosen, "creator"),
    contributor = .mp_aul_column(chosen, "contributor"),
    publisher = .mp_aul_column(chosen, "publisher"),
    creation_date = creation_date,
    creation_year = creation_year,
    language = .mp_aul_column(chosen, "language"),
    resource_type = .mp_aul_column(chosen, "resource_type"),
    format = .mp_aul_column(chosen, "format"),
    genre = .mp_aul_column(chosen, "genre"),
    subjects = .mp_aul_column(chosen, "subjects"),
    abstract = .mp_aul_column(chosen, "description"),
    notes = .mp_aul_column(chosen, "notes"),
    oclc_id = .mp_aul_column(chosen, "oclc_id"),
    place = .mp_aul_column(chosen, "place"),
    collection_ids = collection_ids,
    collection_titles = collection_titles,
    collection_paths = collection_paths,
    source_id = .mp_aul_column(chosen, "source_id"),
    source_system = .mp_aul_column(chosen, "source_system"),
    source_record_id = .mp_aul_column(chosen, "source_record_id"),
    has_digital_claim = digital_claim,
    delivery_access_status = delivery_status,
    delivery_candidate_url = candidate,
    thumbnail_url = thumbnail,
    full_record_url = .mp_aul_column(chosen, "full_display_url"),
    pnx_api_id = pnx_api_id,
    source_row_count = as.integer(source_row_count),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out[order(out$record_id, out$native_id), , drop = FALSE]
}

mp_merge_aul_normalized_metadata <- function(existing, updates) {
  if (!is.data.frame(existing) || !is.data.frame(updates)) {
    stop("existing and updates must be data frames.", call. = FALSE)
  }
  if (!nrow(existing)) {
    return(updates)
  }
  if (!nrow(updates)) {
    return(existing)
  }
  columns <- union(names(existing), names(updates))
  existing <- .mp_aul_align_columns(existing, columns)
  updates <- .mp_aul_align_columns(updates, columns)
  key_existing <- .mp_aul_record_key(existing)
  key_updates <- .mp_aul_record_key(updates)

  matched <- match(key_updates, key_existing)
  for (i in seq_along(matched)) {
    old <- matched[[i]]
    if (is.na(old)) {
      next
    }
    for (name in columns) {
      value <- updates[[name]][[i]]
      missing <- is.na(value) || (is.character(value) && !nzchar(value))
      if (missing) {
        updates[[name]][[i]] <- existing[[name]][[old]]
      }
    }
  }
  retained <- existing[!key_existing %in% key_updates, , drop = FALSE]
  out <- rbind(retained, updates)
  rownames(out) <- NULL
  out[order(.mp_aul_record_key(out)), , drop = FALSE]
}

mp_audit_aul_metadata <- function(mapping,
                                  delivery = NULL,
                                  sample_per_type = 2L) {
  items <- if (is.list(mapping) && is.data.frame(mapping$items)) mapping$items else mapping
  if (!is.data.frame(items)) {
    stop("mapping must be an AUL branch map or item data frame.", call. = FALSE)
  }
  normalized <- mp_normalize_aul_metadata(items, delivery = delivery, deduplicate = TRUE)
  keys <- .mp_aul_record_key(items)
  groups <- split(seq_len(nrow(items)), keys)
  duplicate_groups <- groups[vapply(groups, length, integer(1L)) > 1L]
  duplicates <- lapply(duplicate_groups, function(index) {
    x <- items[index, , drop = FALSE]
    data.frame(
      record_key = .mp_aul_record_key(x)[[1L]],
      record_id = .mp_aul_first_nonempty(.mp_aul_column(x, "record_id")),
      mms_id = .mp_aul_first_nonempty(.mp_aul_column(x, "mms_id")),
      title = .mp_aul_first_nonempty(.mp_aul_column(x, "title")),
      rows = nrow(x),
      collections = length(unique(.mp_aul_nonempty(.mp_aul_column(x, "collection_id")))),
      partitions = length(unique(.mp_aul_nonempty(paste(
        .mp_aul_column(x, "partition_type"),
        .mp_aul_column(x, "partition_start_year"),
        .mp_aul_column(x, "partition_title_prefix"),
        sep = ":"
      )))),
      collection_titles = .mp_aul_collapse(.mp_aul_column(x, "collection_title")),
      creation_dates = .mp_aul_collapse(.mp_aul_column(x, "creation_date")),
      stringsAsFactors = FALSE
    )
  })
  duplicates <- .mp_aul_rbind_or_empty(duplicates, .mp_aul_empty_duplicates())
  schema <- data.frame(
    field = names(items),
    class = vapply(items, function(x) paste(class(x), collapse = "/"), character(1L)),
    rows = nrow(items),
    non_missing = vapply(items, .mp_aul_nonmissing_count, integer(1L)),
    unique_non_missing = vapply(items, function(x) length(unique(.mp_aul_nonempty(x))), integer(1L)),
    example = vapply(items, function(x) .mp_aul_first_nonempty(.mp_aul_nonempty(x)), character(1L)),
    stringsAsFactors = FALSE
  )
  coverage <- if (is.list(mapping) && is.data.frame(mapping$collection_totals)) {
    mapping$collection_totals
  } else {
    data.frame()
  }
  digital_columns <- intersect(
    c(
      "record_id", "mms_id", "title", "resource_type", "collection_titles",
      "delivery_access_status", "delivery_candidate_url", "thumbnail_url",
      "full_record_url"
    ),
    names(normalized)
  )
  digital_candidates <- normalized[
    normalized$has_digital_claim %in% TRUE,
    digital_columns,
    drop = FALSE
  ]
  summary <- data.frame(
    metric = c(
      "source_rows",
      "unique_records",
      "duplicate_or_overlap_rows",
      "duplicate_record_groups",
      "digital_claims",
      "delivery_links_resolved",
      "metadata_fields"
    ),
    value = c(
      nrow(items),
      nrow(normalized),
      nrow(items) - nrow(normalized),
      nrow(duplicates),
      sum(normalized$has_digital_claim %in% TRUE),
      sum(normalized$delivery_access_status == "online_link_available", na.rm = TRUE),
      nrow(schema)
    ),
    stringsAsFactors = FALSE
  )

  list(
    summary = summary,
    normalized = normalized,
    coverage = coverage,
    duplicates = duplicates,
    schema = schema,
    representative_sample = mp_sample_aul_records(
      items,
      n_per_type = sample_per_type,
      digital_first = TRUE
    ),
    digital_candidates = digital_candidates
  )
}

mp_write_aul_metadata_audit <- function(audit,
                                        export_dir = .mp_default_export_dir(),
                                        stem = "aul_primo_metadata_audit",
                                        timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                        write_latest = TRUE) {
  required <- c(
    "summary", "normalized", "coverage", "duplicates", "schema",
    "representative_sample", "digital_candidates"
  )
  if (!is.list(audit) || !all(required %in% names(audit))) {
    stop("audit must be produced by mp_audit_aul_metadata().", call. = FALSE)
  }
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  saveRDS(audit, rds_path)
  csv_paths <- stats::setNames(
    file.path(export_dir, paste0(stem, "_", required, "_", timestamp, ".csv")),
    required
  )
  for (name in required) {
    .mp_write_csv(audit[[name]], csv_paths[[name]])
  }
  latest_rds <- NA_character_
  latest_csv_paths <- stats::setNames(rep(NA_character_, length(required)), required)
  if (isTRUE(write_latest)) {
    latest_rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    invisible(file.copy(rds_path, latest_rds, overwrite = TRUE))
    for (name in required) {
      latest_csv_paths[[name]] <- file.path(
        export_dir,
        paste0(stem, "_", name, "_latest.csv")
      )
      invisible(file.copy(csv_paths[[name]], latest_csv_paths[[name]], overwrite = TRUE))
    }
  }
  list(
    rds_path = rds_path,
    csv_paths = csv_paths,
    latest_rds = latest_rds,
    latest_csv_paths = latest_csv_paths
  )
}

.mp_aul_resolve_mms_id <- function(record_id = NULL, mms_id = NULL) {
  value <- .mp_aul_first_nonempty(mms_id, record_id)
  value <- .mp_aul_strip_alma_prefix(value)
  if (is.na(value) || !nzchar(value)) {
    stop("record_id or mms_id must be supplied.", call. = FALSE)
  }
  value
}

.mp_aul_strip_alma_prefix <- function(x) {
  x <- as.character(x)
  sub("^alma", "", x, ignore.case = TRUE)
}

.mp_aul_alma_base_url <- function(pnx_api_id) {
  value <- .mp_aul_first_nonempty(pnx_api_id)
  if (is.na(value) || !grepl("^https?://", value)) {
    return("https://na91.alma.exlibrisgroup.com")
  }
  sub("^(https?://[^/]+).*$", "\\1", value)
}

.mp_aul_delivery_links_for_doc <- function(doc) {
  delivery <- doc$delivery
  control <- doc$pnx$control
  display <- doc$pnx$display
  record_id <- .mp_aul_first_nonempty(
    .mp_aul_pnx_first(control, "recordid"),
    .mp_aul_pnx_first(control, "sourcerecordid")
  )
  mms_id <- .mp_aul_first_nonempty(
    .mp_aul_pnx_first(display, "mms"),
    .mp_aul_pnx_first(control, "sourcerecordid"),
    .mp_aul_strip_alma_prefix(record_id)
  )
  rows <- list()
  append_links <- function(objects, source, category = NA_character_) {
    objects <- .mp_aul_object_list(objects)
    for (object in objects) {
      object_category <- .mp_aul_first_nonempty(category, .mp_aul_chr(object$category))
      nested <- .mp_aul_object_list(object$links)
      if (length(nested)) {
        append_links(nested, source, object_category)
      }
      raw_link <- .mp_aul_first_nonempty(
        .mp_aul_chr(object$linkURL),
        .mp_aul_chr(object$url),
        .mp_aul_chr(object$serviceUrl),
        .mp_aul_chr(object$link)
      )
      if (is.na(raw_link)) {
        next
      }
      url <- if (!is.na(raw_link) && grepl("^https?://", raw_link)) raw_link else NA_character_
      link_type <- .mp_aul_first_nonempty(
        .mp_aul_chr(object$linkType),
        .mp_aul_chr(object$type)
      )
      delivery_source <- source %in% c(
        "electronicServices",
        "additionalElectronicServices",
        "quickAccessService"
      )
      online_type <- tolower(.mp_aul_first_nonempty(link_type, "")) %in% c(
        "fulltext", "full_text", "linktorsrc", "openurl", "online"
      )
      rows[[length(rows) + 1L]] <<- data.frame(
        provider_id = "aul_primo",
        record_id = record_id,
        mms_id = mms_id,
        source = source,
        category = object_category,
        link_type = link_type,
        display_text = .mp_aul_first_nonempty(
          .mp_aul_chr(object$displayText),
          .mp_aul_chr(object$getItTabText),
          .mp_aul_chr(object$serviceLabel),
          .mp_aul_chr(object$displayLabel)
        ),
        url = url,
        link_code = if (is.na(url)) raw_link else NA_character_,
        is_online = isTRUE(object$isLinktoOnline) ||
          (!is.na(url) && (delivery_source || online_type)),
        stringsAsFactors = FALSE
      )
    }
  }
  append_links(delivery$electronicServices, "electronicServices")
  append_links(delivery$additionalElectronicServices, "additionalElectronicServices")
  append_links(delivery$quickAccessService, "quickAccessService")
  append_links(delivery$link, "link")
  for (service in .mp_aul_object_list(delivery$GetIt1)) {
    append_links(service$links, "GetIt1", .mp_aul_chr(service$category))
  }
  .mp_aul_rbind_or_empty(rows, .mp_aul_empty_delivery_links())
}

.mp_aul_delivery_index <- function(delivery) {
  if (is.null(delivery) || !is.data.frame(delivery) || !nrow(delivery)) {
    return(NULL)
  }
  delivery
}

.mp_aul_match_delivery <- function(delivery, record_id, mms_id) {
  if (is.null(delivery)) {
    return(data.frame())
  }
  index <- which(
    (!is.na(delivery$record_id) & delivery$record_id == record_id) |
      (!is.na(delivery$mms_id) & delivery$mms_id == mms_id)
  )
  if (!length(index)) data.frame() else delivery[index[[1L]], , drop = FALSE]
}

.mp_aul_record_key <- function(x) {
  record <- .mp_aul_column(x, "record_id")
  mms <- .mp_aul_column(x, "mms_id")
  record <- as.character(record)
  mms <- as.character(mms)
  key <- ifelse(!is.na(record) & nzchar(record), record, mms)
  missing <- is.na(key) | !nzchar(key)
  key[missing] <- paste0("row:", which(missing))
  key
}

.mp_aul_best_metadata_row <- function(x) {
  fields <- intersect(
    c(
      "title", "creator", "contributor", "publisher", "creation_date",
      "language", "resource_type", "format", "genre", "subjects",
      "description", "notes", "oclc_id", "place"
    ),
    names(x)
  )
  score <- if (length(fields)) {
    present <- do.call(cbind, lapply(fields, function(name) {
      value <- as.character(x[[name]])
      !is.na(value) & nzchar(value)
    }))
    rowSums(matrix(present, nrow = nrow(x)))
  } else {
    rep(0L, nrow(x))
  }
  rank <- suppressWarnings(as.integer(.mp_aul_column(x, "result_rank", NA)))
  rank[is.na(rank)] <- .Machine$integer.max
  x[order(-score, rank)[[1L]], , drop = FALSE]
}

.mp_aul_best_metadata_indices <- function(x, keys) {
  fields <- intersect(
    c(
      "title", "creator", "contributor", "publisher", "creation_date",
      "language", "resource_type", "format", "genre", "subjects",
      "description", "notes", "oclc_id", "place"
    ),
    names(x)
  )
  score <- rep(0L, nrow(x))
  for (name in fields) {
    value <- as.character(x[[name]])
    score <- score + as.integer(!is.na(value) & nzchar(value))
  }
  rank <- suppressWarnings(as.integer(.mp_aul_column(x, "result_rank", NA)))
  rank[is.na(rank)] <- .Machine$integer.max
  ordered <- order(keys, -score, rank)
  ordered[!duplicated(keys[ordered])]
}

.mp_aul_delivery_url_vector <- function(mms_id,
                                        alma_base_url,
                                        inst = .mp_aul_default_inst()) {
  base <- sub("/+$", "", alma_base_url)
  generic <- grepl("//[a-z]{2}[0-9]+[.]alma[.]exlibrisgroup[.]com$", base)
  paste0(
    base,
    "/view/delivery/",
    ifelse(generic, paste0(inst, "/"), ""),
    mms_id
  )
}

.mp_aul_extract_year <- function(x) {
  value <- .mp_aul_first_nonempty(x)
  if (is.na(value)) {
    return(NA_integer_)
  }
  match <- regexpr("(1[0-9]{3}|20[0-9]{2})", value, perl = TRUE)
  if (match[[1L]] < 0L) NA_integer_ else as.integer(regmatches(value, match))
}

.mp_aul_column <- function(x, name, default = NA_character_) {
  if (!is.data.frame(x) || !name %in% names(x)) {
    return(rep(default, if (is.data.frame(x)) nrow(x) else 1L))
  }
  x[[name]]
}

.mp_aul_nonempty <- function(x) {
  x <- as.character(x)
  x[!is.na(x) & nzchar(x)]
}

.mp_aul_nonmissing_count <- function(x) {
  if (is.character(x)) {
    return(sum(!is.na(x) & nzchar(x)))
  }
  sum(!is.na(x))
}

.mp_aul_align_columns <- function(x, columns) {
  for (name in setdiff(columns, names(x))) {
    x[[name]] <- NA
  }
  x[, columns, drop = FALSE]
}

.mp_aul_empty_delivery <- function() {
  data.frame(
    provider_id = character(), record_id = character(), mms_id = character(),
    delivery_has_digital = logical(), delivery_categories = character(),
    service_modes = character(), availability = character(),
    availability_links = character(), physical_holding_count = integer(),
    electronic_service_count = integer(), online_link_count = integer(),
    availability_status = character(), library_code = character(),
    main_location = character(), sub_location = character(),
    call_number = character(), alma_base_url = character(),
    delivery_candidate_url = character(), thumbnail_candidate_url = character(),
    delivery_access_status = character(), stringsAsFactors = FALSE
  )
}

.mp_aul_empty_delivery_links <- function() {
  data.frame(
    provider_id = character(), record_id = character(), mms_id = character(),
    source = character(), category = character(), link_type = character(),
    display_text = character(),
    url = character(), link_code = character(), is_online = logical(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_empty_normalized <- function() {
  data.frame(
    provider_id = character(), record_id = character(), native_id = character(),
    mms_id = character(), title = character(), creator = character(),
    contributor = character(), publisher = character(), creation_date = character(),
    creation_year = integer(), language = character(), resource_type = character(),
    format = character(), genre = character(), subjects = character(),
    abstract = character(), notes = character(), oclc_id = character(),
    place = character(), collection_ids = character(), collection_titles = character(),
    collection_paths = character(), source_id = character(), source_system = character(),
    source_record_id = character(), has_digital_claim = logical(),
    delivery_access_status = character(), delivery_candidate_url = character(),
    thumbnail_url = character(), full_record_url = character(), pnx_api_id = character(),
    source_row_count = integer(), stringsAsFactors = FALSE
  )
}

.mp_aul_empty_duplicates <- function() {
  data.frame(
    record_key = character(), record_id = character(), mms_id = character(),
    title = character(), rows = integer(), collections = integer(),
    partitions = integer(), collection_titles = character(),
    creation_dates = character(), stringsAsFactors = FALSE
  )
}
