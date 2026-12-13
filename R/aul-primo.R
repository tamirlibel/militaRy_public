# Air University Library Primo collection helpers.

.mp_aul_default_base_url <- function() {
  mp_get_primo_provider_config("aul_primo", as_list = TRUE)$base_url
}

.mp_aul_default_vid <- function() {
  mp_get_primo_provider_config("aul_primo", as_list = TRUE)$vid
}

.mp_aul_default_inst <- function() {
  mp_get_primo_provider_config("aul_primo", as_list = TRUE)$inst
}

mp_configure_aul_cache <- function(cache_dir,
                                   use_cache = TRUE,
                                   refresh = FALSE) {
  if (length(cache_dir) != 1L || is.na(cache_dir) || !nzchar(cache_dir)) {
    stop("cache_dir must be a single non-empty path.", call. = FALSE)
  }
  cache_dir <- normalizePath(cache_dir, winslash = "/", mustWork = FALSE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(cache_dir)) {
    stop("Unable to create AUL raw cache directory: ", cache_dir, call. = FALSE)
  }

  previous <- options(
    militaRy.aul_cache_dir = cache_dir,
    militaRy.aul_use_cache = isTRUE(use_cache),
    militaRy.aul_refresh_cache = isTRUE(refresh)
  )
  invisible(previous)
}

mp_aul_raw_cache_index <- function(cache_dir = getOption("militaRy.aul_cache_dir")) {
  if (is.null(cache_dir) || length(cache_dir) != 1L || is.na(cache_dir) || !nzchar(cache_dir)) {
    return(.mp_aul_empty_cache_index())
  }
  if (!dir.exists(cache_dir)) {
    return(.mp_aul_empty_cache_index())
  }

  paths <- list.files(
    cache_dir,
    pattern = "[.]meta[.]rds$",
    full.names = TRUE,
    recursive = TRUE
  )
  rows <- lapply(paths, function(path) {
    tryCatch(readRDS(path), error = function(e) NULL)
  })
  out <- .mp_aul_rbind_or_empty(rows, .mp_aul_empty_cache_index())
  if (nrow(out)) {
    out$cache_exists <- file.exists(out$cache_path)
    out <- out[order(out$fetched_at_utc, out$url), , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}

mp_parse_aul_collection_discovery_url <- function(url) {
  if (length(url) != 1L || is.na(url) || !nzchar(url)) {
    stop("url must be a single non-empty string.", call. = FALSE)
  }

  query <- .mp_aul_parse_query(url)
  collection_id <- query[["collectionId"]]
  if (is.null(collection_id) || !nzchar(collection_id)) {
    stop("url has no collectionId query parameter.", call. = FALSE)
  }

  data.frame(
    base_url = sub("^(https?://[^/]+).*$", "\\1", url),
    path = sub("^[^/]+//[^/]+([^?]*).*$", "\\1", url),
    vid = .mp_aul_first_nonempty(query[["vid"]], .mp_aul_default_vid()),
    collection_id = collection_id,
    lang = .mp_aul_first_nonempty(query[["lang"]], "en"),
    stringsAsFactors = FALSE
  )
}

mp_aul_collection_discovery_url <- function(collection_id,
                                            base_url = .mp_aul_default_base_url(),
                                            vid = .mp_aul_default_vid(),
                                            lang = "en") {
  params <- c(
    vid = vid,
    collectionId = collection_id,
    lang = lang
  )
  paste0(
    sub("/+$", "", base_url),
    "/discovery/collectionDiscovery?",
    .mp_aul_query_string(params)
  )
}

mp_aul_collection_tree_url <- function(base_url = .mp_aul_default_base_url(),
                                       vid = .mp_aul_default_vid(),
                                       inst = .mp_aul_default_inst(),
                                       lang = "en",
                                       user_inst = inst,
                                       use_cache = TRUE) {
  params <- c(
    inst = inst,
    vid = vid,
    name = "get_collections",
    lang = lang,
    userInst = user_inst,
    ilsgEntityParams = paste0(
      "primo_user_institution,", user_inst,
      ";ils_user_institution,", inst
    ),
    useCache = if (isTRUE(use_cache)) "true" else "false"
  )

  paste0(
    sub("/+$", "", base_url),
    "/primaws/rest/priv/myaccount/collection?",
    .mp_aul_query_string(params)
  )
}

mp_aul_pnxs_url <- function(collection_id,
                            offset = 0L,
                            limit = 50L,
                            base_url = .mp_aul_default_base_url(),
                            vid = .mp_aul_default_vid(),
                            inst = .mp_aul_default_inst(),
                            lang = "en",
                            scope = "browse_search",
                            tab = "default_tab",
                            sort = "rank",
                            rta_links = TRUE,
                            skip_delivery = TRUE,
                            is_cd_search = TRUE,
                            q_include = NULL,
                            query = NULL) {
  query <- .mp_aul_first_nonempty(
    query,
    paste("cdparentid", "exact", collection_id, sep = ",")
  )
  params <- c(
    offset = as.integer(offset),
    inst = inst,
    limit = as.integer(limit),
    vid = vid,
    scope = scope,
    tab = tab,
    q = query,
    lang = lang,
    sort = sort,
    rtaLinks = if (isTRUE(rta_links)) "true" else "false",
    skipDelivery = if (isTRUE(skip_delivery)) "Y" else "N",
    isCDSearch = if (isTRUE(is_cd_search)) "true" else "false"
  )
  q_include <- .mp_aul_first_nonempty(q_include)
  if (!is.na(q_include) && nzchar(q_include)) {
    params <- c(params, qInclude = q_include)
  }

  paste0(
    sub("/+$", "", base_url),
    "/primaws/rest/pub/pnxs?",
    .mp_aul_query_string(params)
  )
}

mp_aul_record_discovery_url <- function(record_id,
                                        context = "L",
                                        base_url = .mp_aul_default_base_url(),
                                        vid = .mp_aul_default_vid(),
                                        lang = "en",
                                        search_scope = "browse_search",
                                        tab = "default_tab") {
  params <- c(
    docid = record_id,
    context = context,
    vid = vid,
    lang = lang,
    search_scope = search_scope,
    tab = tab
  )
  paste0(
    sub("/+$", "", base_url),
    "/discovery/fulldisplay?",
    .mp_aul_query_string(params)
  )
}

mp_fetch_aul_collection_tree <- function(base_url = .mp_aul_default_base_url(),
                                         vid = .mp_aul_default_vid(),
                                         inst = .mp_aul_default_inst(),
                                         lang = "en",
                                         user_inst = inst,
                                         use_cache = TRUE,
                                         timeout = 120) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("The jsonlite package is required to fetch AUL Primo collections.", call. = FALSE)
  }

  url <- mp_aul_collection_tree_url(
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    user_inst = user_inst,
    use_cache = use_cache
  )

  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = max(timeout, old_timeout))

  .mp_aul_fetch_json_url(url, timeout = timeout)
}

mp_fetch_aul_pnxs_page <- function(collection_id,
                                   offset = 0L,
                                   limit = 50L,
                                   base_url = .mp_aul_default_base_url(),
                                   vid = .mp_aul_default_vid(),
                                   inst = .mp_aul_default_inst(),
                                   lang = "en",
                                   scope = "browse_search",
                                   tab = "default_tab",
                                   q_include = NULL,
                                   query = NULL,
                                   timeout = 120) {
  url <- mp_aul_pnxs_url(
    collection_id = collection_id,
    offset = offset,
    limit = limit,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    scope = scope,
    tab = tab,
    q_include = q_include,
    query = query
  )

  .mp_aul_fetch_json_url(url, timeout = timeout)
}

mp_count_aul_collection_items <- function(collection_id,
                                          base_url = .mp_aul_default_base_url(),
                                          vid = .mp_aul_default_vid(),
                                          inst = .mp_aul_default_inst(),
                                          lang = "en",
                                          scope = "browse_search",
                                          tab = "default_tab",
                                          q_include = NULL,
                                          query = NULL,
                                          timeout = 120) {
  page <- mp_fetch_aul_pnxs_page(
    collection_id = collection_id,
    offset = 0L,
    limit = 1L,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    scope = scope,
    tab = tab,
    q_include = q_include,
    query = query,
    timeout = timeout
  )
  suppressWarnings(as.integer(.mp_aul_chr(page$info$total)))
}

mp_fetch_aul_collection_items <- function(collection_id,
                                          page_size = 50L,
                                          max_pages = Inf,
                                          base_url = .mp_aul_default_base_url(),
                                          vid = .mp_aul_default_vid(),
                                          inst = .mp_aul_default_inst(),
                                          lang = "en",
                                          scope = "browse_search",
                                          tab = "default_tab",
                                          q_include = NULL,
                                          query = NULL,
                                          timeout = 120,
                                          sleep = 0,
                                          verbose = FALSE) {
  page_size <- as.integer(page_size)
  if (is.na(page_size) || page_size < 1L) {
    stop("page_size must be a positive integer.", call. = FALSE)
  }

  offset <- 0L
  page_index <- 0L
  total <- NA_integer_
  records <- list()
  facets <- NULL
  field_inventory <- NULL
  pages <- list()

  repeat {
    page_index <- page_index + 1L
    page <- mp_fetch_aul_pnxs_page(
      collection_id = collection_id,
      offset = offset,
      limit = page_size,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      scope = scope,
      tab = tab,
      q_include = q_include,
      query = query,
      timeout = timeout
    )
    docs <- .mp_aul_object_list(page$docs)
    page_total <- suppressWarnings(as.integer(.mp_aul_chr(page$info$total)))
    if (!is.na(page_total)) {
      total <- page_total
    }

    records[[length(records) + 1L]] <- mp_flatten_aul_pnxs_docs(
      page,
      collection_id = collection_id,
      base_url = base_url,
      vid = vid,
      lang = lang,
      offset = offset
    )
    if (is.null(facets)) {
      facets <- mp_flatten_aul_pnxs_facets(page, collection_id = collection_id)
    }
    if (is.null(field_inventory)) {
      field_inventory <- mp_inventory_aul_pnxs_fields(page, collection_id = collection_id)
    }

    pages[[length(pages) + 1L]] <- data.frame(
      collection_id = collection_id,
      page = page_index,
      offset = offset,
      limit = page_size,
      total = total,
      docs = length(docs),
      first = suppressWarnings(as.integer(.mp_aul_chr(page$info$first))),
      last = suppressWarnings(as.integer(.mp_aul_chr(page$info$last))),
      cache_status = .mp_aul_attr_chr(page, "aul_cache_status"),
      cache_path = .mp_aul_attr_chr(page, "aul_cache_path"),
      request_url = .mp_aul_attr_chr(page, "aul_url"),
      stringsAsFactors = FALSE
    )

    fetched <- sum(vapply(records, nrow, integer(1L)))
    if (!length(docs) || (!is.na(total) && fetched >= total) || page_index >= max_pages) {
      break
    }
    offset <- offset + length(docs)
    if (sleep > 0) {
      Sys.sleep(sleep)
    }
  }

  list(
    collection_id = collection_id,
    total = total,
    records = do.call(rbind, records),
    facets = facets,
    field_inventory = field_inventory,
    pages = do.call(rbind, pages),
    partitions = .mp_aul_empty_partitions(),
    status = "ok"
  )
}

mp_plan_aul_date_partitions <- function(collection_id,
                                        year_min = 0L,
                                        year_max = as.integer(format(Sys.Date(), "%Y")),
                                        max_results = 250L,
                                        base_url = .mp_aul_default_base_url(),
                                        vid = .mp_aul_default_vid(),
                                        inst = .mp_aul_default_inst(),
                                        lang = "en",
                                        timeout = 120,
                                        sleep = 0,
                                        verbose = FALSE) {
  year_min <- as.integer(year_min)
  year_max <- as.integer(year_max)
  max_results <- as.integer(max_results)
  if (is.na(year_min) || is.na(year_max) || year_min > year_max) {
    stop("year_min and year_max must define a valid range.", call. = FALSE)
  }

  plan_range <- function(start_year, end_year, depth) {
    q_include <- .mp_aul_date_range_filter(start_year, end_year)
    total <- mp_count_aul_collection_items(
      collection_id = collection_id,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      q_include = q_include,
      timeout = timeout
    )
    if (isTRUE(verbose)) {
      message(sprintf(
        "    plan %04d-%04d total=%s",
        start_year,
        end_year,
        total
      ))
    }
    if (sleep > 0) {
      Sys.sleep(sleep)
    }
    if (is.na(total) || total == 0L) {
      return(.mp_aul_empty_partitions())
    }
    if (total <= max_results || start_year >= end_year) {
      status <- if (total <= max_results) "ok" else "over_limit"
      return(data.frame(
        collection_id = collection_id,
        partition_type = "facet_searchcreationdate_range",
        start_year = start_year,
        end_year = end_year,
        q_include = q_include,
        query = NA_character_,
        title_prefix = NA_character_,
        partition_max_pages = NA_integer_,
        total_reported = total,
        depth = depth,
        status = status,
        stringsAsFactors = FALSE
      ))
    }

    midpoint <- floor((start_year + end_year) / 2L)
    rbind(
      plan_range(start_year, midpoint, depth + 1L),
      plan_range(midpoint + 1L, end_year, depth + 1L)
    )
  }

  out <- plan_range(year_min, year_max, 0L)
  rownames(out) <- NULL
  out
}

mp_plan_aul_title_prefix_partitions <- function(collection_id,
                                                q_include,
                                                start_year = NA_integer_,
                                                end_year = start_year,
                                                prefixes = c(letters, as.character(0:9)),
                                                max_results = 250L,
                                                base_url = .mp_aul_default_base_url(),
                                                vid = .mp_aul_default_vid(),
                                                inst = .mp_aul_default_inst(),
                                                lang = "en",
                                                timeout = 120,
                                                sleep = 0,
                                                verbose = FALSE) {
  rows <- list()
  for (prefix in prefixes) {
    query <- .mp_aul_title_prefix_query(collection_id, prefix)
    total <- mp_count_aul_collection_items(
      collection_id = collection_id,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      q_include = q_include,
      query = query,
      timeout = timeout
    )
    if (isTRUE(verbose)) {
      message(sprintf("      title prefix %s total=%s", prefix, total))
    }
    if (sleep > 0) {
      Sys.sleep(sleep)
    }
    if (is.na(total) || total == 0L) {
      next
    }
    rows[[length(rows) + 1L]] <- data.frame(
      collection_id = collection_id,
      partition_type = "title_begins_with",
      start_year = as.integer(start_year),
      end_year = as.integer(end_year),
      q_include = q_include,
      query = query,
      title_prefix = prefix,
      partition_max_pages = NA_integer_,
      total_reported = as.integer(total),
      depth = NA_integer_,
      status = if (total <= max_results) "ok" else "over_limit",
      stringsAsFactors = FALSE
    )
  }

  .mp_aul_rbind_or_empty(rows, .mp_aul_empty_partitions())
}

mp_fetch_aul_collection_items_partitioned <- function(collection_id,
                                                      page_size = 50L,
                                                      max_pages = Inf,
                                                      max_results_per_partition = 250L,
                                                      year_min = 0L,
                                                      year_max = as.integer(format(Sys.Date(), "%Y")),
                                                      base_url = .mp_aul_default_base_url(),
                                                      vid = .mp_aul_default_vid(),
                                                      inst = .mp_aul_default_inst(),
                                                      lang = "en",
                                                      timeout = 120,
                                                      sleep = 0,
                                                      verbose = FALSE) {
  total <- mp_count_aul_collection_items(
    collection_id = collection_id,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    timeout = timeout
  )
  if (isTRUE(verbose)) {
    message(sprintf("  unfiltered total=%s", total))
  }
  if (is.na(total) || total <= max_results_per_partition) {
    result <- mp_fetch_aul_collection_items(
      collection_id = collection_id,
      page_size = page_size,
      max_pages = max_pages,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      timeout = timeout,
      sleep = sleep,
      verbose = verbose
    )
    result$total <- total
    result$partitions <- data.frame(
      collection_id = collection_id,
      partition_type = "unfiltered",
      start_year = NA_integer_,
      end_year = NA_integer_,
      q_include = NA_character_,
      query = NA_character_,
      title_prefix = NA_character_,
      partition_max_pages = NA_integer_,
      total_reported = total,
      depth = 0L,
      status = "ok",
      stringsAsFactors = FALSE
    )
    result$records <- .mp_aul_add_partition_context(result$records, result$partitions)
    result$facets <- .mp_aul_add_partition_context(result$facets, result$partitions)
    result$pages <- .mp_aul_add_partition_context(result$pages, result$partitions)
    result$field_inventory <- .mp_aul_add_partition_context(result$field_inventory, result$partitions)
    metrics <- .mp_aul_record_id_metrics(result$records, total)
    result$unique_records <- metrics$unique_records
    result$blank_record_ids <- metrics$blank_record_ids
    result$duplicate_or_overlap_rows <- metrics$duplicate_or_overlap_rows
    result$record_id_gap <- metrics$record_id_gap
    result$status <- if (metrics$unique_records >= total) "ok" else "partial"
    return(result)
  }

  partitions <- mp_plan_aul_date_partitions(
    collection_id = collection_id,
    year_min = year_min,
    year_max = year_max,
    max_results = max_results_per_partition,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    timeout = timeout,
    sleep = sleep,
    verbose = verbose
  )
  over_limit <- partitions[
    partitions$status == "over_limit" &
      !is.na(partitions$start_year) &
      partitions$start_year == partitions$end_year,
    ,
    drop = FALSE
  ]
  if (nrow(over_limit)) {
    split_parts <- list()
    unresolved <- list()
    for (i in seq_len(nrow(over_limit))) {
      part <- over_limit[i, , drop = FALSE]
      if (isTRUE(verbose)) {
        message(sprintf(
          "    splitting over-limit year %s (%s records) by title prefix",
          part$start_year[[1L]],
          part$total_reported[[1L]]
        ))
      }
      sample_part <- part
      sample_part$partition_type <- "over_limit_capped_sample"
      sample_part$query <- NA_character_
      sample_part$title_prefix <- NA_character_
      sample_part$partition_max_pages <- max(1L, floor(max_results_per_partition / page_size))
      sample_part$status <- "ok"
      split_parts[[length(split_parts) + 1L]] <- sample_part
      child <- mp_plan_aul_title_prefix_partitions(
        collection_id = collection_id,
        q_include = part$q_include[[1L]],
        start_year = part$start_year[[1L]],
        end_year = part$end_year[[1L]],
        max_results = max_results_per_partition,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout,
        sleep = sleep,
        verbose = verbose
      )
      if (nrow(child) && all(child$status == "ok")) {
        split_parts[[length(split_parts) + 1L]] <- child
      } else {
        unresolved[[length(unresolved) + 1L]] <- part
        if (nrow(child)) {
          split_parts[[length(split_parts) + 1L]] <- child
        }
      }
    }
    partitions <- .mp_aul_rbind_or_empty(
      c(
        list(partitions[partitions$status != "over_limit", , drop = FALSE]),
        split_parts,
        unresolved
      ),
      .mp_aul_empty_partitions()
    )
  }
  fetchable <- partitions[partitions$status == "ok", , drop = FALSE]
  if (isTRUE(verbose)) {
    message(sprintf(
      "  planned partitions=%s fetchable=%s over_limit=%s reported_in_partitions=%s",
      nrow(partitions),
      nrow(fetchable),
      sum(partitions$status != "ok"),
      sum(partitions$total_reported, na.rm = TRUE)
    ))
  }
  records <- list()
  facets <- list()
  pages <- list()
  fields <- list()

  for (i in seq_len(nrow(fetchable))) {
    part <- fetchable[i, , drop = FALSE]
    if (isTRUE(verbose)) {
      message(sprintf(
        "    partition %s/%s years=%04d-%04d reported=%s",
        i,
        nrow(fetchable),
        part$start_year[[1L]],
        part$end_year[[1L]],
        part$total_reported[[1L]]
      ))
    }
    result <- mp_fetch_aul_collection_items(
      collection_id = collection_id,
      page_size = page_size,
      max_pages = .mp_aul_partition_max_pages(part, max_pages),
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      q_include = part$q_include[[1L]],
      query = .mp_aul_partition_query(collection_id, part),
      timeout = timeout,
      sleep = sleep,
      verbose = verbose
    )
    records[[length(records) + 1L]] <- .mp_aul_add_partition_context(result$records, part)
    facets[[length(facets) + 1L]] <- .mp_aul_add_partition_context(result$facets, part)
    pages[[length(pages) + 1L]] <- .mp_aul_add_partition_context(result$pages, part)
    fields[[length(fields) + 1L]] <- .mp_aul_add_partition_context(result$field_inventory, part)
    if (sleep > 0) {
      Sys.sleep(sleep)
    }
  }

  records_out <- .mp_aul_rbind_or_empty(records, .mp_aul_add_partition_context(
    .mp_aul_empty_item_records(),
    partitions[0, , drop = FALSE]
  ))
  metrics <- .mp_aul_record_id_metrics(records_out, total)
  status <- if (any(partitions$status == "over_limit") || metrics$unique_records < total) {
    "partial"
  } else {
    "ok"
  }

  list(
    collection_id = collection_id,
    total = total,
    unique_records = metrics$unique_records,
    blank_record_ids = metrics$blank_record_ids,
    duplicate_or_overlap_rows = metrics$duplicate_or_overlap_rows,
    record_id_gap = metrics$record_id_gap,
    records = records_out,
    facets = .mp_aul_rbind_or_empty(facets, .mp_aul_add_partition_context(
      .mp_aul_empty_facets(),
      partitions[0, , drop = FALSE]
    )),
    field_inventory = .mp_aul_rbind_or_empty(fields, .mp_aul_add_partition_context(
      .mp_aul_empty_field_inventory(),
      partitions[0, , drop = FALSE]
    )),
    pages = .mp_aul_rbind_or_empty(pages, .mp_aul_add_partition_context(
      .mp_aul_empty_pages(),
      partitions[0, , drop = FALSE]
    )),
    partitions = partitions,
    status = status
  )
}

mp_flatten_aul_collections <- function(tree,
                                       provider_id = "aul_primo",
                                       base_url = .mp_aul_default_base_url(),
                                       fetched_at = Sys.time()) {
  roots <- .mp_aul_root_collections(tree)
  if (!length(roots)) {
    stop("No AUL collection nodes found in tree.", call. = FALSE)
  }

  fetched_at_utc <- format(
    as.POSIXct(fetched_at, tz = "UTC"),
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  )
  rows <- list()

  walk <- function(node, parent_id, parent_path, depth, sibling_order) {
    id <- .mp_aul_chr(node$pid$value)
    title <- .mp_aul_chr(node$title)
    name <- .mp_aul_chr(node$name)
    label <- .mp_aul_first_nonempty(title, name, id)
    path <- if (nzchar(parent_path)) paste(parent_path, label, sep = " > ") else label
    children <- .mp_aul_children(node)
    items_flag <- toupper(.mp_aul_chr(node$items))

    rows[[length(rows) + 1L]] <<- data.frame(
      provider_id = provider_id,
      collection_id = id,
      collection_mms_id = .mp_aul_chr(node$mms_id),
      parent_collection_id = parent_id,
      collection_depth = depth,
      sibling_order = sibling_order,
      collection_path = path,
      collection_title = title,
      collection_name = name,
      collection_description = .mp_aul_chr(node$description),
      has_items = identical(items_flag, "Y"),
      raw_items_flag = .mp_aul_chr(node$items),
      direct_child_count = length(children),
      library_code = .mp_aul_chr(node$library$value),
      library_name = .mp_aul_chr(node$library$desc),
      thumbnail_url = .mp_aul_absolute_url(.mp_aul_chr(node$thumbnail), base_url),
      item_image_url = .mp_aul_item_image_url(node$item_images, base_url),
      alma_collection_url = .mp_aul_chr(node$pid$link),
      sort_by = .mp_aul_chr(node$sort_by),
      exhibition_name = .mp_aul_chr(node$exhibition_name),
      exhibition_url = .mp_aul_chr(node$exhibition_url),
      fetched_at_utc = fetched_at_utc,
      stringsAsFactors = FALSE
    )

    for (i in seq_along(children)) {
      walk(children[[i]], id, path, depth + 1L, i)
    }
  }

  for (i in seq_along(roots)) {
    walk(roots[[i]], NA_character_, "", 0L, i)
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

mp_aul_collection_branch <- function(collections,
                                     collection_id,
                                     include_self = TRUE) {
  if (!all(c("collection_id", "parent_collection_id") %in% names(collections))) {
    stop("collections must include collection_id and parent_collection_id.", call. = FALSE)
  }
  if (!collection_id %in% collections$collection_id) {
    stop("collection_id not found in collections: ", collection_id, call. = FALSE)
  }

  ids <- collection_id
  repeat {
    next_ids <- unique(collections$collection_id[collections$parent_collection_id %in% ids])
    next_ids <- next_ids[!is.na(next_ids) & !next_ids %in% ids]
    if (!length(next_ids)) {
      break
    }
    ids <- c(ids, next_ids)
  }

  keep <- collections$collection_id %in% ids
  if (!isTRUE(include_self)) {
    keep <- keep & collections$collection_id != collection_id
  }
  out <- collections[keep, , drop = FALSE]
  out[order(out$collection_depth, out$collection_path), , drop = FALSE]
}

mp_flatten_aul_pnxs_docs <- function(page,
                                     collection_id,
                                     base_url = .mp_aul_default_base_url(),
                                     vid = .mp_aul_default_vid(),
                                     lang = "en",
                                     offset = 0L) {
  docs <- .mp_aul_object_list(page$docs)
  if (!length(docs)) {
    return(.mp_aul_empty_item_records())
  }

  rows <- vector("list", length(docs))
  for (i in seq_along(docs)) {
    doc <- docs[[i]]
    pnx <- doc$pnx
    display <- pnx$display
    control <- pnx$control
    addata <- pnx$addata
    sort <- pnx$sort
    thumb <- doc$thumbnailForCD

    record_id <- .mp_aul_first_nonempty(
      .mp_aul_pnx_first(control, "recordid"),
      .mp_aul_pnx_first(control, "sourcerecordid")
    )
    context <- .mp_aul_chr(doc$context)

    rows[[i]] <- data.frame(
      provider_id = "aul_primo",
      collection_id = collection_id,
      result_rank = as.integer(offset) + i,
      context = context,
      adaptor = .mp_aul_chr(doc$adaptor),
      pnx_api_id = .mp_aul_chr(doc[["@id"]]),
      record_id = record_id,
      mms_id = .mp_aul_first_nonempty(
        .mp_aul_pnx_first(display, "mms"),
        .mp_aul_pnx_first(control, "sourcerecordid")
      ),
      source_record_id = .mp_aul_collapse(.mp_aul_pnx_values(control, "sourcerecordid")),
      source_id = .mp_aul_collapse(.mp_aul_pnx_values(control, "sourceid")),
      source_system = .mp_aul_collapse(.mp_aul_pnx_values(control, "sourcesystem")),
      title = .mp_aul_pnx_first(display, "title"),
      creator = .mp_aul_collapse(.mp_aul_pnx_values(display, "creator")),
      contributor = .mp_aul_collapse(.mp_aul_pnx_values(display, "contributor")),
      publisher = .mp_aul_collapse(.mp_aul_pnx_values(display, "publisher")),
      creation_date = .mp_aul_pnx_first(display, "creationdate"),
      sort_creation_date = .mp_aul_pnx_first(sort, "creationdate"),
      language = .mp_aul_collapse(.mp_aul_pnx_values(display, "language")),
      resource_type = .mp_aul_collapse(.mp_aul_pnx_values(display, "type")),
      format = .mp_aul_collapse(.mp_aul_pnx_values(display, "format")),
      genre = .mp_aul_collapse(.mp_aul_pnx_values(display, "genre")),
      subjects = .mp_aul_collapse(.mp_aul_pnx_values(display, "subject")),
      description = .mp_aul_collapse(.mp_aul_pnx_values(display, "description")),
      notes = .mp_aul_collapse(.mp_aul_pnx_values(addata, "notes")),
      oclc_id = .mp_aul_collapse(.mp_aul_pnx_values(addata, "oclcid")),
      place = .mp_aul_collapse(.mp_aul_pnx_values(display, "place")),
      has_digital = isTRUE(thumb$hasD),
      thumbnail_url = .mp_aul_thumbnail_link(thumb, base_url = base_url),
      full_display_url = if (!is.na(record_id) && nzchar(record_id)) {
        mp_aul_record_discovery_url(
          record_id,
          context = .mp_aul_first_nonempty(context, "L"),
          base_url = base_url,
          vid = vid,
          lang = lang
        )
      } else {
        NA_character_
      },
      stringsAsFactors = FALSE
    )
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

mp_flatten_aul_pnxs_facets <- function(page, collection_id) {
  facets <- .mp_aul_object_list(page$facets)
  if (!length(facets)) {
    return(data.frame(
      collection_id = character(),
      facet_name = character(),
      facet_value = character(),
      count = integer(),
      stringsAsFactors = FALSE
    ))
  }

  rows <- list()
  for (facet in facets) {
    values <- .mp_aul_object_list(facet$values)
    for (value in values) {
      rows[[length(rows) + 1L]] <- data.frame(
        collection_id = collection_id,
        facet_name = .mp_aul_chr(facet$name),
        facet_value = .mp_aul_chr(value$value),
        count = suppressWarnings(as.integer(.mp_aul_chr(value$count))),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) {
    return(data.frame(
      collection_id = character(),
      facet_name = character(),
      facet_value = character(),
      count = integer(),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

mp_inventory_aul_pnxs_fields <- function(page, collection_id) {
  docs <- .mp_aul_object_list(page$docs)
  if (!length(docs)) {
    return(data.frame(
      collection_id = character(),
      field_path = character(),
      n_docs = integer(),
      stringsAsFactors = FALSE
    ))
  }

  doc_paths <- lapply(docs, function(doc) unique(.mp_aul_leaf_paths(doc)))
  paths <- sort(unique(unlist(doc_paths, use.names = FALSE)))
  counts <- vapply(paths, function(path) {
    sum(vapply(doc_paths, function(x) path %in% x, logical(1L)))
  }, integer(1L))

  data.frame(
    collection_id = collection_id,
    field_path = paths,
    n_docs = as.integer(counts),
    stringsAsFactors = FALSE
  )
}

mp_map_aul_collection_page <- function(collection_url,
                                       collection_tree = NULL,
                                       collection_map = NULL,
                                       fetch_items = TRUE,
                                       page_size = 50L,
                                       max_pages = Inf,
                                       base_url = NULL,
                                       vid = NULL,
                                       inst = .mp_aul_default_inst(),
                                       lang = NULL,
                                       timeout = 120,
                                       sleep = 0) {
  parsed <- mp_parse_aul_collection_discovery_url(collection_url)
  base_url <- .mp_aul_first_nonempty(base_url, parsed$base_url)
  vid <- .mp_aul_first_nonempty(vid, parsed$vid)
  lang <- .mp_aul_first_nonempty(lang, parsed$lang)
  collection_id <- parsed$collection_id

  if (is.null(collection_map)) {
    if (is.null(collection_tree)) {
      collection_tree <- mp_fetch_aul_collection_tree(
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout
      )
    }
    collection_map <- mp_flatten_aul_collections(
      collection_tree,
      provider_id = "aul_primo",
      base_url = base_url
    )
  }

  target <- collection_map[collection_map$collection_id == collection_id, , drop = FALSE]
  if (nrow(target) != 1L) {
    stop("Expected exactly one target collection row; found ", nrow(target), ".", call. = FALSE)
  }

  branch <- mp_aul_collection_branch(collection_map, collection_id = collection_id)
  direct_child_matches <- !is.na(collection_map$parent_collection_id) &
    collection_map$parent_collection_id == collection_id
  direct_children <- collection_map[
    direct_child_matches,
    ,
    drop = FALSE
  ]
  item_result <- if (isTRUE(fetch_items)) {
    mp_fetch_aul_collection_items(
      collection_id = collection_id,
      page_size = page_size,
      max_pages = max_pages,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      timeout = timeout,
      sleep = sleep
    )
  } else {
    list(
      collection_id = collection_id,
      total = NA_integer_,
      records = .mp_aul_empty_item_records(),
      facets = data.frame(
        collection_id = character(),
        facet_name = character(),
        facet_value = character(),
        count = integer(),
        stringsAsFactors = FALSE
      ),
      field_inventory = data.frame(
        collection_id = character(),
        field_path = character(),
        n_docs = integer(),
        stringsAsFactors = FALSE
      ),
      pages = data.frame(
        collection_id = character(),
        page = integer(),
        offset = integer(),
        limit = integer(),
        total = integer(),
        docs = integer(),
        first = integer(),
        last = integer(),
        stringsAsFactors = FALSE
      )
    )
  }

  endpoints <- .mp_aul_collection_page_endpoints(
    collection_id = collection_id,
    base_url = base_url,
    vid = vid,
    inst = inst,
    lang = lang,
    collection_url = collection_url,
    direct_children = direct_children
  )
  summary <- .mp_aul_collection_page_summary(
    collection_id = collection_id,
    target = target,
    branch = branch,
    direct_children = direct_children,
    items = item_result,
    endpoints = endpoints
  )

  list(
    target_url = collection_url,
    parsed_url = parsed,
    target_collection = target,
    collection_branch = branch,
    direct_children = direct_children,
    endpoints = endpoints,
    direct_items = item_result$records,
    direct_item_facets = item_result$facets,
    direct_item_pages = item_result$pages,
    direct_item_field_inventory = item_result$field_inventory,
    summary = summary
  )
}

mp_map_aul_collection_branch_items <- function(collection_url = NULL,
                                               collection_page_map = NULL,
                                               collection_map = NULL,
                                               collection_id = NULL,
                                               item_bearing_only = TRUE,
                                               page_size = 50L,
                                               max_pages = 1L,
                                               base_url = NULL,
                                               vid = NULL,
                                               inst = .mp_aul_default_inst(),
                                               lang = NULL,
                                               timeout = 120,
                                               sleep = 0,
                                               continue_on_error = TRUE,
                                               verbose = FALSE,
                                               fetcher = mp_fetch_aul_collection_items) {
  if (is.null(collection_page_map)) {
    if (is.null(collection_url) && is.null(collection_id)) {
      stop("collection_url, collection_id, or collection_page_map must be supplied.", call. = FALSE)
    }
    if (!is.null(collection_url)) {
      collection_page_map <- mp_map_aul_collection_page(
        collection_url,
        collection_map = collection_map,
        fetch_items = FALSE,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout
      )
    } else {
      base_url <- .mp_aul_first_nonempty(base_url, .mp_aul_default_base_url())
      vid <- .mp_aul_first_nonempty(vid, .mp_aul_default_vid())
      lang <- .mp_aul_first_nonempty(lang, "en")
      collection_url <- mp_aul_collection_discovery_url(
        collection_id,
        base_url = base_url,
        vid = vid,
        lang = lang
      )
      collection_page_map <- mp_map_aul_collection_page(
        collection_url,
        collection_map = collection_map,
        fetch_items = FALSE,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout
      )
    }
  }

  parsed <- collection_page_map$parsed_url
  root_collection_id <- .mp_aul_first_nonempty(collection_id, parsed$collection_id)
  base_url <- .mp_aul_first_nonempty(base_url, parsed$base_url, .mp_aul_default_base_url())
  vid <- .mp_aul_first_nonempty(vid, parsed$vid, .mp_aul_default_vid())
  lang <- .mp_aul_first_nonempty(lang, parsed$lang, "en")

  branch <- collection_page_map$collection_branch
  if (!nrow(branch)) {
    stop("collection_page_map has no collection_branch rows.", call. = FALSE)
  }
  branch_fetch <- branch
  if (isTRUE(item_bearing_only) && "has_items" %in% names(branch_fetch)) {
    branch_fetch <- branch_fetch[branch_fetch$has_items %in% TRUE, , drop = FALSE]
  }

  totals <- list()
  records <- list()
  facets <- list()
  pages <- list()
  field_inventory <- list()
  partitions <- list()

  for (i in seq_len(nrow(branch_fetch))) {
    coll <- branch_fetch[i, , drop = FALSE]
    coll_id <- coll$collection_id[[1L]]
    if (isTRUE(verbose)) {
      message(sprintf(
        "[%s/%s] Fetching %s (%s)",
        i,
        nrow(branch_fetch),
        coll_id,
        .mp_aul_row_value(coll, "collection_title")
      ))
    }
    result <- tryCatch(
      fetcher(
        collection_id = coll_id,
        page_size = page_size,
        max_pages = max_pages,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout,
        sleep = sleep,
        verbose = verbose
      ),
      error = function(e) e
    )

    if (inherits(result, "error")) {
      totals[[length(totals) + 1L]] <- .mp_aul_branch_collection_total_row(
        root_collection_id = root_collection_id,
        collection = coll,
        status = "error",
        total_reported = NA_integer_,
        fetched = 0L,
        pages = 0L,
        error = conditionMessage(result)
      )
      if (!isTRUE(continue_on_error)) {
        stop(result)
      }
      if (isTRUE(verbose)) {
        message("  ERROR: ", conditionMessage(result))
      }
      next
    }

    metrics <- .mp_aul_record_id_metrics(result$records, result$total)
    if (isTRUE(verbose)) {
      message(sprintf(
        "  reported=%s fetched=%s unique=%s pages=%s",
        result$total,
        nrow(result$records),
        metrics$unique_records,
        nrow(result$pages)
      ))
    }
    totals[[length(totals) + 1L]] <- .mp_aul_branch_collection_total_row(
      root_collection_id = root_collection_id,
      collection = coll,
        status = .mp_aul_first_nonempty(result$status, "ok"),
        total_reported = result$total,
        fetched = nrow(result$records),
        unique_records = metrics$unique_records,
        blank_record_ids = metrics$blank_record_ids,
        duplicate_or_overlap_rows = metrics$duplicate_or_overlap_rows,
        record_id_gap = metrics$record_id_gap,
        pages = nrow(result$pages),
      error = NA_character_
    )
    records[[length(records) + 1L]] <- .mp_aul_add_collection_context(
      result$records,
      root_collection_id,
      coll
    )
    facets[[length(facets) + 1L]] <- .mp_aul_add_collection_context(
      result$facets,
      root_collection_id,
      coll
    )
    pages[[length(pages) + 1L]] <- .mp_aul_add_collection_context(
      result$pages,
      root_collection_id,
      coll
    )
    field_inventory[[length(field_inventory) + 1L]] <- .mp_aul_add_collection_context(
      result$field_inventory,
      root_collection_id,
      coll
    )
    if (!is.null(result$partitions) && nrow(result$partitions)) {
      partitions[[length(partitions) + 1L]] <- .mp_aul_add_collection_context(
        result$partitions,
        root_collection_id,
        coll
      )
    }
  }

  totals_out <- .mp_aul_rbind_or_empty(totals, .mp_aul_empty_branch_collection_totals())
  records_out <- .mp_aul_rbind_or_empty(records, .mp_aul_add_collection_context(
    .mp_aul_empty_item_records(),
    root_collection_id,
    branch[0, , drop = FALSE]
  ))
  facets_out <- .mp_aul_rbind_or_empty(facets, .mp_aul_add_collection_context(
    .mp_aul_empty_facets(),
    root_collection_id,
    branch[0, , drop = FALSE]
  ))
  pages_out <- .mp_aul_rbind_or_empty(pages, .mp_aul_add_collection_context(
    .mp_aul_empty_pages(),
    root_collection_id,
    branch[0, , drop = FALSE]
  ))
  fields_out <- .mp_aul_rbind_or_empty(field_inventory, .mp_aul_add_collection_context(
    .mp_aul_empty_field_inventory(),
    root_collection_id,
    branch[0, , drop = FALSE]
  ))
  partitions_out <- .mp_aul_rbind_or_empty(partitions, .mp_aul_add_collection_context(
    .mp_aul_empty_partitions(),
    root_collection_id,
    branch[0, , drop = FALSE]
  ))

  summary <- .mp_aul_branch_item_summary(
    root_collection_id = root_collection_id,
    root_title = collection_page_map$target_collection$collection_title[[1L]],
    branch = branch,
    branch_fetch = branch_fetch,
    totals = totals_out,
    records = records_out,
    page_size = page_size,
    max_pages = max_pages
  )

  list(
    root_collection_id = root_collection_id,
    target_url = collection_page_map$target_url,
    target_collection = collection_page_map$target_collection,
    collection_branch = branch,
    collections_attempted = branch_fetch,
    collection_totals = totals_out,
    items = records_out,
    facets = facets_out,
    pages = pages_out,
    field_inventory = fields_out,
    partitions = partitions_out,
    summary = summary
  )
}

mp_write_aul_collection_map <- function(collections,
                                        export_dir = .mp_default_export_dir(),
                                        timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                        write_latest = TRUE) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)

  stem <- "aul_primo_collection_map"
  csv_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".csv"))
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  summary_path <- file.path(export_dir, paste0(stem, "_summary_", timestamp, ".csv"))

  utils::write.csv(collections, csv_path, row.names = FALSE, fileEncoding = "UTF-8")
  saveRDS(collections, rds_path)

  summary <- .mp_aul_collection_map_summary(collections)
  utils::write.csv(summary, summary_path, row.names = FALSE, fileEncoding = "UTF-8")

  latest_csv <- latest_rds <- latest_summary <- NA_character_
  if (isTRUE(write_latest)) {
    latest_csv <- file.path(export_dir, paste0(stem, "_latest.csv"))
    latest_rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    latest_summary <- file.path(export_dir, paste0(stem, "_summary_latest.csv"))
    invisible(file.copy(csv_path, latest_csv, overwrite = TRUE))
    invisible(file.copy(rds_path, latest_rds, overwrite = TRUE))
    invisible(file.copy(summary_path, latest_summary, overwrite = TRUE))
  }

  list(
    csv_path = csv_path,
    rds_path = rds_path,
    summary_path = summary_path,
    latest_csv = latest_csv,
    latest_rds = latest_rds,
    latest_summary = latest_summary,
    summary = summary
  )
}

mp_read_aul_collection_map <- function(export_dir = .mp_default_export_dir(),
                                       format = c("rds", "csv")) {
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0("aul_primo_collection_map_latest.", ext))

  if (!file.exists(path)) {
    stop("AUL Primo collection map artifact not found: ", path, call. = FALSE)
  }

  if (identical(format, "rds")) {
    readRDS(path)
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE)
  }
}

mp_write_aul_collection_page_map <- function(mapping,
                                             export_dir = .mp_default_export_dir(),
                                             timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                             write_latest = TRUE) {
  if (is.null(mapping$parsed_url$collection_id)) {
    stop("mapping must be produced by mp_map_aul_collection_page().", call. = FALSE)
  }
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)

  collection_id <- mapping$parsed_url$collection_id
  stem <- paste0("aul_primo_collection_page_map_", collection_id)
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  saveRDS(mapping, rds_path)

  csv_suffixes <- c(
    summary = "summary",
    endpoints = "endpoints",
    branch = "branch",
    direct_children = "direct_children",
    direct_items = "direct_items",
    facets = "direct_item_facets",
    pages = "direct_item_pages",
    field_inventory = "direct_item_fields"
  )
  csv_paths <- stats::setNames(
    file.path(export_dir, paste0(stem, "_", csv_suffixes, "_", timestamp, ".csv")),
    names(csv_suffixes)
  )
  .mp_write_csv(mapping$summary, csv_paths[["summary"]])
  .mp_write_csv(mapping$endpoints, csv_paths[["endpoints"]])
  .mp_write_csv(mapping$collection_branch, csv_paths[["branch"]])
  .mp_write_csv(mapping$direct_children, csv_paths[["direct_children"]])
  .mp_write_csv(mapping$direct_items, csv_paths[["direct_items"]])
  .mp_write_csv(mapping$direct_item_facets, csv_paths[["facets"]])
  .mp_write_csv(mapping$direct_item_pages, csv_paths[["pages"]])
  .mp_write_csv(mapping$direct_item_field_inventory, csv_paths[["field_inventory"]])

  latest_rds <- NA_character_
  latest_csv_paths <- stats::setNames(rep(NA_character_, length(csv_paths)), names(csv_paths))
  if (isTRUE(write_latest)) {
    latest_rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    invisible(file.copy(rds_path, latest_rds, overwrite = TRUE))
    for (name in names(csv_paths)) {
      latest_csv_paths[[name]] <- file.path(
        export_dir,
        paste0(stem, "_", csv_suffixes[[name]], "_latest.csv")
      )
      invisible(file.copy(csv_paths[[name]], latest_csv_paths[[name]], overwrite = TRUE))
    }
  }

  list(
    rds_path = rds_path,
    csv_paths = csv_paths,
    latest_rds = latest_rds,
    latest_csv_paths = latest_csv_paths,
    summary = mapping$summary
  )
}

mp_read_aul_collection_page_map <- function(collection_id = "8161006700006836",
                                            export_dir = .mp_default_export_dir()) {
  path <- file.path(
    export_dir,
    paste0("aul_primo_collection_page_map_", collection_id, "_latest.rds")
  )
  if (!file.exists(path)) {
    stop("AUL Primo collection page map artifact not found: ", path, call. = FALSE)
  }
  readRDS(path)
}

mp_write_aul_branch_item_map <- function(mapping,
                                         export_dir = .mp_default_export_dir(),
                                         timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                         write_latest = TRUE) {
  if (is.null(mapping$root_collection_id)) {
    stop("mapping must be produced by mp_map_aul_collection_branch_items().", call. = FALSE)
  }
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)

  stem <- paste0("aul_primo_branch_item_map_", mapping$root_collection_id)
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  saveRDS(mapping, rds_path)

  csv_suffixes <- c(
    summary = "summary",
    collection_totals = "collection_totals",
    items = "items",
    facets = "facets",
    pages = "pages",
    field_inventory = "field_inventory",
    partitions = "partitions",
    collections_attempted = "collections_attempted"
  )
  csv_paths <- stats::setNames(
    file.path(export_dir, paste0(stem, "_", csv_suffixes, "_", timestamp, ".csv")),
    names(csv_suffixes)
  )
  .mp_write_csv(mapping$summary, csv_paths[["summary"]])
  .mp_write_csv(mapping$collection_totals, csv_paths[["collection_totals"]])
  .mp_write_csv(mapping$items, csv_paths[["items"]])
  .mp_write_csv(mapping$facets, csv_paths[["facets"]])
  .mp_write_csv(mapping$pages, csv_paths[["pages"]])
  .mp_write_csv(mapping$field_inventory, csv_paths[["field_inventory"]])
  .mp_write_csv(mapping$partitions, csv_paths[["partitions"]])
  .mp_write_csv(mapping$collections_attempted, csv_paths[["collections_attempted"]])

  latest_rds <- NA_character_
  latest_csv_paths <- stats::setNames(rep(NA_character_, length(csv_paths)), names(csv_paths))
  if (isTRUE(write_latest)) {
    latest_rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    invisible(file.copy(rds_path, latest_rds, overwrite = TRUE))
    for (name in names(csv_paths)) {
      latest_csv_paths[[name]] <- file.path(
        export_dir,
        paste0(stem, "_", csv_suffixes[[name]], "_latest.csv")
      )
      invisible(file.copy(csv_paths[[name]], latest_csv_paths[[name]], overwrite = TRUE))
    }
  }

  list(
    rds_path = rds_path,
    csv_paths = csv_paths,
    latest_rds = latest_rds,
    latest_csv_paths = latest_csv_paths,
    summary = mapping$summary
  )
}

mp_read_aul_branch_item_map <- function(collection_id = "8161006700006836",
                                        export_dir = .mp_default_export_dir()) {
  path <- file.path(
    export_dir,
    paste0("aul_primo_branch_item_map_", collection_id, "_latest.rds")
  )
  if (!file.exists(path)) {
    stop("AUL Primo branch item map artifact not found: ", path, call. = FALSE)
  }
  readRDS(path)
}

.mp_aul_fetch_json_url <- function(url,
                                   timeout = 120,
                                   cache_dir = getOption("militaRy.aul_cache_dir"),
                                   use_cache = getOption(
                                     "militaRy.aul_use_cache",
                                     !is.null(cache_dir)
                                   ),
                                   refresh = getOption("militaRy.aul_refresh_cache", FALSE)) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("The jsonlite package is required to fetch AUL Primo JSON.", call. = FALSE)
  }

  cache_active <- isTRUE(use_cache) && !is.null(cache_dir) &&
    length(cache_dir) == 1L && !is.na(cache_dir) && nzchar(cache_dir)
  cache_paths <- NULL
  if (cache_active) {
    cache_dir <- normalizePath(cache_dir, winslash = "/", mustWork = FALSE)
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    cache_paths <- .mp_aul_cache_paths(url, cache_dir)
  }

  cache_hit <- cache_active && !isTRUE(refresh) && file.exists(cache_paths$json)
  if (cache_hit) {
    source_path <- cache_paths$json
    cache_status <- "hit"
  } else {
    tmp <- tempfile(fileext = ".json")
    on.exit(unlink(tmp), add = TRUE)
    res <- .mp_http_download(url, tmp, accept = "application/json", timeout = timeout)
    if (!isTRUE(res$ok) || !file.exists(tmp) || is.null(file.info(tmp)$size) ||
        file.info(tmp)$size == 0L) {
      stop(
        "Failed to fetch AUL Primo JSON after retries: ",
        if (!isTRUE(res$ok)) res$error else url,
        call. = FALSE
      )
    }

    source_path <- tmp
    cache_status <- "disabled"
    if (cache_active) {
      staged <- paste0(cache_paths$json, ".tmp")
      invisible(file.copy(tmp, staged, overwrite = TRUE))
      if (!file.rename(staged, cache_paths$json)) {
        invisible(file.copy(staged, cache_paths$json, overwrite = TRUE))
        unlink(staged)
      }
      source_path <- cache_paths$json
      cache_status <- if (isTRUE(refresh)) "refreshed" else "miss"
      meta <- data.frame(
        cache_key = cache_paths$key,
        url = url,
        cache_path = normalizePath(
          cache_paths$json,
          winslash = "/",
          mustWork = FALSE
        ),
        fetched_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        bytes = as.numeric(file.info(cache_paths$json)$size),
        cache_exists = TRUE,
        stringsAsFactors = FALSE
      )
      saveRDS(meta, cache_paths$meta)
    }
  }

  parsed <- jsonlite::fromJSON(source_path, simplifyVector = FALSE)
  attr(parsed, "aul_cache_status") <- cache_status
  attr(parsed, "aul_cache_path") <- if (cache_active) cache_paths$json else NA_character_
  attr(parsed, "aul_url") <- url
  parsed
}

.mp_aul_cache_paths <- function(url, cache_dir) {
  key <- .mp_aul_md5(url)
  shard <- substr(key, 1L, 2L)
  path <- file.path(cache_dir, shard)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  list(
    key = key,
    json = file.path(path, paste0(key, ".json")),
    meta = file.path(path, paste0(key, ".meta.rds"))
  )
}

.mp_aul_md5 <- function(value) {
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  con <- file(path, open = "wb")
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  writeBin(charToRaw(enc2utf8(value)), con)
  close(con)
  as.character(unname(tools::md5sum(path)))
}

.mp_aul_empty_cache_index <- function() {
  data.frame(
    cache_key = character(),
    url = character(),
    cache_path = character(),
    fetched_at_utc = character(),
    bytes = numeric(),
    cache_exists = logical(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_attr_chr <- function(x, name) {
  value <- attr(x, name, exact = TRUE)
  if (is.null(value) || !length(value) || is.na(value[[1L]])) {
    return(NA_character_)
  }
  as.character(value[[1L]])
}

.mp_aul_parse_query <- function(url) {
  if (!grepl("[?]", url)) {
    return(list())
  }
  query <- sub("^[^?]*[?]", "", url)
  query <- sub("#.*$", "", query)
  if (!nzchar(query)) {
    return(list())
  }
  parts <- strsplit(query, "&", fixed = TRUE)[[1L]]
  out <- list()
  for (part in parts) {
    key <- sub("=.*$", "", part)
    value <- if (grepl("=", part, fixed = TRUE)) sub("^[^=]*=", "", part) else ""
    out[[utils::URLdecode(key)]] <- utils::URLdecode(value)
  }
  out
}

.mp_aul_query_string <- function(params) {
  paste(
    paste0(names(params), "=", utils::URLencode(as.character(params), reserved = TRUE)),
    collapse = "&"
  )
}

.mp_aul_root_collections <- function(tree) {
  x <- tree
  if (is.list(x) && !is.null(x$data) && !is.null(x$data$collection)) {
    x <- x$data$collection
  } else if (is.list(x) && !is.null(x$collection)) {
    x <- x$collection
  }
  .mp_aul_node_list(x)
}

.mp_aul_children <- function(node) {
  if (!is.list(node) || is.null(node$collections) || is.null(node$collections$collection)) {
    return(list())
  }
  .mp_aul_node_list(node$collections$collection)
}

.mp_aul_node_list <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (!is.list(x)) {
    return(list())
  }
  if (.mp_aul_is_node(x)) {
    return(list(x))
  }
  Filter(.mp_aul_is_node, x)
}

.mp_aul_is_node <- function(x) {
  is.list(x) && any(c("pid", "name", "title", "items", "mms_id") %in% names(x))
}

.mp_aul_object_list <- function(x) {
  if (is.null(x)) {
    return(list())
  }
  if (!is.list(x)) {
    return(list())
  }
  names_x <- names(x)
  if (!is.null(names_x) && any(nzchar(names_x))) {
    return(list(x))
  }
  Filter(is.list, x)
}

.mp_aul_chr <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_character_)
  }
  x <- x[[1L]]
  if (is.null(x) || length(x) == 0L || is.na(x)) {
    return(NA_character_)
  }
  as.character(x)
}

.mp_aul_first_nonempty <- function(...) {
  vals <- c(...)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals)) vals[[1L]] else NA_character_
}

.mp_aul_absolute_url <- function(url, base_url = .mp_aul_default_base_url()) {
  if (is.na(url) || !nzchar(url)) {
    return(NA_character_)
  }
  if (grepl("^https?://", url, ignore.case = TRUE)) {
    return(url)
  }
  if (startsWith(url, "/")) {
    return(paste0(sub("/+$", "", base_url), url))
  }
  url
}

.mp_aul_item_image_url <- function(item_images, base_url = .mp_aul_default_base_url()) {
  if (is.null(item_images)) {
    return(NA_character_)
  }
  .mp_aul_absolute_url(.mp_aul_chr(item_images$item_image), base_url)
}

.mp_aul_pnx_values <- function(section, field) {
  if (is.null(section) || is.null(section[[field]])) {
    return(character())
  }
  values <- unlist(section[[field]], use.names = FALSE)
  values <- as.character(values)
  values[!is.na(values) & nzchar(values)]
}

.mp_aul_pnx_first <- function(section, field) {
  values <- .mp_aul_pnx_values(section, field)
  if (length(values)) values[[1L]] else NA_character_
}

.mp_aul_collapse <- function(values, sep = "; ") {
  values <- unique(as.character(values))
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values)) paste(values, collapse = sep) else NA_character_
}

.mp_aul_thumbnail_link <- function(thumbnail, base_url = .mp_aul_default_base_url()) {
  links <- .mp_aul_object_list(thumbnail$link)
  if (!length(links)) {
    return(NA_character_)
  }

  link_type <- vapply(links, function(x) .mp_aul_chr(x$linkType), character(1L))
  chosen <- which(tolower(link_type) == "thumbnail")
  if (!length(chosen)) {
    chosen <- seq_along(links)
  }
  .mp_aul_absolute_url(.mp_aul_chr(links[[chosen[[1L]]]]$linkURL), base_url)
}

.mp_aul_leaf_paths <- function(x, prefix = "") {
  if (!is.list(x)) {
    return(prefix)
  }
  if (!length(x)) {
    return(prefix)
  }

  names_x <- names(x)
  if (is.null(names_x)) {
    names_x <- paste0("[", seq_along(x), "]")
  }
  out <- character()
  for (i in seq_along(x)) {
    name <- names_x[[i]]
    if (is.na(name) || !nzchar(name)) {
      name <- paste0("[", i, "]")
    }
    child_prefix <- if (nzchar(prefix)) paste(prefix, name, sep = ".") else name
    out <- c(out, .mp_aul_leaf_paths(x[[i]], child_prefix))
  }
  out
}

.mp_aul_empty_item_records <- function() {
  data.frame(
    provider_id = character(),
    collection_id = character(),
    result_rank = integer(),
    context = character(),
    adaptor = character(),
    pnx_api_id = character(),
    record_id = character(),
    mms_id = character(),
    source_record_id = character(),
    source_id = character(),
    source_system = character(),
    title = character(),
    creator = character(),
    contributor = character(),
    publisher = character(),
    creation_date = character(),
    sort_creation_date = character(),
    language = character(),
    resource_type = character(),
    format = character(),
    genre = character(),
    subjects = character(),
    description = character(),
    notes = character(),
    oclc_id = character(),
    place = character(),
    has_digital = logical(),
    thumbnail_url = character(),
    full_display_url = character(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_collection_map_summary <- function(collections) {
  depth_counts <- as.data.frame(table(collections$collection_depth), stringsAsFactors = FALSE)
  names(depth_counts) <- c("collection_depth", "n_collections")
  depth_counts$collection_depth <- as.integer(depth_counts$collection_depth)

  data.frame(
    metric = c(
      "collections_total",
      "item_bearing_collections",
      "leaf_collections",
      paste0("depth_", depth_counts$collection_depth)
    ),
    value = c(
      nrow(collections),
      sum(collections$has_items %in% TRUE),
      sum(collections$direct_child_count == 0L, na.rm = TRUE),
      depth_counts$n_collections
    ),
    stringsAsFactors = FALSE
  )
}

.mp_aul_collection_page_endpoints <- function(collection_id,
                                             base_url,
                                             vid,
                                             inst,
                                             lang,
                                             collection_url,
                                             direct_children) {
  child_template <- if (nrow(direct_children)) {
    mp_aul_collection_discovery_url(
      direct_children$collection_id[[1L]],
      base_url = base_url,
      vid = vid,
      lang = lang
    )
  } else {
    mp_aul_collection_discovery_url("{collection_id}", base_url = base_url, vid = vid, lang = lang)
  }

  data.frame(
    endpoint_name = c(
      "collection_discovery_page",
      "collection_tree_api",
      "direct_items_pnxs_api",
      "child_collection_page_example",
      "full_record_page_template",
      "record_detail_pnxs_api",
      "alma_delivery_candidate",
      "alma_thumbnail_candidate"
    ),
    method = rep("GET", 8L),
    url = c(
      collection_url,
      mp_aul_collection_tree_url(base_url = base_url, vid = vid, inst = inst, lang = lang),
      mp_aul_pnxs_url(
        collection_id,
        offset = 0L,
        limit = 50L,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang
      ),
      child_template,
      mp_aul_record_discovery_url(
        "{record_id}",
        context = "L",
        base_url = base_url,
        vid = vid,
        lang = lang
      ),
      mp_aul_record_search_url(
        mms_id = "{mms_id}",
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang
      ),
      mp_aul_alma_delivery_url("{mms_id}", inst = inst),
      mp_aul_thumbnail_delivery_url("{mms_id}", inst = inst)
    ),
    purpose = c(
      "Browser route for the target collection page.",
      "Nested Ex Libris collection tree used to identify the target, its children, and descendants.",
      "PNXS search used by collection discovery to list records directly attached to the target collection.",
      "Browser route pattern for child collections shown on the target page.",
      "Browser route pattern for a PNXS record full-display page.",
      "Delivery-enriched PNXS lookup by MMS ID.",
      "Documented Alma Viewer candidate; access rights may return authentication or restriction responses.",
      "Documented public Alma thumbnail delivery candidate."
    ),
    stringsAsFactors = FALSE
  )
}

.mp_aul_collection_page_summary <- function(collection_id,
                                           target,
                                           branch,
                                           direct_children,
                                           items,
                                           endpoints) {
  data.frame(
    metric = c(
      "collection_id",
      "collection_title",
      "target_collection_mms_id",
      "direct_child_collections",
      "descendant_collections_including_self",
      "item_bearing_descendants_including_self",
      "direct_items_total_reported",
      "direct_items_fetched",
      "direct_item_facet_rows",
      "direct_item_field_paths",
      "mapped_endpoints"
    ),
    value = as.character(c(
      collection_id,
      target$collection_title[[1L]],
      target$collection_mms_id[[1L]],
      nrow(direct_children),
      nrow(branch),
      sum(branch$has_items %in% TRUE),
      items$total,
      nrow(items$records),
      nrow(items$facets),
      nrow(items$field_inventory),
      nrow(endpoints)
    )),
    stringsAsFactors = FALSE
  )
}

.mp_aul_branch_collection_total_row <- function(root_collection_id,
                                                collection,
                                                status,
                                                total_reported,
                                                fetched,
                                                unique_records = NA_integer_,
                                                blank_record_ids = NA_integer_,
                                                duplicate_or_overlap_rows = NA_integer_,
                                                record_id_gap = NA_integer_,
                                                pages = NA_integer_,
                                                error = NA_character_) {
  data.frame(
    root_collection_id = root_collection_id,
    collection_id = .mp_aul_row_value(collection, "collection_id"),
    collection_title = .mp_aul_row_value(collection, "collection_title"),
    collection_path = .mp_aul_row_value(collection, "collection_path"),
    parent_collection_id = .mp_aul_row_value(collection, "parent_collection_id"),
    collection_depth = suppressWarnings(as.integer(.mp_aul_row_value(collection, "collection_depth"))),
    has_items = .mp_aul_row_logical(collection, "has_items"),
    total_reported = suppressWarnings(as.integer(total_reported)),
    fetched = as.integer(fetched),
    unique_records = suppressWarnings(as.integer(unique_records)),
    blank_record_ids = suppressWarnings(as.integer(blank_record_ids)),
    duplicate_or_overlap_rows = suppressWarnings(as.integer(duplicate_or_overlap_rows)),
    record_id_gap = suppressWarnings(as.integer(record_id_gap)),
    pages = as.integer(pages),
    status = status,
    error = error,
    stringsAsFactors = FALSE
  )
}

.mp_aul_empty_branch_collection_totals <- function() {
  data.frame(
    root_collection_id = character(),
    collection_id = character(),
    collection_title = character(),
    collection_path = character(),
    parent_collection_id = character(),
    collection_depth = integer(),
    has_items = logical(),
    total_reported = integer(),
    fetched = integer(),
    unique_records = integer(),
    blank_record_ids = integer(),
    duplicate_or_overlap_rows = integer(),
    record_id_gap = integer(),
    pages = integer(),
    status = character(),
    error = character(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_add_collection_context <- function(x, root_collection_id, collection) {
  n <- nrow(x)
  x$root_collection_id <- rep(root_collection_id, n)
  x$collection_title <- rep(.mp_aul_row_value(collection, "collection_title"), n)
  x$collection_path <- rep(.mp_aul_row_value(collection, "collection_path"), n)
  x$parent_collection_id <- rep(.mp_aul_row_value(collection, "parent_collection_id"), n)
  x$collection_depth <- rep(
    suppressWarnings(as.integer(.mp_aul_row_value(collection, "collection_depth"))),
    n
  )
  x
}

.mp_aul_row_value <- function(x, name) {
  if (!is.data.frame(x) || !nrow(x) || !name %in% names(x)) {
    return(NA_character_)
  }
  value <- x[[name]][[1L]]
  if (is.null(value) || length(value) == 0L || is.na(value)) {
    return(NA_character_)
  }
  as.character(value)
}

.mp_aul_row_logical <- function(x, name) {
  if (!is.data.frame(x) || !nrow(x) || !name %in% names(x)) {
    return(NA)
  }
  as.logical(x[[name]][[1L]])
}

.mp_aul_rbind_or_empty <- function(rows, empty) {
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(empty)
  }
  cols <- unique(unlist(lapply(rows, names), use.names = FALSE))
  rows <- lapply(rows, function(x) {
    missing <- setdiff(cols, names(x))
    for (name in missing) {
      x[[name]] <- NA
    }
    x[, cols, drop = FALSE]
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.mp_aul_empty_facets <- function() {
  data.frame(
    collection_id = character(),
    facet_name = character(),
    facet_value = character(),
    count = integer(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_empty_pages <- function() {
  data.frame(
    collection_id = character(),
    page = integer(),
    offset = integer(),
    limit = integer(),
    total = integer(),
    docs = integer(),
    first = integer(),
    last = integer(),
    cache_status = character(),
    cache_path = character(),
    request_url = character(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_empty_field_inventory <- function() {
  data.frame(
    collection_id = character(),
    field_path = character(),
    n_docs = integer(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_empty_partitions <- function() {
  data.frame(
    collection_id = character(),
    partition_type = character(),
    start_year = integer(),
    end_year = integer(),
    q_include = character(),
    query = character(),
    title_prefix = character(),
    partition_max_pages = integer(),
    total_reported = integer(),
    depth = integer(),
    status = character(),
    stringsAsFactors = FALSE
  )
}

.mp_aul_title_prefix_query <- function(collection_id, prefix) {
  paste0(
    "cdparentid,exact,",
    collection_id,
    ",AND;title,begins_with,",
    prefix
  )
}

.mp_aul_partition_query <- function(collection_id, partition) {
  query <- .mp_aul_row_value(partition, "query")
  if (!is.na(query) && nzchar(query)) {
    return(query)
  }
  paste("cdparentid", "exact", collection_id, sep = ",")
}

.mp_aul_partition_max_pages <- function(partition, default = Inf) {
  value <- suppressWarnings(as.integer(.mp_aul_row_value(partition, "partition_max_pages")))
  if (is.na(value) || value < 1L) {
    return(default)
  }
  value
}

.mp_aul_date_range_filter <- function(start_year, end_year) {
  paste0(
    "facet_searchcreationdate,exact,[",
    sprintf("%04d", as.integer(start_year)),
    " TO ",
    sprintf("%04d", as.integer(end_year)),
    "]"
  )
}

.mp_aul_add_partition_context <- function(x, partition) {
  n <- nrow(x)
  x$partition_type <- rep(.mp_aul_row_value(partition, "partition_type"), n)
  x$partition_start_year <- rep(
    suppressWarnings(as.integer(.mp_aul_row_value(partition, "start_year"))),
    n
  )
  x$partition_end_year <- rep(
    suppressWarnings(as.integer(.mp_aul_row_value(partition, "end_year"))),
    n
  )
  x$partition_q_include <- rep(.mp_aul_row_value(partition, "q_include"), n)
  x$partition_query <- rep(.mp_aul_row_value(partition, "query"), n)
  x$partition_title_prefix <- rep(.mp_aul_row_value(partition, "title_prefix"), n)
  x$partition_max_pages <- rep(
    suppressWarnings(as.integer(.mp_aul_row_value(partition, "partition_max_pages"))),
    n
  )
  x$partition_total_reported <- rep(
    suppressWarnings(as.integer(.mp_aul_row_value(partition, "total_reported"))),
    n
  )
  x
}

.mp_aul_unique_record_count <- function(records) {
  if (!"record_id" %in% names(records)) {
    return(nrow(records))
  }
  ids <- records$record_id
  ids <- ids[!is.na(ids) & nzchar(ids)]
  length(unique(ids))
}

.mp_aul_record_id_metrics <- function(records, total_reported = NA_integer_) {
  rows <- nrow(records)
  if (!"record_id" %in% names(records)) {
    unique_records <- rows
    blank_record_ids <- 0L
  } else {
    ids <- records$record_id
    blank_record_ids <- sum(is.na(ids) | !nzchar(ids))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    unique_records <- length(unique(ids))
  }
  duplicate_or_overlap_rows <- rows - unique_records - blank_record_ids
  gap <- if (is.na(total_reported)) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(total_reported)) - unique_records
  }

  list(
    rows = rows,
    unique_records = as.integer(unique_records),
    blank_record_ids = as.integer(blank_record_ids),
    duplicate_or_overlap_rows = as.integer(duplicate_or_overlap_rows),
    record_id_gap = as.integer(gap)
  )
}

.mp_aul_branch_item_summary <- function(root_collection_id,
                                        root_title,
                                        branch,
                                        branch_fetch,
                                        totals,
                                        records,
                                        page_size,
                                        max_pages) {
  total_reported <- sum(totals$total_reported[totals$status != "error"], na.rm = TRUE)
  metrics <- .mp_aul_record_id_metrics(records, total_reported)

  data.frame(
    metric = c(
      "root_collection_id",
      "root_collection_title",
      "branch_collections_including_root",
      "collections_attempted",
      "collections_ok",
      "collections_partial",
      "collections_error",
      "total_items_reported",
      "items_fetched",
      "unique_records_fetched",
      "blank_record_ids",
      "duplicate_or_overlap_rows",
      "record_id_gap",
      "page_size",
      "max_pages_per_collection"
    ),
    value = as.character(c(
      root_collection_id,
      root_title,
      nrow(branch),
      nrow(branch_fetch),
      sum(totals$status == "ok"),
      sum(totals$status == "partial"),
      sum(totals$status == "error"),
      total_reported,
      nrow(records),
      metrics$unique_records,
      metrics$blank_record_ids,
      metrics$duplicate_or_overlap_rows,
      metrics$record_id_gap,
      page_size,
      if (is.infinite(max_pages)) "Inf" else as.character(max_pages)
    )),
    stringsAsFactors = FALSE
  )
}

.mp_write_csv <- function(x, path) {
  .mp_write_with_retry(
    path,
    function(tmp) utils::write.csv(x, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  )
}

.mp_write_rds <- function(x, path) {
  .mp_write_with_retry(path, function(tmp) saveRDS(x, tmp))
}

.mp_write_with_retry <- function(path, writer, attempts = 8L, sleep = 0.25) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(basename(path), "_"), tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)

  writer(tmp)
  last_error <- NULL
  for (attempt in seq_len(attempts)) {
    ok <- tryCatch(
      file.copy(tmp, path, overwrite = TRUE),
      warning = function(w) {
        last_error <<- conditionMessage(w)
        FALSE
      },
      error = function(e) {
        last_error <<- conditionMessage(e)
        FALSE
      }
    )
    if (isTRUE(ok)) return(invisible(path))

    next_path <- paste0(path, ".next")
    backup_path <- paste0(path, ".bak")
    try(unlink(next_path), silent = TRUE)
    ok <- tryCatch(
      file.copy(tmp, next_path, overwrite = TRUE),
      warning = function(w) {
        last_error <<- conditionMessage(w)
        FALSE
      },
      error = function(e) {
        last_error <<- conditionMessage(e)
        FALSE
      }
    )
    if (isTRUE(ok)) {
      try(unlink(backup_path), silent = TRUE)
      moved_old <- if (file.exists(path)) {
        tryCatch(file.rename(path, backup_path), error = function(e) FALSE)
      } else {
        TRUE
      }
      moved_new <- if (isTRUE(moved_old)) {
        tryCatch(file.rename(next_path, path), error = function(e) FALSE)
      } else {
        FALSE
      }
      if (isTRUE(moved_new)) {
        try(unlink(backup_path), silent = TRUE)
        return(invisible(path))
      }
      if (file.exists(backup_path) && !file.exists(path)) {
        try(file.rename(backup_path, path), silent = TRUE)
      }
    }
    Sys.sleep(sleep * attempt)
  }
  stop(
    "Could not write checkpoint file after ", attempts, " attempts: ", path,
    if (!is.null(last_error)) paste0(" [", last_error, "]") else "",
    call. = FALSE
  )
}
