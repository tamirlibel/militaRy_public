# Generic Primo/Alma metadata helpers.

.mp_primo_config <- function(provider = "aul_primo",
                             base_url = NULL,
                             vid = NULL,
                             inst = NULL,
                             lang = NULL,
                             overrides = NULL) {
  config <- .mp_primo_provider_config_list(provider, overrides = overrides)
  if (!is.null(base_url)) config$base_url <- base_url
  if (!is.null(vid)) config$vid <- vid
  if (!is.null(inst)) config$inst <- inst
  if (!is.null(lang)) config$lang <- lang
  config
}

.mp_primo_cache_dir <- function(config, cache_dir = NULL) {
  .mp_aul_first_nonempty(cache_dir, config$default_raw_cache_dir)
}

.mp_primo_with_cache <- function(config,
                                 cache_dir = NULL,
                                 use_cache = TRUE,
                                 refresh = FALSE,
                                 expr) {
  previous <- options(
    militaRy.aul_cache_dir = .mp_primo_cache_dir(config, cache_dir),
    militaRy.aul_use_cache = isTRUE(use_cache),
    militaRy.aul_refresh_cache = isTRUE(refresh)
  )
  on.exit(options(previous), add = TRUE)
  force(expr)
}

.mp_primo_set_record_provider <- function(x, provider) {
  if (is.data.frame(x) && "provider_id" %in% names(x)) {
    x$provider_id <- rep(provider, nrow(x))
  }
  x
}

.mp_primo_set_result_provider <- function(result, provider) {
  if (is.list(result)) {
    if ("records" %in% names(result)) result$records <- .mp_primo_set_record_provider(result$records, provider)
    if ("items" %in% names(result)) result$items <- .mp_primo_set_record_provider(result$items, provider)
    if ("target_collection" %in% names(result)) {
      result$target_collection <- .mp_primo_set_record_provider(result$target_collection, provider)
    }
    if ("collection_branch" %in% names(result)) {
      result$collection_branch <- .mp_primo_set_record_provider(result$collection_branch, provider)
    }
    if ("direct_children" %in% names(result)) {
      result$direct_children <- .mp_primo_set_record_provider(result$direct_children, provider)
    }
    if ("collections_attempted" %in% names(result)) {
      result$collections_attempted <- .mp_primo_set_record_provider(result$collections_attempted, provider)
    }
    result$provider_id <- provider
  }
  result
}

mp_parse_primo_collection_discovery_url <- function(url) {
  parsed <- mp_parse_aul_collection_discovery_url(url)
  registry <- mp_get_primo_provider_registry()
  provider_match <- match(parsed$base_url[[1L]], registry$base_url)
  parsed$provider_id <- if (is.na(provider_match)) NA_character_ else registry$provider_id[[provider_match]]
  parsed
}

mp_primo_collection_discovery_url <- function(collection_id,
                                             provider = "aul_primo",
                                             base_url = NULL,
                                             vid = NULL,
                                             lang = NULL) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, lang = lang)
  mp_aul_collection_discovery_url(
    collection_id,
    base_url = config$base_url,
    vid = config$vid,
    lang = config$lang
  )
}

mp_primo_collection_tree_url <- function(provider = "aul_primo",
                                         base_url = NULL,
                                         vid = NULL,
                                         inst = NULL,
                                         lang = NULL,
                                         user_inst = NULL,
                                         use_cache = TRUE) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  mp_aul_collection_tree_url(
    base_url = config$base_url,
    vid = config$vid,
    inst = config$inst,
    lang = config$lang,
    user_inst = .mp_aul_first_nonempty(user_inst, config$inst),
    use_cache = use_cache
  )
}

mp_primo_pnxs_url <- function(collection_id,
                              provider = "aul_primo",
                              offset = 0L,
                              limit = 50L,
                              base_url = NULL,
                              vid = NULL,
                              inst = NULL,
                              lang = NULL,
                              scope = NULL,
                              tab = NULL,
                              sort = "rank",
                              rta_links = TRUE,
                              skip_delivery = TRUE,
                              is_cd_search = TRUE,
                              q_include = NULL,
                              query = NULL) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  mp_aul_pnxs_url(
    collection_id = collection_id,
    offset = offset,
    limit = limit,
    base_url = config$base_url,
    vid = config$vid,
    inst = config$inst,
    lang = config$lang,
    scope = .mp_aul_first_nonempty(scope, config$default_scope),
    tab = .mp_aul_first_nonempty(tab, config$default_tab),
    sort = sort,
    rta_links = rta_links,
    skip_delivery = skip_delivery,
    is_cd_search = is_cd_search,
    q_include = q_include,
    query = query
  )
}

mp_primo_record_discovery_url <- function(record_id,
                                          provider = "aul_primo",
                                          context = "L",
                                          base_url = NULL,
                                          vid = NULL,
                                          lang = NULL,
                                          search_scope = NULL,
                                          tab = NULL) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, lang = lang)
  mp_aul_record_discovery_url(
    record_id = record_id,
    context = context,
    base_url = config$base_url,
    vid = config$vid,
    lang = config$lang,
    search_scope = .mp_aul_first_nonempty(search_scope, config$default_scope),
    tab = .mp_aul_first_nonempty(tab, config$default_tab)
  )
}

mp_fetch_primo_collection_tree <- function(provider = "aul_primo",
                                           base_url = NULL,
                                           vid = NULL,
                                           inst = NULL,
                                           lang = NULL,
                                           user_inst = NULL,
                                           use_cache = TRUE,
                                           refresh = FALSE,
                                           cache_dir = NULL,
                                           timeout = 120) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  .mp_primo_with_cache(
    config,
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh,
    mp_fetch_aul_collection_tree(
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      user_inst = .mp_aul_first_nonempty(user_inst, config$inst),
      use_cache = use_cache,
      timeout = timeout
    )
  )
}

mp_fetch_primo_pnxs_page <- function(collection_id,
                                     provider = "aul_primo",
                                     offset = 0L,
                                     limit = 50L,
                                     base_url = NULL,
                                     vid = NULL,
                                     inst = NULL,
                                     lang = NULL,
                                     scope = NULL,
                                     tab = NULL,
                                     q_include = NULL,
                                     query = NULL,
                                     cache_dir = NULL,
                                     use_cache = TRUE,
                                     refresh = FALSE,
                                     timeout = 120) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  .mp_primo_with_cache(
    config,
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh,
    mp_fetch_aul_pnxs_page(
      collection_id = collection_id,
      offset = offset,
      limit = limit,
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      scope = .mp_aul_first_nonempty(scope, config$default_scope),
      tab = .mp_aul_first_nonempty(tab, config$default_tab),
      q_include = q_include,
      query = query,
      timeout = timeout
    )
  )
}

mp_count_primo_collection_items <- function(collection_id,
                                           provider = "aul_primo",
                                           base_url = NULL,
                                           vid = NULL,
                                           inst = NULL,
                                           lang = NULL,
                                           scope = NULL,
                                           tab = NULL,
                                           q_include = NULL,
                                           query = NULL,
                                           cache_dir = NULL,
                                           use_cache = TRUE,
                                           refresh = FALSE,
                                           timeout = 120) {
  page <- mp_fetch_primo_pnxs_page(
    collection_id = collection_id,
    provider = provider,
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
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh,
    timeout = timeout
  )
  suppressWarnings(as.integer(.mp_aul_chr(page$info$total)))
}

mp_flatten_primo_collections <- function(tree,
                                         provider = "aul_primo",
                                         base_url = NULL,
                                         fetched_at = Sys.time()) {
  config <- .mp_primo_config(provider, base_url = base_url)
  mp_flatten_aul_collections(
    tree,
    provider_id = provider,
    base_url = config$base_url,
    fetched_at = fetched_at
  ) |>
    .mp_primo_add_collection_urls(config)
}

mp_flatten_primo_pnxs_docs <- function(page,
                                       collection_id,
                                       provider = "aul_primo",
                                       base_url = NULL,
                                       vid = NULL,
                                       lang = NULL,
                                       offset = 0L) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, lang = lang)
  out <- mp_flatten_aul_pnxs_docs(
    page,
    collection_id = collection_id,
    base_url = config$base_url,
    vid = config$vid,
    lang = config$lang,
    offset = offset
  )
  .mp_primo_set_record_provider(out, provider)
}

mp_fetch_primo_collection_items <- function(collection_id,
                                           provider = "aul_primo",
                                           page_size = 50L,
                                           max_pages = Inf,
                                           base_url = NULL,
                                           vid = NULL,
                                           inst = NULL,
                                           lang = NULL,
                                           scope = NULL,
                                           tab = NULL,
                                           q_include = NULL,
                                           query = NULL,
                                           cache_dir = NULL,
                                           use_cache = TRUE,
                                           refresh = FALSE,
                                           timeout = 120,
                                           sleep = 0,
                                           verbose = FALSE) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  result <- .mp_primo_with_cache(
    config,
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh,
    mp_fetch_aul_collection_items(
      collection_id = collection_id,
      page_size = page_size,
      max_pages = max_pages,
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      scope = .mp_aul_first_nonempty(scope, config$default_scope),
      tab = .mp_aul_first_nonempty(tab, config$default_tab),
      q_include = q_include,
      query = query,
      timeout = timeout,
      sleep = sleep,
      verbose = verbose
    )
  )
  .mp_primo_set_result_provider(result, provider)
}

mp_fetch_primo_collection_items_partitioned <- function(collection_id,
                                                       provider = "aul_primo",
                                                       page_size = 50L,
                                                       max_pages = Inf,
                                                       max_results_per_partition = 250L,
                                                       year_min = 0L,
                                                       year_max = as.integer(format(Sys.Date(), "%Y")),
                                                       base_url = NULL,
                                                       vid = NULL,
                                                       inst = NULL,
                                                       lang = NULL,
                                                       cache_dir = NULL,
                                                       use_cache = TRUE,
                                                       refresh = FALSE,
                                                       timeout = 120,
                                                       sleep = 0,
                                                       verbose = FALSE) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  result <- .mp_primo_with_cache(
    config,
    cache_dir = cache_dir,
    use_cache = use_cache,
    refresh = refresh,
    mp_fetch_aul_collection_items_partitioned(
      collection_id = collection_id,
      page_size = page_size,
      max_pages = max_pages,
      max_results_per_partition = max_results_per_partition,
      year_min = year_min,
      year_max = year_max,
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      timeout = timeout,
      sleep = sleep,
      verbose = verbose
    )
  )
  .mp_primo_set_result_provider(result, provider)
}

mp_primo_collection_branch <- function(collections, collection_id) {
  mp_aul_collection_branch(collections, collection_id)
}

mp_map_primo_collection_page <- function(collection_url,
                                         provider = NULL,
                                         collection_tree = NULL,
                                         collection_map = NULL,
                                         fetch_items = TRUE,
                                         page_size = 50L,
                                         max_pages = Inf,
                                         base_url = NULL,
                                         vid = NULL,
                                         inst = NULL,
                                         lang = NULL,
                                         cache_dir = NULL,
                                         use_cache = TRUE,
                                         refresh = FALSE,
                                         timeout = 120,
                                         sleep = 0) {
  parsed <- mp_parse_primo_collection_discovery_url(collection_url)
  provider <- .mp_aul_first_nonempty(provider, parsed$provider_id, "aul_primo")
  config <- .mp_primo_config(
    provider,
    base_url = .mp_aul_first_nonempty(base_url, parsed$base_url),
    vid = .mp_aul_first_nonempty(vid, parsed$vid),
    inst = inst,
    lang = .mp_aul_first_nonempty(lang, parsed$lang)
  )

  if (is.null(collection_map)) {
    if (is.null(collection_tree)) {
      collection_tree <- mp_fetch_primo_collection_tree(
        provider = provider,
        base_url = config$base_url,
        vid = config$vid,
        inst = config$inst,
        lang = config$lang,
        cache_dir = cache_dir,
        use_cache = use_cache,
        refresh = refresh,
        timeout = timeout
      )
    }
    collection_map <- mp_flatten_primo_collections(
      collection_tree,
      provider = provider,
      base_url = config$base_url
    )
  } else {
    collection_map <- .mp_primo_set_record_provider(collection_map, provider)
  }

  page_map <- mp_map_aul_collection_page(
    collection_url,
    collection_map = collection_map,
    fetch_items = FALSE,
    base_url = config$base_url,
    vid = config$vid,
    inst = config$inst,
    lang = config$lang,
    timeout = timeout,
    sleep = sleep
  )
  page_map$parsed_url <- parsed
  if (isTRUE(fetch_items)) {
    item_result <- mp_fetch_primo_collection_items(
      collection_id = parsed$collection_id,
      provider = provider,
      page_size = page_size,
      max_pages = max_pages,
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      cache_dir = cache_dir,
      use_cache = use_cache,
      refresh = refresh,
      timeout = timeout,
      sleep = sleep
    )
    page_map$direct_items <- item_result$records
    page_map$direct_item_facets <- item_result$facets
    page_map$direct_item_pages <- item_result$pages
    page_map$direct_item_field_inventory <- item_result$field_inventory
    page_map$summary <- .mp_aul_collection_page_summary(
      collection_id = parsed$collection_id,
      target = page_map$target_collection,
      branch = page_map$collection_branch,
      direct_children = page_map$direct_children,
      items = item_result,
      endpoints = page_map$endpoints
    )
  }
  .mp_primo_set_result_provider(page_map, provider)
}

.mp_primo_add_collection_urls <- function(collections, config) {
  if (!is.data.frame(collections) || !"collection_id" %in% names(collections)) {
    return(collections)
  }
  collections$collection_url <- mp_aul_collection_discovery_url(
    collections$collection_id,
    base_url = config$base_url,
    vid = config$vid,
    lang = config$lang
  )
  collections
}

mp_map_primo_collection_branch_items <- function(collection_url = NULL,
                                                collection_page_map = NULL,
                                                collection_map = NULL,
                                                collection_id = NULL,
                                                provider = "aul_primo",
                                                item_bearing_only = TRUE,
                                                page_size = 50L,
                                                max_pages = 1L,
                                                base_url = NULL,
                                                vid = NULL,
                                                inst = NULL,
                                                lang = NULL,
                                                cache_dir = NULL,
                                                use_cache = TRUE,
                                                refresh = FALSE,
                                                timeout = 120,
                                                sleep = 0,
                                                continue_on_error = TRUE,
                                                verbose = FALSE) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  if (is.null(collection_page_map)) {
    if (is.null(collection_url)) {
      if (is.null(collection_id)) {
        stop("collection_url, collection_id, or collection_page_map must be supplied.", call. = FALSE)
      }
      collection_url <- mp_primo_collection_discovery_url(
        collection_id,
        provider = provider,
        base_url = config$base_url,
        vid = config$vid,
        lang = config$lang
      )
    }
    collection_page_map <- mp_map_primo_collection_page(
      collection_url,
      provider = provider,
      collection_map = collection_map,
      fetch_items = FALSE,
      base_url = config$base_url,
      vid = config$vid,
      inst = config$inst,
      lang = config$lang,
      cache_dir = cache_dir,
      use_cache = use_cache,
      refresh = refresh,
      timeout = timeout
    )
  }

  fetcher <- function(collection_id, page_size, max_pages, base_url, vid,
                      inst, lang, timeout, sleep, verbose, ...) {
    mp_fetch_primo_collection_items(
      collection_id = collection_id,
      provider = provider,
      page_size = page_size,
      max_pages = max_pages,
      base_url = base_url,
      vid = vid,
      inst = inst,
      lang = lang,
      cache_dir = cache_dir,
      use_cache = use_cache,
      refresh = refresh,
      timeout = timeout,
      sleep = sleep,
      verbose = verbose
    )
  }

  result <- mp_map_aul_collection_branch_items(
    collection_page_map = collection_page_map,
    collection_map = collection_map,
    collection_id = collection_id,
    item_bearing_only = item_bearing_only,
    page_size = page_size,
    max_pages = max_pages,
    base_url = config$base_url,
    vid = config$vid,
    inst = config$inst,
    lang = config$lang,
    timeout = timeout,
    sleep = sleep,
    continue_on_error = continue_on_error,
    verbose = verbose,
    fetcher = fetcher
  )
  .mp_primo_set_result_provider(result, provider)
}

mp_map_primo_all_collection_items <- function(provider = "aul_primo",
                                              collection_tree = NULL,
                                              collection_map = NULL,
                                              item_bearing_only = TRUE,
                                              page_size = 50L,
                                              max_pages = Inf,
                                              partitioned = TRUE,
                                              max_results_per_partition = 250L,
                                              year_min = 0L,
                                              year_max = as.integer(format(Sys.Date(), "%Y")),
                                              root_collection_id = NULL,
                                              root_collection_title = NULL,
                                              base_url = NULL,
                                              vid = NULL,
                                              inst = NULL,
                                              lang = NULL,
                                              cache_dir = NULL,
                                              use_cache = TRUE,
                                              refresh = FALSE,
                                              timeout = 120,
                                              sleep = 0,
                                              continue_on_error = TRUE,
                                              verbose = FALSE,
                                              progress = interactive(),
                                              fetcher = NULL) {
  config <- .mp_primo_config(provider, base_url = base_url, vid = vid, inst = inst, lang = lang)
  root_collection_id <- .mp_aul_first_nonempty(root_collection_id, paste0(provider, "_all_collections"))
  root_collection_title <- .mp_aul_first_nonempty(
    root_collection_title,
    paste(config$provider_name, "all collections")
  )

  if (is.null(collection_map)) {
    if (is.null(collection_tree)) {
      collection_tree <- mp_fetch_primo_collection_tree(
        provider = provider,
        base_url = config$base_url,
        vid = config$vid,
        inst = config$inst,
        lang = config$lang,
        cache_dir = cache_dir,
        use_cache = use_cache,
        refresh = refresh,
        timeout = timeout
      )
    }
    collection_map <- mp_flatten_primo_collections(
      collection_tree,
      provider = provider,
      base_url = config$base_url
    )
  } else {
    collection_map <- .mp_primo_set_record_provider(collection_map, provider)
  }

  if (!is.data.frame(collection_map) || !nrow(collection_map)) {
    stop("collection_map must contain at least one collection row.", call. = FALSE)
  }

  target <- collection_map[1L, , drop = FALSE]
  target$collection_id <- root_collection_id
  if ("collection_mms_id" %in% names(target)) target$collection_mms_id <- NA_character_
  if ("parent_collection_id" %in% names(target)) target$parent_collection_id <- NA_character_
  if ("collection_depth" %in% names(target)) target$collection_depth <- 0L
  if ("collection_path" %in% names(target)) target$collection_path <- root_collection_title
  if ("collection_title" %in% names(target)) target$collection_title <- root_collection_title
  if ("collection_name" %in% names(target)) target$collection_name <- root_collection_title
  if ("has_items" %in% names(target)) target$has_items <- FALSE
  if ("direct_child_count" %in% names(target)) {
    target$direct_child_count <- sum(is.na(collection_map$parent_collection_id) |
      !nzchar(as.character(collection_map$parent_collection_id)))
  }

  direct_children <- collection_map[
    is.na(collection_map$parent_collection_id) |
      !nzchar(as.character(collection_map$parent_collection_id)),
    ,
    drop = FALSE
  ]
  target_url <- NA_character_
  parsed <- data.frame(
    base_url = config$base_url,
    path = NA_character_,
    vid = config$vid,
    collection_id = root_collection_id,
    lang = config$lang,
    provider_id = provider,
    stringsAsFactors = FALSE
  )
  page_map <- list(
    target_url = target_url,
    parsed_url = parsed,
    target_collection = target,
    collection_branch = collection_map,
    direct_children = direct_children,
    endpoints = data.frame(),
    direct_items = .mp_aul_empty_item_records(),
    direct_item_facets = .mp_aul_empty_facets(),
    direct_item_pages = .mp_aul_empty_pages(),
    direct_item_field_inventory = .mp_aul_empty_field_inventory(),
    summary = data.frame(
      metric = c(
        "collection_id", "collection_title", "descendant_collections_including_self",
        "item_bearing_descendants_including_self"
      ),
      value = as.character(c(
        root_collection_id, root_collection_title, nrow(collection_map),
        sum(collection_map$has_items %in% TRUE)
      )),
      stringsAsFactors = FALSE
    )
  )

  branch_fetch <- collection_map
  if (isTRUE(item_bearing_only) && "has_items" %in% names(branch_fetch)) {
    branch_fetch <- branch_fetch[branch_fetch$has_items %in% TRUE, , drop = FALSE]
  }
  progress_bar <- NULL
  progress_i <- 0L
  if (isTRUE(progress)) {
    progress_bar <- utils::txtProgressBar(min = 0, max = nrow(branch_fetch), style = 3)
    on.exit(if (!is.null(progress_bar)) close(progress_bar), add = TRUE)
  }

  default_fetcher <- function(collection_id, page_size, max_pages, base_url, vid,
                              inst, lang, timeout, sleep, verbose, ...) {
    on.exit({
      progress_i <<- progress_i + 1L
      if (!is.null(progress_bar)) utils::setTxtProgressBar(progress_bar, progress_i)
    }, add = TRUE)

    if (!is.null(fetcher)) {
      fetcher(
        collection_id = collection_id,
        page_size = page_size,
        max_pages = max_pages,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        timeout = timeout,
        sleep = sleep,
        verbose = verbose,
        ...
      )
    } else if (isTRUE(partitioned)) {
      mp_fetch_primo_collection_items_partitioned(
        collection_id = collection_id,
        provider = provider,
        page_size = page_size,
        max_pages = max_pages,
        max_results_per_partition = max_results_per_partition,
        year_min = year_min,
        year_max = year_max,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        cache_dir = cache_dir,
        use_cache = use_cache,
        refresh = refresh,
        timeout = timeout,
        sleep = sleep,
        verbose = verbose
      )
    } else {
      mp_fetch_primo_collection_items(
        collection_id = collection_id,
        provider = provider,
        page_size = page_size,
        max_pages = max_pages,
        base_url = base_url,
        vid = vid,
        inst = inst,
        lang = lang,
        cache_dir = cache_dir,
        use_cache = use_cache,
        refresh = refresh,
        timeout = timeout,
        sleep = sleep,
        verbose = verbose
      )
    }
  }

  result <- mp_map_aul_collection_branch_items(
    collection_page_map = page_map,
    collection_id = root_collection_id,
    item_bearing_only = item_bearing_only,
    page_size = page_size,
    max_pages = max_pages,
    base_url = config$base_url,
    vid = config$vid,
    inst = config$inst,
    lang = config$lang,
    timeout = timeout,
    sleep = sleep,
    continue_on_error = continue_on_error,
    verbose = verbose,
    fetcher = default_fetcher
  )
  .mp_primo_set_result_provider(result, provider)
}

mp_write_primo_collection_map <- function(collections,
                                          provider = "aul_primo",
                                          export_dir = .mp_default_export_dir(),
                                          timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                          write_latest = TRUE) {
  .mp_primo_config(provider)
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  stem <- paste0(provider, "_collection_map")
  csv_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".csv"))
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  summary_path <- file.path(export_dir, paste0(stem, "_summary_", timestamp, ".csv"))

  .mp_write_csv(collections, csv_path)
  saveRDS(collections, rds_path)
  summary <- .mp_aul_collection_map_summary(collections)
  .mp_write_csv(summary, summary_path)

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

mp_read_primo_collection_map <- function(provider = "aul_primo",
                                         export_dir = .mp_default_export_dir(),
                                         format = c("rds", "csv")) {
  .mp_primo_config(provider)
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0(provider, "_collection_map_latest.", ext))
  if (!file.exists(path)) {
    stop("Primo collection map artifact not found: ", path, call. = FALSE)
  }
  if (identical(format, "rds")) {
    readRDS(path)
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE)
  }
}

mp_write_primo_branch_item_map <- function(mapping,
                                           provider = "aul_primo",
                                           export_dir = .mp_default_export_dir(),
                                           timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                           write_latest = TRUE) {
  .mp_primo_config(provider)
  if (is.null(mapping$root_collection_id)) {
    stop("mapping must be produced by mp_map_primo_collection_branch_items().", call. = FALSE)
  }
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  stem <- paste0(provider, "_branch_item_map_", mapping$root_collection_id)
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
  for (name in names(csv_suffixes)) {
    .mp_write_csv(mapping[[name]], csv_paths[[name]])
  }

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
    latest_csv_paths = latest_csv_paths
  )
}

mp_read_primo_branch_item_map <- function(collection_id,
                                          provider = "aul_primo",
                                          export_dir = .mp_default_export_dir()) {
  .mp_primo_config(provider)
  path <- file.path(
    export_dir,
    paste0(provider, "_branch_item_map_", collection_id, "_latest.rds")
  )
  if (!file.exists(path)) {
    stop("Primo branch item map artifact not found: ", path, call. = FALSE)
  }
  readRDS(path)
}
