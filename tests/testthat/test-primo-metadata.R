test_that("Primo URL helpers use provider configuration", {
  tree_url <- mp_primo_collection_tree_url("usmcu_primo")
  collection_url <- mp_primo_collection_discovery_url(
    "8146690000005241",
    provider = "usmcu_primo"
  )
  pnxs_url <- mp_primo_pnxs_url(
    "8181258950005241",
    provider = "usmcu_primo",
    offset = 50L,
    limit = 25L
  )
  record_url <- mp_primo_record_discovery_url(
    "alma991003735899105241",
    provider = "usmcu_primo"
  )
  parsed <- mp_parse_primo_collection_discovery_url(collection_url)

  expect_match(tree_url, "^https://usmc[.]primo[.]exlibrisgroup[.]com/primaws/rest/priv/myaccount/collection[?]")
  expect_match(tree_url, "inst=01USMCU_INST", fixed = TRUE)
  expect_match(tree_url, "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
  expect_match(collection_url, "https://usmc.primo.exlibrisgroup.com/discovery/collectionDiscovery", fixed = TRUE)
  expect_match(collection_url, "collectionId=8146690000005241", fixed = TRUE)
  expect_match(pnxs_url, "inst=01USMCU_INST", fixed = TRUE)
  expect_match(pnxs_url, "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
  expect_match(pnxs_url, "q=cdparentid%2Cexact%2C8181258950005241", fixed = TRUE)
  expect_match(record_url, "docid=alma991003735899105241", fixed = TRUE)
  expect_match(record_url, "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
  expect_equal(parsed$provider_id, "usmcu_primo")
})

test_that("Primo collection trees flatten with provider-specific collection URLs", {
  tree <- list(
    data = list(
      collection = list(
        list(
          name = "MCU Student Papers",
          title = "MCU Student Papers",
          items = "N",
          mms_id = "991003575599805241",
          pid = list(value = "8146690000005241"),
          collections = list(
            collection = list(
              list(
                name = "CSC Student Papers Collection",
                title = "CSC Student Papers Collection",
                items = "Y",
                mms_id = "991003575899805241",
                pid = list(value = "8145490000005241")
              )
            )
          )
        )
      )
    )
  )

  collections <- mp_flatten_primo_collections(
    tree,
    provider = "usmcu_primo",
    fetched_at = as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  )

  expect_equal(collections$provider_id, c("usmcu_primo", "usmcu_primo"))
  expect_equal(collections$collection_id, c("8146690000005241", "8145490000005241"))
  expect_match(
    collections$collection_url[[2L]],
    "https://usmc.primo.exlibrisgroup.com/discovery/collectionDiscovery",
    fixed = TRUE
  )
  expect_match(collections$collection_url[[2L]], "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
})

test_that("Primo item fetches can read USMCU PNXS metadata from provider cache", {
  cache_dir <- file.path(tempdir(), "usmcu-primo-cache")
  url <- mp_primo_pnxs_url(
    "8181258950005241",
    provider = "usmcu_primo",
    offset = 0L,
    limit = 50L
  )
  paths <- .mp_aul_cache_paths(url, cache_dir)
  page <- list(
    info = list(total = 1, first = 1, last = 1),
    docs = list(
      list(
        context = "L",
        adaptor = "Local Search Engine",
        "@id" = "https://na91.alma.exlibrisgroup.com/primaws/rest/pub/pnxs/L/991003735899105241",
        pnx = list(
          display = list(
            source = list("alma"),
            type = list("STUDENT_PAPER"),
            language = list("eng"),
            title = list("SOF Serving at the Nexus of Great Power Competition and Conflict."),
            format = list("31 pages, 780.4 KB PDF"),
            identifier = list("$$Cdcidentifier$$Vfile://CSC_2025_Dudeck_BJ.pdf"),
            creationdate = list("2025"),
            creator = list("Dudeck, Brendan J. (Major)"),
            publisher = list("Quantico, Virginia. Marine Corps University, Command and Staff College (CSC)."),
            description = list("Example abstract."),
            mms = list("991003735899105241"),
            subject = list("Great powers", "Special operations")
          ),
          control = list(
            recordid = list("alma991003735899105241"),
            sourcerecordid = list("991003735899105241"),
            sourceid = "alma",
            sourcesystem = list("01USMCU_INST")
          ),
          sort = list(creationdate = list("2025"))
        ),
        thumbnailForCD = list(
          hasD = TRUE,
          link = list(
            list(
              linkType = "thumbnail",
              linkURL = "/discovery/img/thumb.jpg"
            )
          )
        )
      )
    )
  )
  jsonlite::write_json(page, paths$json, auto_unbox = TRUE)

  result <- mp_fetch_primo_collection_items(
    "8181258950005241",
    provider = "usmcu_primo",
    page_size = 50L,
    max_pages = 1L,
    cache_dir = cache_dir
  )

  expect_equal(result$total, 1L)
  expect_equal(nrow(result$records), 1L)
  expect_equal(result$records$provider_id, "usmcu_primo")
  expect_equal(result$records$mms_id, "991003735899105241")
  expect_equal(result$records$resource_type, "STUDENT_PAPER")
  expect_true(result$records$has_digital)
  expect_match(result$records$full_display_url, "https://usmc.primo.exlibrisgroup.com/discovery/fulldisplay", fixed = TRUE)
  expect_match(result$records$full_display_url, "vid=01USMCU_INST%3AUSMC", fixed = TRUE)
  expect_equal(result$pages$cache_status, "hit")
})

test_that("Primo item fetches can target USMCU MCUPapers search scope", {
  cache_dir <- file.path(tempdir(), "usmcu-primo-search-cache")
  url <- mp_primo_pnxs_url(
    "MCUPapers",
    provider = "usmcu_primo",
    offset = 0L,
    limit = 50L,
    scope = "MCUPapers",
    tab = "mcustp",
    query = "any,contains,the"
  )
  paths <- .mp_aul_cache_paths(url, cache_dir)
  page <- list(
    info = list(total = 1, first = 1, last = 1),
    docs = list(
      list(
        context = "L",
        adaptor = "Local Search Engine",
        "@id" = "https://na91.alma.exlibrisgroup.com/primaws/rest/pub/pnxs/L/991003780386405241",
        pnx = list(
          display = list(
            source = list("alma"),
            type = list("STUDENT_PAPER"),
            language = list("eng"),
            title = list("Example MCU search-scope paper"),
            creationdate = list("2024"),
            creator = list("Author, Example"),
            mms = list("991003780386405241")
          ),
          control = list(
            recordid = list("alma991003780386405241"),
            sourcerecordid = list("991003780386405241"),
            sourceid = "alma",
            sourcesystem = list("01USMCU_INST")
          ),
          sort = list(creationdate = list("2024"))
        ),
        thumbnailForCD = list(hasD = TRUE)
      )
    )
  )
  jsonlite::write_json(page, paths$json, auto_unbox = TRUE)

  result <- mp_fetch_primo_collection_items(
    "MCUPapers",
    provider = "usmcu_primo",
    page_size = 50L,
    max_pages = 1L,
    scope = "MCUPapers",
    tab = "mcustp",
    query = "any,contains,the",
    cache_dir = cache_dir
  )

  expect_equal(result$total, 1L)
  expect_equal(result$records$provider_id, "usmcu_primo")
  expect_equal(result$records$collection_id, "MCUPapers")
  expect_match(result$pages$request_url, "scope=MCUPapers", fixed = TRUE)
  expect_match(result$pages$request_url, "tab=mcustp", fixed = TRUE)
  expect_equal(result$pages$cache_status, "hit")
})

test_that("Primo collection pages can be mapped from existing USMCU collection maps", {
  collection_url <- mp_primo_collection_discovery_url(
    "8146690000005241",
    provider = "usmcu_primo"
  )
  collection_map <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = c("8146690000005241", "8145490000005241"),
    collection_mms_id = c("991003575599805241", "991003575899805241"),
    parent_collection_id = c(NA_character_, "8146690000005241"),
    collection_depth = c(0L, 1L),
    sibling_order = c(1L, 1L),
    collection_path = c("MCU Student Papers", "MCU Student Papers > CSC Student Papers Collection"),
    collection_title = c("MCU Student Papers", "CSC Student Papers Collection"),
    collection_name = c("MCU Student Papers", "CSC Student Papers Collection"),
    collection_description = NA_character_,
    has_items = c(FALSE, TRUE),
    raw_items_flag = c("N", "Y"),
    direct_child_count = c(1L, 0L),
    library_code = "MCRL",
    library_name = "Marine Corps Research Library",
    thumbnail_url = NA_character_,
    item_image_url = NA_character_,
    alma_collection_url = NA_character_,
    sort_by = NA_character_,
    exhibition_name = NA_character_,
    exhibition_url = NA_character_,
    fetched_at_utc = "2026-01-01T00:00:00Z",
    stringsAsFactors = FALSE
  )

  mapping <- mp_map_primo_collection_page(
    collection_url,
    provider = "usmcu_primo",
    collection_map = collection_map,
    fetch_items = FALSE
  )

  expect_equal(mapping$provider_id, "usmcu_primo")
  expect_equal(mapping$target_collection$provider_id, "usmcu_primo")
  expect_equal(nrow(mapping$direct_children), 1L)
  expect_equal(mapping$parsed_url$provider_id, "usmcu_primo")
  expect_true("direct_items_pnxs_api" %in% mapping$endpoints$endpoint_name)
  expect_match(
    mapping$endpoints$url[mapping$endpoints$endpoint_name == "direct_items_pnxs_api"],
    "https://usmc.primo.exlibrisgroup.com/primaws/rest/pub/pnxs",
    fixed = TRUE
  )
})

test_that("Primo collection and branch maps write provider-specific artifacts", {
  export_dir <- file.path(tempdir(), "primo-map-writers")
  collections <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = c("root", "child"),
    collection_mms_id = c("mms-root", "mms-child"),
    parent_collection_id = c(NA_character_, "root"),
    collection_depth = c(0L, 1L),
    sibling_order = c(1L, 1L),
    collection_path = c("Root", "Root > Child"),
    collection_title = c("Root", "Child"),
    collection_name = c("Root", "Child"),
    collection_description = NA_character_,
    has_items = c(FALSE, TRUE),
    raw_items_flag = c("N", "Y"),
    direct_child_count = c(1L, 0L),
    library_code = "MCRL",
    library_name = "Marine Corps Research Library",
    thumbnail_url = NA_character_,
    item_image_url = NA_character_,
    alma_collection_url = NA_character_,
    sort_by = NA_character_,
    exhibition_name = NA_character_,
    exhibition_url = NA_character_,
    fetched_at_utc = "2026-01-01T00:00:00Z",
    collection_url = NA_character_,
    stringsAsFactors = FALSE
  )
  branch <- list(
    root_collection_id = "root",
    target_url = "https://usmc.primo.exlibrisgroup.com/discovery/collectionDiscovery?collectionId=root",
    target_collection = collections[1, , drop = FALSE],
    collection_branch = collections,
    collections_attempted = collections[2, , drop = FALSE],
    collection_totals = data.frame(
      root_collection_id = "root",
      collection_id = "child",
      collection_title = "Child",
      collection_path = "Root > Child",
      parent_collection_id = "root",
      collection_depth = 1L,
      has_items = TRUE,
      total_reported = 1L,
      fetched = 1L,
      unique_records = 1L,
      blank_record_ids = 0L,
      duplicate_or_overlap_rows = 0L,
      record_id_gap = 0L,
      pages = 1L,
      status = "ok",
      error = NA_character_,
      stringsAsFactors = FALSE
    ),
    items = data.frame(provider_id = "usmcu_primo", record_id = "alma1", stringsAsFactors = FALSE),
    facets = .mp_aul_empty_facets(),
    pages = .mp_aul_empty_pages(),
    field_inventory = .mp_aul_empty_field_inventory(),
    partitions = .mp_aul_empty_partitions(),
    summary = data.frame(metric = "root_collection_id", value = "root", stringsAsFactors = FALSE)
  )

  collection_result <- mp_write_primo_collection_map(
    collections,
    provider = "usmcu_primo",
    export_dir = export_dir,
    timestamp = "20260101_000000"
  )
  branch_result <- mp_write_primo_branch_item_map(
    branch,
    provider = "usmcu_primo",
    export_dir = export_dir,
    timestamp = "20260101_000000"
  )
  read_collections <- mp_read_primo_collection_map("usmcu_primo", export_dir = export_dir)
  read_branch <- mp_read_primo_branch_item_map("root", provider = "usmcu_primo", export_dir = export_dir)

  expect_true(file.exists(collection_result$latest_rds))
  expect_true(file.exists(branch_result$latest_rds))
  expect_match(basename(collection_result$rds_path), "^usmcu_primo_collection_map_")
  expect_match(basename(branch_result$rds_path), "^usmcu_primo_branch_item_map_root_")
  expect_equal(read_collections, collections)
  expect_equal(read_branch$root_collection_id, "root")
})

test_that("Primo all-collection mapper builds a synthetic full-tree scope", {
  collection_map <- data.frame(
    provider_id = "aul_primo",
    collection_id = c("root", "child"),
    collection_mms_id = c("mms-root", "mms-child"),
    parent_collection_id = c(NA_character_, "root"),
    collection_depth = c(0L, 1L),
    sibling_order = c(1L, 1L),
    collection_path = c("Root", "Root > Child"),
    collection_title = c("Root", "Child"),
    collection_name = c("Root", "Child"),
    collection_description = NA_character_,
    has_items = c(FALSE, TRUE),
    raw_items_flag = c("N", "Y"),
    direct_child_count = c(1L, 0L),
    library_code = "AUL",
    library_name = "Air University Library",
    thumbnail_url = NA_character_,
    item_image_url = NA_character_,
    alma_collection_url = NA_character_,
    sort_by = NA_character_,
    exhibition_name = NA_character_,
    exhibition_url = NA_character_,
    fetched_at_utc = "2026-01-01T00:00:00Z",
    collection_url = NA_character_,
    stringsAsFactors = FALSE
  )
  fake_fetcher <- function(collection_id, page_size, max_pages, base_url, vid,
                           inst, lang, timeout, sleep, verbose, ...) {
    records <- .mp_aul_empty_item_records()
    records[1L, ] <- NA
    records$provider_id <- "aul_primo"
    records$collection_id <- collection_id
    records$record_id <- "alma991"
    records$mms_id <- "991"
    records$title <- "Example AUL item"
    records$has_digital <- TRUE
    list(
      collection_id = collection_id,
      total = 1L,
      records = records,
      facets = .mp_aul_empty_facets(),
      field_inventory = .mp_aul_empty_field_inventory(),
      pages = .mp_aul_empty_pages(),
      partitions = .mp_aul_empty_partitions(),
      status = "ok"
    )
  }

  mapping <- mp_map_primo_all_collection_items(
    provider = "aul_primo",
    collection_map = collection_map,
    partitioned = FALSE,
    progress = FALSE,
    fetcher = fake_fetcher
  )

  expect_equal(mapping$root_collection_id, "aul_primo_all_collections")
  expect_equal(mapping$target_collection$collection_title, "Air University Library Primo all collections")
  expect_equal(nrow(mapping$collections_attempted), 1L)
  expect_equal(mapping$collection_totals$collection_id, "child")
  expect_equal(mapping$items$root_collection_id, "aul_primo_all_collections")
})

test_that("Primo provider assignment preserves empty record frames", {
  fetch_result <- list(
    collection_id = "empty",
    total = 0L,
    records = data.frame(
      provider_id = character(),
      collection_id = character(),
      stringsAsFactors = FALSE
    )
  )

  provider_setter <- getFromNamespace(".mp_primo_set_result_provider", "militaRy")
  out <- provider_setter(fetch_result, "usmcu_primo")

  expect_equal(nrow(out$records), 0L)
  expect_equal(out$provider_id, "usmcu_primo")
  expect_equal(out$records$provider_id, character())
})
