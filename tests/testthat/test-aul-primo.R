test_that("AUL collection tree URL targets the Primo collection endpoint", {
  url <- mp_aul_collection_tree_url()

  expect_match(url, "^https://aul[.]primo[.]exlibrisgroup[.]com/primaws/rest/priv/myaccount/collection[?]")
  expect_match(url, "inst=01AUL_INST", fixed = TRUE)
  expect_match(url, "vid=01AUL_INST%3AAUL", fixed = TRUE)
  expect_match(url, "name=get_collections", fixed = TRUE)
  expect_match(url, "useCache=true", fixed = TRUE)
})

test_that("AUL collectionDiscovery URLs can be parsed and rebuilt", {
  source_url <- paste0(
    "https://aul.primo.exlibrisgroup.com/discovery/collectionDiscovery?",
    "vid=01AUL_INST:AUL&collectionId=8161006700006836&lang=en"
  )

  parsed <- mp_parse_aul_collection_discovery_url(source_url)
  rebuilt <- mp_aul_collection_discovery_url(parsed$collection_id)
  pnxs <- mp_aul_pnxs_url(parsed$collection_id, offset = 50L, limit = 25L)
  advanced <- mp_aul_pnxs_url(
    parsed$collection_id,
    query = "cdparentid,exact,8161006700006836,AND;title,begins_with,a",
    q_include = "facet_searchcreationdate,exact,2004|,|facet_rtype,exact,books"
  )

  expect_equal(parsed$base_url, "https://aul.primo.exlibrisgroup.com")
  expect_equal(parsed$path, "/discovery/collectionDiscovery")
  expect_equal(parsed$vid, "01AUL_INST:AUL")
  expect_equal(parsed$collection_id, "8161006700006836")
  expect_match(rebuilt, "collectionId=8161006700006836", fixed = TRUE)
  expect_match(pnxs, "/primaws/rest/pub/pnxs?", fixed = TRUE)
  expect_match(pnxs, "offset=50", fixed = TRUE)
  expect_match(pnxs, "limit=25", fixed = TRUE)
  expect_match(pnxs, "q=cdparentid%2Cexact%2C8161006700006836", fixed = TRUE)
  expect_match(advanced, "title%2Cbegins_with%2Ca", fixed = TRUE)
  expect_match(advanced, "qInclude=facet_searchcreationdate%2Cexact%2C2004%7C%2C%7Cfacet_rtype%2Cexact%2Cbooks", fixed = TRUE)
})

test_that("AUL collection trees flatten into a stable parent-child map", {
  fixture <- list(
    data = list(
      collection = list(
        list(
          name = "Root",
          title = "Root title",
          description = "Top collection",
          items = "N",
          mms_id = "mms-root",
          library = list(value = "AUL", desc = "Air University Library"),
          pid = list(value = "root", link = "/alma/root"),
          thumbnail = "/discovery/img/root.jpg",
          sort_by = "title",
          collections = list(
            collection = list(
              list(
                name = "Child A",
                title = "Child A title",
                items = "Y",
                mms_id = "mms-a",
                library = list(value = "AUL", desc = "Air University Library"),
                pid = list(value = "a", link = "https://example.org/alma/a")
              ),
              list(
                name = "Child B",
                items = "N",
                mms_id = "mms-b",
                pid = list(value = "b"),
                collections = list(
                  collection = list(
                    name = "Grandchild",
                    title = "Grandchild title",
                    items = "Y",
                    mms_id = "mms-g",
                    pid = list(value = "g")
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  out <- mp_flatten_aul_collections(
    fixture,
    base_url = "https://aul.primo.exlibrisgroup.com",
    fetched_at = as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  )

  expect_equal(nrow(out), 4L)
  expect_equal(out$collection_id, c("root", "a", "b", "g"))
  expect_equal(out$parent_collection_id, c(NA_character_, "root", "root", "b"))
  expect_equal(out$collection_depth, c(0L, 1L, 1L, 2L))
  expect_equal(out$direct_child_count, c(2L, 0L, 1L, 0L))
  expect_equal(out$has_items, c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(out$collection_path[[4]], "Root title > Child B > Grandchild title")
  expect_equal(out$thumbnail_url[[1]], "https://aul.primo.exlibrisgroup.com/discovery/img/root.jpg")
  expect_equal(out$fetched_at_utc[[1]], "2026-01-01T00:00:00Z")
})

test_that("AUL branch extraction keeps the target and all descendants", {
  collections <- data.frame(
    collection_id = c("root", "a", "b", "g", "other"),
    parent_collection_id = c(NA_character_, "root", "root", "b", NA_character_),
    collection_depth = c(0L, 1L, 1L, 2L, 0L),
    collection_path = c("Root", "Root > A", "Root > B", "Root > B > G", "Other"),
    stringsAsFactors = FALSE
  )

  root_branch <- mp_aul_collection_branch(collections, "root")
  b_branch <- mp_aul_collection_branch(collections, "b")

  expect_equal(root_branch$collection_id, c("root", "a", "b", "g"))
  expect_equal(b_branch$collection_id, c("b", "g"))
})

test_that("AUL PNXS documents flatten into item metadata rows", {
  page <- list(
    info = list(total = 1, first = 1, last = 1),
    docs = list(
      list(
        context = "L",
        adaptor = "Local Search Engine",
        "@id" = "https://na91.alma.exlibrisgroup.com/primaws/rest/pub/pnxs/L/995",
        pnx = list(
          display = list(
            title = list("Example title "),
            mms = list("995"),
            creator = list("Author, Ada"),
            contributor = list("Contributor Org"),
            publisher = list("Publisher"),
            creationdate = list("2025"),
            language = list("eng"),
            type = list("book"),
            format = list("1 online resource", "text file PDF"),
            genre = list("Academic theses"),
            subject = list("Airpower", "Strategy"),
            description = list("Abstract text."),
            place = list("Maxwell AFB :")
          ),
          control = list(
            recordid = list("alma995"),
            sourcerecordid = list("995"),
            sourceid = "alma",
            sourcesystem = list("01AUL_INST")
          ),
          addata = list(
            notes = list("Includes bibliographical references."),
            oclcid = list("(ocolc)123")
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
    ),
    facets = list(
      list(
        name = "lang",
        values = list(list(value = "eng", count = "1"))
      )
    )
  )

  records <- mp_flatten_aul_pnxs_docs(page, "8161006700006836")
  facets <- mp_flatten_aul_pnxs_facets(page, "8161006700006836")
  fields <- mp_inventory_aul_pnxs_fields(page, "8161006700006836")

  expect_equal(nrow(records), 1L)
  expect_equal(records$record_id, "alma995")
  expect_equal(records$mms_id, "995")
  expect_equal(records$subjects, "Airpower; Strategy")
  expect_true(records$has_digital)
  expect_match(records$thumbnail_url, "https://aul.primo.exlibrisgroup.com/discovery/img/thumb.jpg", fixed = TRUE)
  expect_match(records$full_display_url, "docid=alma995", fixed = TRUE)
  expect_equal(facets$facet_name, "lang")
  expect_true("pnx.display.title.[1]" %in% fields$field_path)
})

test_that("AUL record-detail searches request delivery-enriched PNXS JSON", {
  url <- mp_aul_record_search_url(record_id = "alma9912345670006836")

  expect_match(url, "q=any%2Ccontains%2C9912345670006836", fixed = TRUE)
  expect_match(url, "skipDelivery=N", fixed = TRUE)
  expect_match(url, "rtaLinks=true", fixed = TRUE)
})

test_that("AUL record delivery and links flatten into stable tables", {
  fixture <- jsonlite::fromJSON(
    test_path("fixtures", "aul-record-detail.json"),
    simplifyVector = FALSE
  )

  delivery <- mp_flatten_aul_record_delivery(fixture)
  links <- mp_flatten_aul_delivery_links(fixture)

  expect_equal(delivery$record_id, "alma9912345670006836")
  expect_true(delivery$delivery_has_digital)
  expect_equal(delivery$delivery_access_status, "digital_candidate_unresolved")
  expect_match(delivery$delivery_candidate_url, "/view/delivery/01AUL_INST/9912345670006836", fixed = TRUE)
  expect_match(delivery$thumbnail_candidate_url, "/view/delivery/thumbnail/01AUL_INST/9912345670006836", fixed = TRUE)
  expect_equal(nrow(links), 1L)
  expect_equal(links$link_code, "OVP")
  expect_false(links$is_online)
})

test_that("AUL normalized metadata deduplicates rows and keeps provenance", {
  items <- data.frame(
    provider_id = "aul_primo",
    collection_id = c("a", "a", "b"),
    collection_title = c("A", "A", "B"),
    collection_path = c("Root > A", "Root > A", "Root > B"),
    result_rank = c(2L, 1L, 1L),
    record_id = c("alma1", "alma1", "alma2"),
    mms_id = c("1", "1", "2"),
    title = c("First", "First", "Second"),
    creator = c(NA, "Author", "Other"),
    creation_date = c("2020", "2020", "March 1957"),
    resource_type = "book",
    has_digital = c(TRUE, TRUE, FALSE),
    pnx_api_id = paste0(
      "https://na91.alma.exlibrisgroup.com/primaws/rest/pub/pnxs/L/",
      c("1", "1", "2")
    ),
    stringsAsFactors = FALSE
  )

  normalized <- mp_normalize_aul_metadata(items)
  audit <- mp_audit_aul_metadata(items)

  expect_equal(nrow(normalized), 2L)
  expect_equal(normalized$creator[normalized$record_id == "alma1"], "Author")
  expect_equal(normalized$source_row_count[normalized$record_id == "alma1"], 2L)
  expect_equal(normalized$creation_year, c(2020L, 1957L))
  expect_equal(nrow(audit$duplicates), 1L)
  expect_equal(
    audit$summary$value[audit$summary$metric == "duplicate_or_overlap_rows"],
    1
  )
})

test_that("AUL normalized incremental merges prefer non-empty updates", {
  existing <- data.frame(
    provider_id = "aul_primo",
    record_id = c("alma1", "alma2"),
    native_id = c("1", "2"),
    title = c("Old title", "Keep"),
    creator = c("Old author", "Second author"),
    stringsAsFactors = FALSE
  )
  updates <- data.frame(
    provider_id = "aul_primo",
    record_id = c("alma1", "alma3"),
    native_id = c("1", "3"),
    title = c("New title", "Added"),
    creator = c(NA, "Third author"),
    stringsAsFactors = FALSE
  )

  merged <- mp_merge_aul_normalized_metadata(existing, updates)

  expect_equal(nrow(merged), 3L)
  expect_equal(merged$title[merged$record_id == "alma1"], "New title")
  expect_equal(merged$creator[merged$record_id == "alma1"], "Old author")
})

test_that("AUL stratified samples cover collection, decade, and type", {
  items <- data.frame(
    record_id = paste0("alma", 1:8),
    mms_id = as.character(1:8),
    collection_title = rep(c("A", "B"), each = 4L),
    resource_type = rep(c("book", "dissertation"), 4L),
    creation_date = rep(c("1995", "2005"), 4L),
    sort_creation_date = rep(c("1995", "2005"), 4L),
    result_rank = 1:8,
    has_digital = TRUE,
    stringsAsFactors = FALSE
  )

  sample <- mp_stratify_aul_record_sample(items, n_per_stratum = 1L)

  expect_equal(nrow(sample), 4L)
  expect_equal(length(unique(sample$sample_collection)), 2L)
  expect_equal(length(unique(sample$sample_decade)), 2L)
  expect_equal(length(unique(sample$sample_resource_type)), 2L)
})

test_that("AUL V1 exports a stable versioned record contract", {
  items <- data.frame(
    provider_id = "aul_primo",
    record_id = c("alma1", "alma1", "alma2"),
    mms_id = c("1", "1", "2"),
    title = c("First", "First", "Second"),
    creator = c("Author", "Author", "Other"),
    creation_date = c("2020", "2020", "March 1957"),
    collection_id = c("a", "a", "b"),
    collection_title = c("A", "A", "B"),
    collection_path = c("Root > A", "Root > A", "Root > B"),
    has_digital = c(TRUE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  export_dir <- file.path(tempdir(), "aul-v1")

  records <- mp_prepare_aul_v1(items)
  result <- mp_write_aul_v1(
    records,
    export_dir = export_dir,
    timestamp = "20260101_000000"
  )
  read_back <- mp_read_aul_v1(export_dir)

  expect_equal(nrow(records), 2L)
  expect_true(all(records$schema_version == "aul_v1"))
  expect_true(all(records$dataset_id == "aul_air_university_research"))
  expect_equal(records$provider_id_type, c("alma_mms_id", "alma_mms_id"))
  expect_equal(records$provider_record_id, c("1", "2"))
  expect_equal(
    records$military_id,
    c("mil_aul_primo_alma_mms_id_1", "mil_aul_primo_alma_mms_id_2")
  )
  expect_equal(read_back, records)
  expect_true(file.exists(result$schema_path))
  expect_equal(
    result$summary$value[result$summary$metric == "collections"],
    "2"
  )
})

test_that("AUL raw cache index reads sidecar metadata", {
  cache_dir <- file.path(tempdir(), "aul-raw-cache-index")
  paths <- .mp_aul_cache_paths("https://example.org/record", cache_dir)
  writeLines("{}", paths$json, useBytes = TRUE)
  saveRDS(
    data.frame(
      cache_key = paths$key,
      url = "https://example.org/record",
      cache_path = paths$json,
      fetched_at_utc = "2026-01-01T00:00:00Z",
      bytes = file.info(paths$json)$size,
      cache_exists = TRUE,
      stringsAsFactors = FALSE
    ),
    paths$meta
  )

  index <- mp_aul_raw_cache_index(cache_dir)

  expect_equal(nrow(index), 1L)
  expect_equal(index$url, "https://example.org/record")
  expect_true(index$cache_exists)
})

test_that("AUL collection page maps can be built without live item fetching", {
  collection_url <- paste0(
    "https://aul.primo.exlibrisgroup.com/discovery/collectionDiscovery?",
    "vid=01AUL_INST:AUL&collectionId=root&lang=en"
  )
  collections <- data.frame(
    provider_id = "aul_primo",
    collection_id = c("root", "a", "b", "g", "other"),
    collection_mms_id = c("mms-root", "mms-a", "mms-b", "mms-g", "mms-other"),
    parent_collection_id = c(NA_character_, "root", "root", "b", NA_character_),
    collection_depth = c(0L, 1L, 1L, 2L, 0L),
    sibling_order = c(1L, 1L, 2L, 1L, 2L),
    collection_path = c("Root", "Root > A", "Root > B", "Root > B > G", "Other"),
    collection_title = c("Root", "A", "B", "G", "Other"),
    collection_name = c("Root", "A", "B", "G", "Other"),
    collection_description = NA_character_,
    has_items = c(TRUE, TRUE, FALSE, TRUE, FALSE),
    raw_items_flag = c("Y", "Y", "N", "Y", "N"),
    direct_child_count = c(2L, 0L, 1L, 0L, 0L),
    library_code = "AUL",
    library_name = "Air University Library",
    thumbnail_url = NA_character_,
    item_image_url = NA_character_,
    alma_collection_url = NA_character_,
    sort_by = NA_character_,
    exhibition_name = NA_character_,
    exhibition_url = NA_character_,
    fetched_at_utc = "2026-01-01T00:00:00Z",
    stringsAsFactors = FALSE
  )
  export_dir <- file.path(tempdir(), "aul-primo-page-map")

  mapping <- mp_map_aul_collection_page(
    collection_url,
    collection_map = collections,
    fetch_items = FALSE
  )
  result <- mp_write_aul_collection_page_map(
    mapping,
    export_dir = export_dir,
    timestamp = "20260101_000000",
    write_latest = TRUE
  )
  read_back <- mp_read_aul_collection_page_map("root", export_dir = export_dir)

  expect_equal(mapping$summary$value[mapping$summary$metric == "direct_child_collections"], "2")
  expect_equal(nrow(mapping$collection_branch), 4L)
  expect_true("direct_items_pnxs_api" %in% mapping$endpoints$endpoint_name)
  expect_true(file.exists(result$rds_path))
  expect_equal(read_back$parsed_url$collection_id, "root")
})

test_that("AUL branch item maps aggregate item-bearing collections", {
  branch <- data.frame(
    provider_id = "aul_primo",
    collection_id = c("root", "a", "b", "g"),
    collection_mms_id = c("mms-root", "mms-a", "mms-b", "mms-g"),
    parent_collection_id = c(NA_character_, "root", "root", "b"),
    collection_depth = c(0L, 1L, 1L, 2L),
    sibling_order = c(1L, 1L, 2L, 1L),
    collection_path = c("Root", "Root > A", "Root > B", "Root > B > G"),
    collection_title = c("Root", "A", "B", "G"),
    collection_name = c("Root", "A", "B", "G"),
    collection_description = NA_character_,
    has_items = c(TRUE, TRUE, FALSE, TRUE),
    raw_items_flag = c("Y", "Y", "N", "Y"),
    direct_child_count = c(2L, 0L, 1L, 0L),
    library_code = "AUL",
    library_name = "Air University Library",
    thumbnail_url = NA_character_,
    item_image_url = NA_character_,
    alma_collection_url = NA_character_,
    sort_by = NA_character_,
    exhibition_name = NA_character_,
    exhibition_url = NA_character_,
    fetched_at_utc = "2026-01-01T00:00:00Z",
    stringsAsFactors = FALSE
  )
  page_map <- list(
    root_collection_id = "root",
    target_url = "https://aul.primo.exlibrisgroup.com/discovery/collectionDiscovery?collectionId=root",
    parsed_url = data.frame(
      base_url = "https://aul.primo.exlibrisgroup.com",
      path = "/discovery/collectionDiscovery",
      vid = "01AUL_INST:AUL",
      collection_id = "root",
      lang = "en",
      stringsAsFactors = FALSE
    ),
    target_collection = branch[branch$collection_id == "root", , drop = FALSE],
    collection_branch = branch
  )
  fake_fetcher <- function(collection_id, ...) {
    if (identical(collection_id, "g")) {
      stop("simulated PNXS failure")
    }
    total <- if (identical(collection_id, "root")) 2L else 1L
    list(
      collection_id = collection_id,
      total = total,
      records = data.frame(
        provider_id = "aul_primo",
        collection_id = collection_id,
        result_rank = 1L,
        record_id = paste0("alma-", collection_id),
        mms_id = paste0("mms-", collection_id),
        title = paste("Title", collection_id),
        stringsAsFactors = FALSE
      ),
      facets = data.frame(
        collection_id = collection_id,
        facet_name = "lang",
        facet_value = "eng",
        count = 1L,
        stringsAsFactors = FALSE
      ),
      pages = data.frame(
        collection_id = collection_id,
        page = 1L,
        offset = 0L,
        limit = 50L,
        total = total,
        docs = 1L,
        first = 1L,
        last = 1L,
        stringsAsFactors = FALSE
      ),
      field_inventory = data.frame(
        collection_id = collection_id,
        field_path = "pnx.display.title.[1]",
        n_docs = 1L,
        stringsAsFactors = FALSE
      )
    )
  }
  export_dir <- file.path(tempdir(), "aul-primo-branch-items")

  mapping <- mp_map_aul_collection_branch_items(
    collection_page_map = page_map,
    fetcher = fake_fetcher
  )
  result <- mp_write_aul_branch_item_map(
    mapping,
    export_dir = export_dir,
    timestamp = "20260101_000000",
    write_latest = TRUE
  )
  read_back <- mp_read_aul_branch_item_map("root", export_dir = export_dir)

  expect_equal(nrow(mapping$collections_attempted), 3L)
  expect_equal(nrow(mapping$items), 2L)
  expect_equal(mapping$collection_totals$status, c("ok", "ok", "error"))
  expect_equal(mapping$collection_totals$unique_records, c(1L, 1L, NA_integer_))
  expect_equal(mapping$collection_totals$record_id_gap, c(1L, 0L, NA_integer_))
  expect_equal(
    mapping$summary$value[mapping$summary$metric == "total_items_reported"],
    "3"
  )
  expect_equal(
    mapping$summary$value[mapping$summary$metric == "record_id_gap"],
    "1"
  )
  expect_true(file.exists(result$rds_path))
  expect_equal(read_back$root_collection_id, "root")
})

test_that("AUL collection maps can be written and read as latest artifacts", {
  collections <- data.frame(
    provider_id = "aul_primo",
    collection_id = c("root", "child"),
    collection_mms_id = c("mms-root", "mms-child"),
    parent_collection_id = c(NA_character_, "root"),
    collection_depth = c(0L, 1L),
    sibling_order = c(1L, 1L),
    collection_path = c("Root", "Root > Child"),
    collection_title = c("Root", "Child"),
    collection_name = c("Root", "Child"),
    collection_description = c(NA_character_, NA_character_),
    has_items = c(FALSE, TRUE),
    raw_items_flag = c("N", "Y"),
    direct_child_count = c(1L, 0L),
    library_code = c("AUL", "AUL"),
    library_name = c("Air University Library", "Air University Library"),
    thumbnail_url = c(NA_character_, NA_character_),
    item_image_url = c(NA_character_, NA_character_),
    alma_collection_url = c(NA_character_, NA_character_),
    sort_by = c(NA_character_, NA_character_),
    exhibition_name = c(NA_character_, NA_character_),
    exhibition_url = c(NA_character_, NA_character_),
    fetched_at_utc = c("2026-01-01T00:00:00Z", "2026-01-01T00:00:00Z"),
    stringsAsFactors = FALSE
  )
  export_dir <- file.path(tempdir(), "aul-primo-map")

  result <- mp_write_aul_collection_map(
    collections,
    export_dir = export_dir,
    timestamp = "20260101_000000",
    write_latest = TRUE
  )
  read_back <- mp_read_aul_collection_map(export_dir = export_dir)

  expect_true(file.exists(result$csv_path))
  expect_true(file.exists(result$rds_path))
  expect_true(file.exists(result$summary_path))
  expect_equal(read_back, collections)
  expect_equal(
    result$summary$value[result$summary$metric == "item_bearing_collections"],
    1L
  )
})
