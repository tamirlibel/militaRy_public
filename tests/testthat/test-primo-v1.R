test_that("USMCU V1 preparation creates provider-specific stable record IDs", {
  items <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = "8181258950005241",
    collection_title = "CSC Student Papers AY 2025",
    collection_path = "MCU Student Papers > CSC Student Papers Collection > CSC Student Papers AY 2025",
    result_rank = 1L,
    record_id = "alma991003735899105241",
    mms_id = "991003735899105241",
    title = "SOF Serving at the Nexus of Great Power Competition and Conflict.",
    creator = "Dudeck, Brendan J. (Major)",
    publisher = "Quantico, Virginia. Marine Corps University, Command and Staff College (CSC).",
    creation_date = "2025",
    sort_creation_date = "2025",
    language = "eng",
    resource_type = "STUDENT_PAPER",
    format = "31 pages, 780.4 KB PDF",
    subjects = "Great powers; Special operations",
    description = "Example abstract.",
    has_digital = TRUE,
    pnx_api_id = "https://na91.alma.exlibrisgroup.com/primaws/rest/pub/pnxs/L/991003735899105241",
    full_display_url = "https://usmc.primo.exlibrisgroup.com/discovery/fulldisplay?docid=alma991003735899105241",
    stringsAsFactors = FALSE
  )

  records <- mp_prepare_usmcu_v1(items)

  expect_equal(nrow(records), 1L)
  expect_equal(records$schema_version, "usmcu_v1")
  expect_equal(records$dataset_id, "usmcu_student_papers")
  expect_equal(records$provider_id, "usmcu_primo")
  expect_equal(records$provider_record_id, "991003735899105241")
  expect_equal(records$provider_id_type, "alma_mms_id")
  expect_equal(
    records$military_id,
    "mil_usmcu_primo_alma_mms_id_991003735899105241"
  )
  expect_equal(records$creation_year, 2025L)
  expect_match(records$delivery_candidate_url, "/view/delivery/01USMCU_INST/991003735899105241", fixed = TRUE)
  expect_match(records$thumbnail_url, "/view/delivery/thumbnail/01USMCU_INST/991003735899105241", fixed = TRUE)
})

test_that("Primo V1 writer and generic reader support USMCU artifacts", {
  export_dir <- file.path(tempdir(), "usmcu-v1")
  items <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = "8147040000005241",
    collection_title = "Marine Corps War College Student Papers",
    collection_path = "MCU Student Papers > Marine Corps War College Student Papers",
    record_id = "alma991111111111105241",
    mms_id = "991111111111105241",
    title = "Example MCWAR paper",
    creator = "Author, Ada",
    creation_date = "2014",
    sort_creation_date = "2014",
    resource_type = "STUDENT_PAPER",
    has_digital = FALSE,
    stringsAsFactors = FALSE
  )

  result <- mp_write_usmcu_v1(
    items,
    export_dir = export_dir,
    timestamp = "20260101_000000"
  )
  read_direct <- mp_read_usmcu_v1(export_dir)
  read_generic <- mp_read_collection("usmcu_student_papers", export_dir = export_dir)

  expect_true(file.exists(result$rds_path))
  expect_true(file.exists(result$latest$rds))
  expect_equal(read_direct, result$records)
  expect_equal(read_generic, result$records)
  expect_equal(result$summary$value[result$summary$metric == "schema_version"], "usmcu_v1")
  expect_equal(result$summary$value[result$summary$metric == "records"], "1")
})

test_that("USMCU four-school V1 writer and reader use a separate artifact", {
  export_dir <- file.path(tempdir(), "usmcu-four-school-v1")
  items <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = "8145489990005241",
    root_collection_id = "8145489990005241",
    collection_title = "School of Advanced Warfighting Student Papers",
    collection_path = "USMCU four school collections > SAW",
    record_id = "alma991222222222105241",
    mms_id = "991222222222105241",
    title = "Example SAW paper",
    creator = "Author, Grace",
    creation_date = "2023",
    sort_creation_date = "2023",
    resource_type = "STUDENT_PAPER",
    has_digital = TRUE,
    stringsAsFactors = FALSE
  )

  result <- mp_write_usmcu_four_school_collections_v1(
    items,
    export_dir = export_dir,
    timestamp = "20260101_000000"
  )
  read_direct <- mp_read_usmcu_four_school_collections_v1(export_dir)
  read_generic <- mp_read_collection("usmcu_four_school_collections", export_dir = export_dir)

  expect_true(file.exists(file.path(export_dir, "usmcu_four_school_collections_v1_latest.rds")))
  expect_false(file.exists(file.path(export_dir, "usmcu_v1_latest.rds")))
  expect_equal(read_direct, result$records)
  expect_equal(read_generic, result$records)
  expect_equal(unique(result$records$dataset_id), "usmcu_four_school_collections")
})

test_that("USMCU metadata superset reader expands Primo rows and preserves inventory rows", {
  export_dir <- file.path(tempdir(), "usmcu-superset")
  items <- data.frame(
    provider_id = "usmcu_primo",
    collection_id = "8147040000005241",
    collection_title = "Marine Corps War College Student Papers",
    collection_path = "MCU Student Papers > Marine Corps War College Student Papers",
    record_id = "alma991111111111105241",
    mms_id = "991111111111105241",
    title = "Example MCWAR paper",
    creator = "Author, Ada",
    creation_date = "2014",
    sort_creation_date = "2014",
    resource_type = "STUDENT_PAPER",
    has_digital = TRUE,
    stringsAsFactors = FALSE
  )
  v1 <- mp_write_usmcu_v1(items, export_dir = export_dir, timestamp = "20260101_000000")
  raw <- data.frame(
    military_id = c(v1$records$military_id, "mil_usmcu_inventory_inventory_record_box_1"),
    provider_id = c("usmcu_primo", "usmcu_inventory"),
    provider_record_id = c(v1$records$provider_record_id, "box_1"),
    provider_id_type = c("alma_mms_id", "inventory_record"),
    source_type = c("primo", "libguides_inventory"),
    inventory_source = c(NA_character_, "EWS inventory"),
    matched_primo_military_id = c(v1$records$military_id, NA_character_),
    title = c(v1$records$title, "Inventory-only paper"),
    creator = c(v1$records$creator, "Student, Example"),
    year = c(v1$records$creation_year, 1935L),
    has_digital_claim = c(TRUE, TRUE),
    delivery_candidate_url = c(v1$records$delivery_candidate_url, NA_character_),
    full_record_url = c(v1$records$full_record_url, NA_character_),
    raw_entry = c(NA_character_, "Box 1 example"),
    stringsAsFactors = FALSE
  )
  saveRDS(raw, file.path(export_dir, "usmcu_metadata_superset_latest.rds"))

  out <- mp_read_collection("usmcu_metadata_superset", export_dir = export_dir)

  expect_equal(nrow(out), 2L)
  expect_setequal(out$provider_id, c("usmcu_primo", "usmcu_non_primo"))
  expect_true(all(c("record_id", "native_id", "delivery_candidate_url") %in% names(out)))
  expect_equal(out$title[out$provider_id == "usmcu_non_primo"], "Inventory-only paper")
  expect_match(out$military_id[out$provider_id == "usmcu_non_primo"], "^mil_usmcu_non_primo_metadata_fingerprint_")
  expect_equal(out$provider_id_type[out$provider_id == "usmcu_non_primo"], "metadata_fingerprint")
  expect_equal(out$delivery_access_status[out$provider_id == "usmcu_non_primo"], "inventory_pdf_claim")
})

test_that("USMCU student-paper collection aliases expose stable Primo collection IDs", {
  aliases <- mp_get_usmcu_student_paper_collections()
  saw <- mp_get_usmcu_student_paper_collection("usmcu_saw")

  expect_setequal(
    aliases$collection_alias,
    c(
      "usmcu_student_papers", "usmcu_four_school_collections",
      "usmcu_csc", "usmcu_saw", "usmcu_mcwar", "usmcu_irp"
    )
  )
  expect_equal(unique(aliases$provider_id), "usmcu_primo")
  expect_equal(
    mp_get_usmcu_student_paper_collection("usmcu_four_school_collections")$source_type,
    "primo_collection_group"
  )
  expect_equal(saw$collection_id, "8145489990005241")
  expect_equal(saw$year_span, "2001-2023")
})

test_that("USMCU non-Primo crosswalk assigns stable canonical IDs", {
  records <- data.frame(
    military_id = c(
      "mil_usmcu_inventory_inventory_record_box_1",
      "mil_usmcu_inventory_inventory_record_box_2"
    ),
    provider_id = "usmcu_inventory",
    provider_record_id = c("box_1", "box_2"),
    source_type = "libguides_inventory",
    inventory_source = c("EWS inventory", "IRP inventory"),
    matched_primo_military_id = c(
      "mil_usmcu_primo_alma_mms_id_991",
      NA_character_
    ),
    match_method = c("exact_title_year", NA_character_),
    title = c("Matched paper", "Inventory-only paper"),
    creator = c("Student, One", "Student, Two"),
    year = c(2020L, 1980L),
    stringsAsFactors = FALSE
  )

  crosswalk <- mp_build_usmcu_non_primo_crosswalk(records)

  expect_equal(nrow(crosswalk), 2L)
  expect_equal(
    crosswalk$canonical_military_id[
      crosswalk$legacy_inventory_military_id == "mil_usmcu_inventory_inventory_record_box_1"
    ],
    "mil_usmcu_primo_alma_mms_id_991"
  )
  inventory_only <- crosswalk[
    crosswalk$legacy_inventory_military_id == "mil_usmcu_inventory_inventory_record_box_2",
    ,
    drop = FALSE
  ]
  expect_equal(inventory_only$canonical_provider_id, "usmcu_non_primo")
  expect_match(inventory_only$canonical_military_id, "^mil_usmcu_non_primo_metadata_fingerprint_")
  expect_equal(inventory_only$canonical_military_id, inventory_only$non_primo_military_id)
})
