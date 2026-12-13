# Versioned public metadata contract for Air University Library records.

mp_prepare_aul_v1 <- function(mapping,
                              delivery = NULL,
                              dataset_id = "aul_air_university_research") {
  mp_prepare_primo_v1(
    mapping = mapping,
    provider = "aul_primo",
    delivery = delivery,
    dataset_id = dataset_id,
    schema_version = "aul_v1"
  )
}

mp_prepare_usmcu_v1 <- function(mapping,
                                delivery = NULL,
                                dataset_id = "usmcu_student_papers") {
  mp_prepare_primo_v1(
    mapping = mapping,
    provider = "usmcu_primo",
    delivery = delivery,
    dataset_id = dataset_id,
    schema_version = "usmcu_v1"
  )
}

mp_prepare_primo_v1 <- function(mapping,
                                provider = "aul_primo",
                                delivery = NULL,
                                dataset_id = NULL,
                                schema_version = NULL) {
  config <- .mp_primo_config(provider)
  dataset_id <- .mp_aul_first_nonempty(dataset_id, .mp_primo_default_dataset_id(provider))
  schema_version <- .mp_aul_first_nonempty(schema_version, .mp_primo_default_schema_version(provider))

  records <- if (is.list(mapping) && is.data.frame(mapping$items)) {
    mp_normalize_aul_metadata(mapping$items, delivery = delivery)
  } else if (is.data.frame(mapping) && all(c("native_id", "record_id") %in% names(mapping))) {
    mapping
  } else if (is.data.frame(mapping)) {
    mp_normalize_aul_metadata(mapping, delivery = delivery)
  } else {
    stop("mapping must be a Primo branch map or metadata data frame.", call. = FALSE)
  }
  records <- .mp_primo_rewrite_normalized_provider(records, config)

  columns <- c(
    "provider_id", "record_id", "native_id", "mms_id", "title", "creator",
    "contributor", "publisher", "creation_date", "creation_year", "language",
    "resource_type", "format", "genre", "subjects", "abstract", "notes",
    "oclc_id", "place", "collection_ids", "collection_titles",
    "collection_paths", "source_id", "source_system", "source_record_id",
    "has_digital_claim", "delivery_access_status", "delivery_candidate_url",
    "thumbnail_url", "full_record_url", "pnx_api_id", "source_row_count"
  )
  records <- .mp_aul_align_columns(records, columns)
  records <- records[, columns, drop = FALSE]
  records$creation_year <- suppressWarnings(as.integer(records$creation_year))
  records$source_row_count <- suppressWarnings(as.integer(records$source_row_count))
  records$has_digital_claim <- as.logical(records$has_digital_claim)
  records <- mp_add_ids(
    records,
    provider_id = provider,
    provider_record_id_col = "native_id",
    canonical_url_col = "full_record_url",
    title_col = "title",
    authors_col = "creator",
    year_col = "creation_year",
    provider_id_type = config$native_id_type
  )
  records$schema_version <- schema_version
  records$dataset_id <- dataset_id
  identity <- c("military_id", "provider_id", "provider_record_id", "provider_id_type")
  records <- records[, c(
    "schema_version", "dataset_id", identity,
    setdiff(columns, "provider_id")
  ), drop = FALSE]
  records <- records[order(records$record_id, records$native_id), , drop = FALSE]
  rownames(records) <- NULL
  records
}

mp_write_aul_v1 <- function(mapping,
                            delivery = NULL,
                            export_dir = .mp_default_export_dir(),
                            timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                            write_latest = TRUE,
                            dataset_id = "aul_air_university_research") {
  mp_write_primo_v1(
    mapping = mapping,
    provider = "aul_primo",
    delivery = delivery,
    export_dir = export_dir,
    timestamp = timestamp,
    write_latest = write_latest,
    dataset_id = dataset_id,
    schema_version = "aul_v1",
    stem = "aul_v1"
  )
}

mp_write_usmcu_v1 <- function(mapping,
                              delivery = NULL,
                              export_dir = .mp_default_export_dir(),
                              timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                              write_latest = TRUE,
                              dataset_id = "usmcu_student_papers") {
  mp_write_primo_v1(
    mapping = mapping,
    provider = "usmcu_primo",
    delivery = delivery,
    export_dir = export_dir,
    timestamp = timestamp,
    write_latest = write_latest,
    dataset_id = dataset_id,
    schema_version = "usmcu_v1",
    stem = "usmcu_v1"
  )
}

mp_write_usmcu_four_school_collections_v1 <- function(mapping,
                                                      delivery = NULL,
                                                      export_dir = Sys.getenv(
                                                        "MILITARY_USMCU_EXPORT_DIR",
                                                        unset = file.path(.mp_default_export_dir(), "usmcu_student_papers")
                                                      ),
                                                      timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                                      write_latest = TRUE,
                                                      dataset_id = "usmcu_four_school_collections") {
  mp_write_primo_v1(
    mapping = mapping,
    provider = "usmcu_primo",
    delivery = delivery,
    export_dir = export_dir,
    timestamp = timestamp,
    write_latest = write_latest,
    dataset_id = dataset_id,
    schema_version = "usmcu_v1",
    stem = "usmcu_four_school_collections_v1"
  )
}

mp_write_primo_v1 <- function(mapping,
                              provider = "aul_primo",
                              delivery = NULL,
                              export_dir = .mp_default_export_dir(),
                              timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                              write_latest = TRUE,
                              dataset_id = NULL,
                              schema_version = NULL,
                              stem = NULL) {
  records <- mp_prepare_primo_v1(
    mapping,
    provider = provider,
    delivery = delivery,
    dataset_id = dataset_id,
    schema_version = schema_version
  )
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  stem <- .mp_aul_first_nonempty(stem, .mp_primo_default_schema_version(provider))
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  csv_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".csv"))
  schema_path <- file.path(export_dir, paste0(stem, "_schema_", timestamp, ".csv"))
  summary_path <- file.path(export_dir, paste0(stem, "_summary_", timestamp, ".csv"))

  saveRDS(records, rds_path)
  .mp_write_csv(records, csv_path)
  schema <- .mp_primo_v1_schema(records)
  summary <- .mp_primo_v1_summary(records)
  .mp_write_csv(schema, schema_path)
  .mp_write_csv(summary, summary_path)

  latest <- list(rds = NA_character_, csv = NA_character_, schema = NA_character_, summary = NA_character_)
  if (isTRUE(write_latest)) {
    latest$rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    latest$csv <- file.path(export_dir, paste0(stem, "_latest.csv"))
    latest$schema <- file.path(export_dir, paste0(stem, "_schema_latest.csv"))
    latest$summary <- file.path(export_dir, paste0(stem, "_summary_latest.csv"))
    invisible(file.copy(rds_path, latest$rds, overwrite = TRUE))
    invisible(file.copy(csv_path, latest$csv, overwrite = TRUE))
    invisible(file.copy(schema_path, latest$schema, overwrite = TRUE))
    invisible(file.copy(summary_path, latest$summary, overwrite = TRUE))
  }

  list(
    records = records,
    rds_path = rds_path,
    csv_path = csv_path,
    schema_path = schema_path,
    summary_path = summary_path,
    latest = latest,
    summary = summary
  )
}

mp_read_aul_v1 <- function(export_dir = .mp_default_export_dir(),
                           format = c("rds", "csv")) {
  mp_read_primo_v1(
    provider = "aul_primo",
    export_dir = export_dir,
    format = match.arg(format),
    stem = "aul_v1"
  )
}

mp_read_usmcu_v1 <- function(export_dir = .mp_default_export_dir(),
                             format = c("rds", "csv")) {
  mp_read_primo_v1(
    provider = "usmcu_primo",
    export_dir = export_dir,
    format = match.arg(format),
    stem = "usmcu_v1"
  )
}

mp_read_usmcu_four_school_collections_v1 <- function(export_dir = Sys.getenv(
                                                       "MILITARY_USMCU_EXPORT_DIR",
                                                       unset = file.path(.mp_default_export_dir(), "usmcu_student_papers")
                                                     ),
                                                     format = c("rds", "csv")) {
  mp_read_primo_v1(
    provider = "usmcu_primo",
    export_dir = export_dir,
    format = match.arg(format),
    stem = "usmcu_four_school_collections_v1"
  )
}

mp_read_usmcu_metadata_superset <- function(export_dir = Sys.getenv(
                                              "MILITARY_USMCU_EXPORT_DIR",
                                              unset = file.path(.mp_default_export_dir(), "usmcu_student_papers")
                                            ),
                                            format = c("rds", "csv")) {
  format <- match.arg(format)
  raw_path <- file.path(export_dir, paste0("usmcu_metadata_superset_latest.", format))
  normalized_path <- file.path(export_dir, paste0("usmcu_metadata_superset_v1_latest.", format))
  if (file.exists(normalized_path)) {
    path <- normalized_path
    if (identical(format, "rds")) {
      return(readRDS(path))
    }
    return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  path <- raw_path
  if (!file.exists(path)) {
    stop("USMCU metadata superset artifact not found: ", path, call. = FALSE)
  }
  raw <- if (identical(format, "rds")) {
    readRDS(path)
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  }
  .mp_normalize_usmcu_metadata_superset(raw, export_dir = export_dir)
}

mp_read_primo_v1 <- function(provider = "aul_primo",
                             export_dir = .mp_default_export_dir(),
                             format = c("rds", "csv"),
                             stem = NULL) {
  .mp_primo_config(provider)
  format <- match.arg(format)
  stem <- .mp_aul_first_nonempty(stem, .mp_primo_default_schema_version(provider))
  path <- file.path(export_dir, paste0(stem, "_latest.", format))
  if (!file.exists(path)) {
    stop("Primo V1 artifact not found: ", path, call. = FALSE)
  }
  if (identical(format, "rds")) {
    readRDS(path)
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  }
}

.mp_normalize_usmcu_metadata_superset <- function(superset, export_dir) {
  if (!is.data.frame(superset)) {
    stop("USMCU metadata superset must be a data frame.", call. = FALSE)
  }
  primo <- mp_read_usmcu_v1(export_dir = export_dir)
  columns <- names(primo)

  provider_id <- if ("provider_id" %in% names(superset)) as.character(superset$provider_id) else rep(NA_character_, nrow(superset))
  matched_id <- if ("matched_primo_military_id" %in% names(superset)) {
    as.character(superset$matched_primo_military_id)
  } else {
    rep(NA_character_, nrow(superset))
  }
  military_id <- if ("military_id" %in% names(superset)) as.character(superset$military_id) else rep(NA_character_, nrow(superset))
  primo_key <- ifelse(!is.na(matched_id) & nzchar(matched_id), matched_id, military_id)
  primo_rows <- superset[provider_id %in% "usmcu_primo" | primo_key %in% primo$military_id, , drop = FALSE]
  primo_match <- match(
    if ("matched_primo_military_id" %in% names(primo_rows)) {
      ifelse(
        !is.na(primo_rows$matched_primo_military_id) & nzchar(primo_rows$matched_primo_military_id),
        primo_rows$matched_primo_military_id,
        primo_rows$military_id
      )
    } else {
      primo_rows$military_id
    },
    primo$military_id
  )
  expanded_primo <- primo[primo_match[!is.na(primo_match)], , drop = FALSE]

  inventory <- superset[
    !(military_id %in% expanded_primo$military_id) &
      !(provider_id %in% "usmcu_primo"),
    ,
    drop = FALSE
  ]
  inventory_rows <- primo[0, , drop = FALSE]
  if (nrow(inventory)) {
    inventory_rows <- data.frame(matrix(NA, nrow = nrow(inventory), ncol = length(columns)), stringsAsFactors = FALSE)
    names(inventory_rows) <- columns
    inventory_rows$schema_version <- "usmcu_v1"
    inventory_rows$dataset_id <- "usmcu_metadata_superset"
    inventory_source <- if ("inventory_source" %in% names(inventory)) {
      as.character(inventory$inventory_source)
    } else {
      rep("USMCU LibGuides inventory", nrow(inventory))
    }
    inventory_source_for_id <- paste(
      inventory_source,
      as.character(inventory$provider_record_id),
      sep = ":"
    )
    inventory_rows$military_id <- mp_make_usmcu_non_primo_id(
      title = inventory$title,
      creator = if ("creator" %in% names(inventory)) inventory$creator else NA_character_,
      year = if ("year" %in% names(inventory)) inventory$year else NA_character_,
      source = inventory_source_for_id
    )
    inventory_rows$provider_id <- "usmcu_non_primo"
    inventory_rows$provider_record_id <- as.character(inventory$provider_record_id)
    inventory_rows$provider_id_type <- "metadata_fingerprint"
    inventory_rows$record_id <- as.character(inventory$provider_record_id)
    inventory_rows$native_id <- as.character(inventory$provider_record_id)
    inventory_rows$mms_id <- NA_character_
    inventory_rows$title <- as.character(inventory$title)
    inventory_rows$creator <- if ("creator" %in% names(inventory)) as.character(inventory$creator) else NA_character_
    inventory_rows$creation_year <- suppressWarnings(as.integer(inventory$year))
    inventory_rows$creation_date <- as.character(inventory_rows$creation_year)
    inventory_rows$has_digital_claim <- tolower(as.character(inventory$has_digital_claim)) %in% c("true", "1", "yes", "y")
    inventory_rows$delivery_access_status <- ifelse(
      inventory_rows$has_digital_claim,
      "inventory_pdf_claim",
      "inventory_no_pdf_note"
    )
    inventory_rows$collection_titles <- inventory_source
    inventory_rows$source_system <- "usmcu_libguides_inventory"
    inventory_rows$source_record_id <- as.character(inventory$provider_record_id)
    inventory_rows$source_row_count <- 1L
    inventory_rows$notes <- if ("raw_entry" %in% names(inventory)) as.character(inventory$raw_entry) else NA_character_
  }

  out <- rbind(
    .mp_aul_align_columns(expanded_primo, columns),
    .mp_aul_align_columns(inventory_rows, columns)
  )
  out <- out[!duplicated(out$military_id), , drop = FALSE]
  out <- out[order(out$provider_id, out$creation_year, out$title), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.mp_aul_v1_schema <- function(records) {
  .mp_primo_v1_schema(records)
}

.mp_primo_v1_schema <- function(records) {
  definitions <- c(
    schema_version = "Version of the stable Primo metadata contract.",
    dataset_id = "Stable identifier for the curated AUL dataset.",
    military_id = "Deterministic package-wide publication identifier.",
    provider_id = "militaRy provider identifier.",
    provider_record_id = "Provider-native stable record identifier; the Alma MMS ID.",
    provider_id_type = "Type of provider-native identifier used to create military_id.",
    record_id = "Primo record identifier.",
    native_id = "Provider-native identifier; the Alma MMS ID.",
    mms_id = "Alma bibliographic MMS ID.",
    title = "Displayed title.",
    creator = "Primary creator text as supplied by Primo.",
    contributor = "Contributor text as supplied by Primo.",
    publisher = "Publisher text.",
    creation_date = "Source creation/publication date text.",
    creation_year = "First plausible four-digit year parsed from source dates.",
    language = "Language values collapsed with semicolons.",
    resource_type = "Primo resource type.",
    format = "Physical or digital format statement.",
    genre = "Genre values collapsed with semicolons.",
    subjects = "Subject values collapsed with semicolons.",
    abstract = "Description or abstract text.",
    notes = "Additional notes.",
    oclc_id = "OCLC identifier text.",
    place = "Publication place text.",
    collection_ids = "Primo collection identifiers containing the record.",
    collection_titles = "Primo collection titles containing the record.",
    collection_paths = "Collection hierarchy paths containing the record.",
    source_id = "PNX source identifier.",
    source_system = "PNX source system.",
    source_record_id = "Source record identifier supplied by PNX.",
    has_digital_claim = "Whether Primo claims digital inventory; not proof of downloadable full text.",
    delivery_access_status = "Observed or inferred delivery classification.",
    delivery_candidate_url = "Documented Alma Viewer candidate URL; access may be restricted.",
    thumbnail_url = "Observed or candidate thumbnail URL.",
    full_record_url = "Primo full-display URL.",
    pnx_api_id = "PNX record API identifier exposed by Primo.",
    source_row_count = "Number of harvested rows collapsed into this record."
  )
  data.frame(
    schema_version = .mp_aul_first_nonempty(records$schema_version),
    position = seq_along(records),
    field = names(records),
    class = vapply(records, function(x) paste(class(x), collapse = "/"), character(1L)),
    description = unname(definitions[names(records)]),
    stringsAsFactors = FALSE
  )
}

.mp_aul_v1_summary <- function(records) {
  .mp_primo_v1_summary(records)
}

.mp_primo_v1_summary <- function(records) {
  collections <- .mp_aul_nonempty(records$collection_ids)
  collections <- unique(unlist(strsplit(collections, "; ", fixed = TRUE), use.names = FALSE))
  years <- records$creation_year[!is.na(records$creation_year)]
  data.frame(
    metric = c(
      "schema_version", "dataset_id", "records", "digital_claims",
      "resolved_online_delivery", "collections", "creation_year_min",
      "creation_year_max"
    ),
    value = as.character(c(
      .mp_aul_first_nonempty(records$schema_version),
      .mp_aul_first_nonempty(records$dataset_id),
      nrow(records),
      sum(records$has_digital_claim %in% TRUE),
      sum(records$delivery_access_status == "online_link_available", na.rm = TRUE),
      length(collections),
      if (length(years)) min(years) else NA_integer_,
      if (length(years)) max(years) else NA_integer_
    )),
    stringsAsFactors = FALSE
  )
}

.mp_primo_default_dataset_id <- function(provider) {
  if (identical(provider, "aul_primo")) return("aul_air_university_research")
  if (identical(provider, "usmcu_primo")) return("usmcu_student_papers")
  paste0(provider, "_metadata")
}

.mp_primo_default_schema_version <- function(provider) {
  if (identical(provider, "aul_primo")) return("aul_v1")
  if (identical(provider, "usmcu_primo")) return("usmcu_v1")
  paste0(provider, "_v1")
}

.mp_primo_rewrite_normalized_provider <- function(records, config) {
  if (!is.data.frame(records) || !nrow(records)) {
    return(records)
  }
  provider <- config$provider_id
  records$provider_id <- provider
  replace_inst <- function(x) {
    x <- as.character(x)
    x <- gsub("/view/delivery/01AUL_INST/", paste0("/view/delivery/", config$inst, "/"), x, fixed = TRUE)
    x <- gsub(
      "/view/delivery/thumbnail/01AUL_INST/",
      paste0("/view/delivery/thumbnail/", config$inst, "/"),
      x,
      fixed = TRUE
    )
    x
  }
  if ("delivery_candidate_url" %in% names(records)) {
    records$delivery_candidate_url <- replace_inst(records$delivery_candidate_url)
  }
  if ("thumbnail_url" %in% names(records)) {
    records$thumbnail_url <- replace_inst(records$thumbnail_url)
  }
  records
}
