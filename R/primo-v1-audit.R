# Local audits for stable Primo V1 metadata artifacts.

mp_audit_primo_v1 <- function(records,
                              required_fields = c(
                                "military_id", "provider_id", "provider_record_id",
                                "record_id", "native_id", "title", "creator",
                                "creation_year", "resource_type", "collection_ids",
                                "has_digital_claim", "delivery_candidate_url",
                                "full_record_url"
                              ),
                              sample_size = 100L) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  sample_size <- as.integer(sample_size)
  if (is.na(sample_size) || sample_size < 1L) stop("sample_size must be positive.", call. = FALSE)

  schema <- .mp_primo_v1_audit_schema(records)
  missing_required <- .mp_primo_v1_missing_required(records, required_fields)
  by_collection <- .mp_primo_v1_collection_counts(records)
  by_year <- .mp_primo_v1_count_column(records, "creation_year", "year")
  by_resource_type <- .mp_primo_v1_count_column(records, "resource_type", "resource_type")
  by_delivery_status <- .mp_primo_v1_count_column(records, "delivery_access_status", "delivery_access_status")
  duplicate_ids <- .mp_primo_v1_duplicate_ids(records)
  digital_candidates <- .mp_primo_v1_digital_candidates(records)
  sample <- .mp_primo_v1_sample(records, sample_size)

  summary <- data.frame(
    metric = c(
      "records",
      "unique_military_ids",
      "duplicate_military_id_rows",
      "unique_provider_record_ids",
      "duplicate_provider_record_id_rows",
      "digital_claims",
      "records_with_delivery_candidate_url",
      "records_with_full_record_url",
      "records_missing_title",
      "records_missing_creator",
      "records_missing_creation_year",
      "metadata_fields",
      "collections",
      "creation_year_min",
      "creation_year_max"
    ),
    value = as.character(c(
      nrow(records),
      .mp_primo_v1_unique_count(records, "military_id"),
      .mp_primo_v1_duplicate_count(records, "military_id"),
      .mp_primo_v1_unique_count(records, "provider_record_id"),
      .mp_primo_v1_duplicate_count(records, "provider_record_id"),
      .mp_primo_v1_true_count(records, "has_digital_claim"),
      .mp_primo_v1_nonmissing_count(records, "delivery_candidate_url"),
      .mp_primo_v1_nonmissing_count(records, "full_record_url"),
      .mp_primo_v1_missing_count(records, "title"),
      .mp_primo_v1_missing_count(records, "creator"),
      .mp_primo_v1_missing_count(records, "creation_year"),
      nrow(schema),
      nrow(by_collection),
      .mp_primo_v1_year_min(records),
      .mp_primo_v1_year_max(records)
    )),
    stringsAsFactors = FALSE
  )

  list(
    summary = summary,
    schema = schema,
    missing_required = missing_required,
    duplicates = duplicate_ids,
    by_collection = by_collection,
    by_year = by_year,
    by_resource_type = by_resource_type,
    by_delivery_status = by_delivery_status,
    digital_candidates = digital_candidates,
    representative_sample = sample
  )
}

mp_write_primo_v1_audit <- function(audit,
                                    export_dir = .mp_default_export_dir(),
                                    stem = "primo_v1_metadata_audit",
                                    timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
                                    write_latest = TRUE) {
  required <- c(
    "summary", "schema", "missing_required", "duplicates",
    "by_collection", "by_year", "by_resource_type", "by_delivery_status",
    "digital_candidates", "representative_sample"
  )
  if (!is.list(audit) || !all(required %in% names(audit))) {
    stop("audit must be produced by mp_audit_primo_v1().", call. = FALSE)
  }
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  rds_path <- file.path(export_dir, paste0(stem, "_", timestamp, ".rds"))
  saveRDS(audit, rds_path)
  csv_paths <- stats::setNames(
    file.path(export_dir, paste0(stem, "_", required, "_", timestamp, ".csv")),
    required
  )
  for (name in required) .mp_write_csv(audit[[name]], csv_paths[[name]])

  latest_rds <- NA_character_
  latest_csv_paths <- stats::setNames(rep(NA_character_, length(required)), required)
  if (isTRUE(write_latest)) {
    latest_rds <- file.path(export_dir, paste0(stem, "_latest.rds"))
    invisible(file.copy(rds_path, latest_rds, overwrite = TRUE))
    for (name in required) {
      latest_csv_paths[[name]] <- file.path(export_dir, paste0(stem, "_", name, "_latest.csv"))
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

mp_audit_usmcu_v1 <- function(export_dir = .mp_default_export_dir(),
                              format = c("rds", "csv"),
                              sample_size = 100L) {
  records <- mp_read_usmcu_v1(export_dir = export_dir, format = match.arg(format))
  mp_audit_primo_v1(records, sample_size = sample_size)
}

.mp_primo_v1_audit_schema <- function(records) {
  data.frame(
    field = names(records),
    class = vapply(records, function(x) paste(class(x), collapse = "/"), character(1L)),
    rows = nrow(records),
    non_missing = vapply(records, .mp_aul_nonmissing_count, integer(1L)),
    unique_non_missing = vapply(records, function(x) length(unique(.mp_aul_nonempty(x))), integer(1L)),
    example = vapply(records, function(x) .mp_aul_first_nonempty(.mp_aul_nonempty(x)), character(1L)),
    stringsAsFactors = FALSE
  )
}

.mp_primo_v1_missing_required <- function(records, fields) {
  present <- fields[fields %in% names(records)]
  missing_columns <- setdiff(fields, names(records))
  rows <- lapply(present, function(field) {
    data.frame(
      field = field,
      missing_rows = .mp_primo_v1_missing_count(records, field),
      present_rows = .mp_primo_v1_nonmissing_count(records, field),
      stringsAsFactors = FALSE
    )
  })
  out <- .mp_aul_rbind_or_empty(rows, data.frame(
    field = character(), missing_rows = integer(), present_rows = integer(),
    stringsAsFactors = FALSE
  ))
  if (length(missing_columns)) {
    out <- rbind(out, data.frame(
      field = missing_columns,
      missing_rows = nrow(records),
      present_rows = 0L,
      stringsAsFactors = FALSE
    ))
  }
  out[order(out$field), , drop = FALSE]
}

.mp_primo_v1_duplicate_ids <- function(records) {
  fields <- intersect(c("military_id", "provider_record_id", "record_id", "native_id"), names(records))
  rows <- lapply(fields, function(field) {
    value <- as.character(records[[field]])
    value <- value[!is.na(value) & nzchar(value)]
    tab <- table(value)
    dup <- tab[tab > 1L]
    if (!length(dup)) return(NULL)
    data.frame(
      field = field,
      value = names(dup),
      rows = as.integer(dup),
      stringsAsFactors = FALSE
    )
  })
  .mp_aul_rbind_or_empty(rows, data.frame(
    field = character(), value = character(), rows = integer(),
    stringsAsFactors = FALSE
  ))
}

.mp_primo_v1_collection_counts <- function(records) {
  if (!"collection_ids" %in% names(records)) {
    return(data.frame(collection_id = character(), collection_title = character(), records = integer()))
  }
  ids <- strsplit(ifelse(is.na(records$collection_ids), "", records$collection_ids), "\\s*;\\s*")
  titles <- if ("collection_titles" %in% names(records)) {
    strsplit(ifelse(is.na(records$collection_titles), "", records$collection_titles), "\\s*;\\s*")
  } else {
    rep(list(character()), nrow(records))
  }
  rows <- lapply(seq_along(ids), function(i) {
    id <- ids[[i]]
    id <- id[nzchar(id)]
    if (!length(id)) return(NULL)
    title <- titles[[i]]
    data.frame(
      collection_id = id,
      collection_title = rep(title, length.out = length(id)),
      stringsAsFactors = FALSE
    )
  })
  stacked <- .mp_aul_rbind_or_empty(rows, data.frame(
    collection_id = character(), collection_title = character(),
    stringsAsFactors = FALSE
  ))
  if (!nrow(stacked)) {
    return(data.frame(collection_id = character(), collection_title = character(), records = integer()))
  }
  key <- paste(stacked$collection_id, stacked$collection_title, sep = "\r")
  tab <- sort(table(key), decreasing = TRUE)
  parts <- strsplit(names(tab), "\r", fixed = TRUE)
  out <- data.frame(
    collection_id = vapply(parts, `[`, character(1L), 1L),
    collection_title = vapply(parts, function(x) if (length(x) >= 2L) x[[2L]] else NA_character_, character(1L)),
    records = as.integer(tab),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out
}

.mp_primo_v1_count_column <- function(records, column, label) {
  if (!column %in% names(records)) {
    return(data.frame(field = character(), value = character(), records = integer(), stringsAsFactors = FALSE))
  }
  value <- as.character(records[[column]])
  value[is.na(value) | !nzchar(value)] <- "missing"
  tab <- sort(table(value), decreasing = TRUE)
  if (!length(tab)) {
    return(data.frame(field = character(), value = character(), records = integer(), stringsAsFactors = FALSE))
  }
  data.frame(field = label, value = names(tab), records = as.integer(tab), stringsAsFactors = FALSE)
}

.mp_primo_v1_digital_candidates <- function(records) {
  keep <- if ("has_digital_claim" %in% names(records)) records$has_digital_claim %in% TRUE else rep(FALSE, nrow(records))
  columns <- intersect(
    c(
      "military_id", "provider_id", "provider_record_id", "record_id",
      "mms_id", "title", "creator", "creation_year", "resource_type",
      "collection_titles", "delivery_access_status", "delivery_candidate_url",
      "thumbnail_url", "full_record_url"
    ),
    names(records)
  )
  records[keep, columns, drop = FALSE]
}

.mp_primo_v1_sample <- function(records, sample_size) {
  if (!nrow(records)) return(records)
  collection <- if ("collection_titles" %in% names(records)) as.character(records$collection_titles) else rep("unknown", nrow(records))
  year <- if ("creation_year" %in% names(records)) as.character(records$creation_year) else rep("unknown", nrow(records))
  type <- if ("resource_type" %in% names(records)) as.character(records$resource_type) else rep("unknown", nrow(records))
  stratum <- paste(collection, year, type, sep = " | ")
  ordered <- order(stratum, records$military_id %||% seq_len(nrow(records)))
  records <- records[ordered, , drop = FALSE]
  stratum <- stratum[ordered]
  selected <- unlist(lapply(split(seq_len(nrow(records)), stratum), utils::head, n = 1L), use.names = FALSE)
  selected <- selected[seq_len(min(length(selected), sample_size))]
  out <- records[selected, , drop = FALSE]
  rownames(out) <- NULL
  out
}

.mp_primo_v1_nonmissing_count <- function(records, column) {
  if (!column %in% names(records)) return(0L)
  .mp_aul_nonmissing_count(records[[column]])
}

.mp_primo_v1_missing_count <- function(records, column) {
  if (!column %in% names(records)) return(nrow(records))
  nrow(records) - .mp_primo_v1_nonmissing_count(records, column)
}

.mp_primo_v1_unique_count <- function(records, column) {
  if (!column %in% names(records)) return(NA_integer_)
  length(unique(.mp_aul_nonempty(records[[column]])))
}

.mp_primo_v1_duplicate_count <- function(records, column) {
  if (!column %in% names(records)) return(NA_integer_)
  values <- .mp_aul_nonempty(records[[column]])
  length(values) - length(unique(values))
}

.mp_primo_v1_true_count <- function(records, column) {
  if (!column %in% names(records)) return(0L)
  sum(records[[column]] %in% TRUE, na.rm = TRUE)
}

.mp_primo_v1_year_min <- function(records) {
  if (!"creation_year" %in% names(records)) return(NA_integer_)
  years <- suppressWarnings(as.integer(records$creation_year))
  years <- years[!is.na(years)]
  if (length(years)) min(years) else NA_integer_
}

.mp_primo_v1_year_max <- function(records) {
  if (!"creation_year" %in% names(records)) return(NA_integer_)
  years <- suppressWarnings(as.integer(records$creation_year))
  years <- years[!is.na(years)]
  if (length(years)) max(years) else NA_integer_
}
