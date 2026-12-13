# Record-level manifest helpers.

mp_build_record_manifest <- function(records,
                                     file_manifest = NULL,
                                     repository = NULL,
                                     collection_label = NULL,
                                     collection_id = NULL,
                                     metadata_scope = NULL,
                                     status_overrides = NULL,
                                     updated_at = Sys.time()) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  required <- c("military_id", "provider_id", "provider_record_id")
  missing <- setdiff(required, names(records))
  if (length(missing)) {
    stop("records is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  records <- records[!duplicated(as.character(records$military_id)), , drop = FALSE]
  records <- records[!is.na(records$military_id) & nzchar(as.character(records$military_id)), , drop = FALSE]

  repository <- repository %||% .mp_record_manifest_repository(records)
  collection_label <- collection_label %||% .mp_record_manifest_first_existing(
    records, c("collection_titles", "pme_org_names"), NA_character_
  )
  collection_id <- collection_id %||% .mp_record_manifest_first_existing(
    records, c("collection_ids", "pme_org_ids", "dataset_id"), NA_character_
  )
  metadata_scope <- metadata_scope %||% .mp_record_manifest_first_existing(
    records, c("dataset_id", "schema_version"), NA_character_
  )

  files <- .mp_record_manifest_file_rollup(records, file_manifest, repository)
  overrides <- .mp_record_manifest_status_overrides(records, status_overrides)

  has_file <- files$local_pdf_count > 0L
  has_pdf_file <- grepl("(^|; )pdf($|;)", files$file_extensions)
  inferred <- .mp_record_manifest_infer_status(records)
  pdf_status <- ifelse(
    has_file,
    ifelse(has_pdf_file, "verified_local_pdf", "verified_local_file"),
    inferred$pdf_status
  )
  pdf_reason <- ifelse(
    has_file,
    ifelse(has_pdf_file, "local_pdf_manifested", "local_file_manifested"),
    inferred$pdf_reason
  )

  has_override <- !is.na(overrides$pdf_status) & nzchar(overrides$pdf_status)
  pdf_status[has_override & !has_file] <- overrides$pdf_status[has_override & !has_file]
  has_reason <- !is.na(overrides$pdf_reason) & nzchar(overrides$pdf_reason)
  pdf_reason[has_reason & !has_file] <- overrides$pdf_reason[has_reason & !has_file]

  out <- data.frame(
    record_manifest_schema_version = "record_manifest_v1",
    repository = rep(as.character(repository), nrow(records)),
    metadata_scope = rep(as.character(metadata_scope), nrow(records)),
    collection_label = rep(as.character(collection_label), nrow(records)),
    collection_id = rep(as.character(collection_id), nrow(records)),
    record_military_id = as.character(records$military_id),
    provider_id = as.character(records$provider_id),
    provider_record_id = as.character(records$provider_record_id),
    provider_id_type = .mp_record_manifest_col(records, "provider_id_type"),
    record_id = .mp_record_manifest_col(records, "record_id", "native_id", "ad_number"),
    title = .mp_record_manifest_col(records, "title"),
    creator = .mp_record_manifest_col(records, "creator", "authors"),
    year = .mp_record_manifest_col(records, "creation_year", "year"),
    has_metadata = TRUE,
    has_local_pdf = has_file,
    has_local_file = has_file,
    local_pdf_count = files$local_pdf_count,
    local_file_count = files$local_pdf_count,
    file_military_ids = files$file_military_ids,
    provider_file_ids = files$provider_file_ids,
    local_paths = files$local_paths,
    file_extensions = files$file_extensions,
    pdf_status = as.character(pdf_status),
    pdf_reason = as.character(pdf_reason),
    file_status = as.character(pdf_status),
    file_reason = as.character(pdf_reason),
    has_digital_claim = .mp_record_manifest_col(records, "has_digital_claim"),
    delivery_access_status = .mp_record_manifest_col(records, "delivery_access_status"),
    source_system = .mp_record_manifest_col(records, "source_system"),
    source_record_id = .mp_record_manifest_col(records, "source_record_id"),
    source_url = .mp_record_manifest_col(records, "source_url", "url_landing"),
    full_record_url = .mp_record_manifest_col(records, "full_record_url"),
    manifest_updated_at = rep(format(updated_at, "%Y-%m-%d %H:%M:%S"), nrow(records)),
    stringsAsFactors = FALSE
  )
  out <- out[order(out$repository, out$metadata_scope, out$record_military_id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_update_record_manifest <- function(data, path) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  required <- c("repository", "metadata_scope", "record_military_id")
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop("data is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  existing <- if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    data[0, , drop = FALSE]
  }
  columns <- unique(c(names(data), names(existing)))
  align <- function(x) {
    for (column in setdiff(columns, names(x))) x[[column]] <- NA
    x[, columns, drop = FALSE]
  }
  data <- align(data)
  existing <- align(existing)
  key <- function(x) paste(x$repository, x$metadata_scope, x$record_military_id, sep = "\r")
  existing <- existing[!key(existing) %in% key(data), , drop = FALSE]
  out <- rbind(existing, data)
  out <- out[!is.na(out$record_military_id) & nzchar(out$record_military_id), , drop = FALSE]
  out <- out[order(out$repository, out$metadata_scope, out$record_military_id), , drop = FALSE]
  rownames(out) <- NULL
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(out, path, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  invisible(out)
}

.mp_record_manifest_repository <- function(records) {
  providers <- unique(as.character(records$provider_id))
  providers <- providers[!is.na(providers) & nzchar(providers)]
  if (length(providers) == 1L) {
    if (identical(providers, "aul_primo")) return("AUL")
    if (providers %in% c("usmcu_primo", "usmcu_inventory", "usmcu_non_primo")) return("USMCU")
    if (identical(providers, "fhs_diva")) return("FHS")
    if (identical(providers, "fndu_doria")) return("FNDU")
    if (identical(providers, "fak_esploro")) return("FAK")
    if (identical(providers, "nduc_nva")) return("NDUC")
  }
  "UNKNOWN"
}

.mp_record_manifest_file_rollup <- function(records, file_manifest, repository) {
  empty <- data.frame(
    local_pdf_count = integer(),
    file_military_ids = character(),
    provider_file_ids = character(),
    local_paths = character(),
    file_extensions = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(file_manifest) || !is.data.frame(file_manifest) || !nrow(file_manifest)) {
    empty[seq_len(nrow(records)), ] <- list(0L, NA_character_, NA_character_, NA_character_, NA_character_)
    return(empty)
  }
  required <- c("repository", "record_military_id", "file_military_id", "local_path")
  if (!all(required %in% names(file_manifest))) {
    stop("file_manifest is missing required column(s): ", paste(setdiff(required, names(file_manifest)), collapse = ", "), call. = FALSE)
  }
  repo_values <- if (toupper(repository) == "USMCU") c("USMCU", "MCU") else toupper(repository)
  files <- file_manifest[toupper(file_manifest$repository) %in% repo_values, , drop = FALSE]
  ids <- as.character(records$military_id)
  by_record <- split(files, as.character(files$record_military_id))
  rows <- lapply(ids, function(id) {
    hit <- by_record[[id]]
    if (is.null(hit) || !nrow(hit)) {
      return(data.frame(
        local_pdf_count = 0L,
        file_military_ids = NA_character_,
        provider_file_ids = NA_character_,
        local_paths = NA_character_,
        file_extensions = NA_character_,
        stringsAsFactors = FALSE
      ))
    }
    file_extensions <- if ("file_extension" %in% names(hit)) {
      ext <- tolower(as.character(hit$file_extension))
      ext <- ext[!is.na(ext) & nzchar(ext)]
      if (length(ext)) {
        paste(unique(ext), collapse = "; ")
      } else {
        paste(unique(tolower(tools::file_ext(as.character(hit$local_path)))), collapse = "; ")
      }
    } else {
      paste(unique(tolower(tools::file_ext(as.character(hit$local_path)))), collapse = "; ")
    }
    data.frame(
      local_pdf_count = nrow(hit),
      file_military_ids = paste(unique(as.character(hit$file_military_id)), collapse = "; "),
      provider_file_ids = if ("provider_file_id" %in% names(hit)) paste(unique(as.character(hit$provider_file_id)), collapse = "; ") else NA_character_,
      local_paths = paste(unique(as.character(hit$local_path)), collapse = "; "),
      file_extensions = file_extensions,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

.mp_record_manifest_status_overrides <- function(records, status_overrides) {
  out <- data.frame(
    pdf_status = rep(NA_character_, nrow(records)),
    pdf_reason = rep(NA_character_, nrow(records)),
    stringsAsFactors = FALSE
  )
  if (is.null(status_overrides) || !is.data.frame(status_overrides) || !nrow(status_overrides)) return(out)
  id_col <- if ("record_military_id" %in% names(status_overrides)) {
    "record_military_id"
  } else if ("military_id" %in% names(status_overrides)) {
    "military_id"
  } else {
    stop("status_overrides must contain record_military_id or military_id.", call. = FALSE)
  }
  status_col <- if ("pdf_status" %in% names(status_overrides)) {
    "pdf_status"
  } else if ("final_gap_class" %in% names(status_overrides)) {
    "final_gap_class"
  } else {
    NA_character_
  }
  reason_col <- if ("pdf_reason" %in% names(status_overrides)) {
    "pdf_reason"
  } else if ("resolver_status" %in% names(status_overrides)) {
    "resolver_status"
  } else {
    NA_character_
  }
  matched <- match(as.character(records$military_id), as.character(status_overrides[[id_col]]))
  present <- !is.na(matched)
  if (!is.na(status_col)) out$pdf_status[present] <- as.character(status_overrides[[status_col]][matched[present]])
  if (!is.na(reason_col)) out$pdf_reason[present] <- as.character(status_overrides[[reason_col]][matched[present]])
  out
}

.mp_record_manifest_infer_status <- function(records) {
  provider <- .mp_record_manifest_col(records, "provider_id")
  candidate <- .mp_record_manifest_col(records, "delivery_candidate_url", "url_fulltext")
  has_candidate <- !is.na(candidate) & nzchar(candidate)
  digital <- tolower(.mp_record_manifest_col(records, "has_digital_claim")) %in% c("true", "1", "yes", "y")
  digital <- digital | has_candidate
  delivery <- .mp_record_manifest_col(records, "delivery_access_status")
  restricted <- grepl("restricted", delivery, ignore.case = TRUE)

  pdf_status <- rep("metadata_only", nrow(records))
  pdf_reason <- rep("no_local_pdf_manifested", nrow(records))

  source_system <- .mp_record_manifest_col(records, "source_system")
  inventory <- provider %in% c("usmcu_inventory", "usmcu_non_primo") &
    source_system %in% c("usmcu_libguides_inventory", "usmcu_source_first_inventory")
  inventory_claim <- inventory & delivery %in% "inventory_pdf_claim"
  inventory_no_pdf <- inventory & delivery %in% "inventory_no_pdf_note"
  pdf_status[inventory_claim] <- "metadata_only_pdf_claim_no_direct_url"
  pdf_reason[inventory_claim] <- "inventory_claims_pdf_but_no_direct_pdf_url"
  pdf_status[inventory_no_pdf] <- "metadata_only_no_pdf_note"
  pdf_reason[inventory_no_pdf] <- "inventory_notes_no_pdf"

  no_digital <- !digital & !inventory
  pdf_status[no_digital] <- "no_digital_claim"
  pdf_reason[no_digital] <- "metadata_has_no_digital_claim"

  restricted_rows <- digital & restricted & !inventory
  pdf_status[restricted_rows] <- "restricted_access_not_downloaded"
  pdf_reason[restricted_rows] <- "metadata_indicates_restricted_digital_access"

  candidate_rows <- digital & has_candidate & !restricted & !inventory
  pdf_status[candidate_rows] <- "downloadable_pdf_not_yet_downloaded"
  pdf_reason[candidate_rows] <- "delivery_candidate_exists_but_no_local_pdf_manifested"

  no_candidate <- digital & !has_candidate & !restricted & !inventory
  pdf_status[no_candidate] <- "metadata_only_no_pdf_candidate"
  pdf_reason[no_candidate] <- "digital_claim_without_delivery_candidate"

  data.frame(pdf_status = pdf_status, pdf_reason = pdf_reason, stringsAsFactors = FALSE)
}

.mp_record_manifest_col <- function(records, ...) {
  names <- c(...)
  for (name in names) {
    if (name %in% names(records)) return(as.character(records[[name]]))
  }
  rep(NA_character_, nrow(records))
}

.mp_record_manifest_first_existing <- function(records, names, default) {
  hit <- names[names %in% names(records)][1L]
  if (length(hit) && !is.na(hit)) {
    values <- records[[hit]]
    values <- values[!is.na(values) & nzchar(as.character(values))]
    if (length(values)) return(as.character(values[[1L]]))
  }
  default
}
