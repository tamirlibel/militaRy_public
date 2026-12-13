# Local PDF manifest helpers.

mp_build_file_manifest <- function(records,
                                   pdf_paths,
                                   repository = NULL,
                                   collection_label = NULL,
                                   collection_id = NULL,
                                   inspect_files = TRUE,
                                   updated_at = Sys.time()) {
  if (!is.data.frame(records)) {
    stop("records must be a data frame.", call. = FALSE)
  }
  required <- c("military_id", "provider_id", "provider_record_id")
  missing <- setdiff(required, names(records))
  if (length(missing)) {
    stop("records is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  providers <- unique(as.character(records$provider_id))
  providers <- providers[!is.na(providers) & nzchar(providers)]
  if (length(providers) != 1L) {
    stop("records must contain exactly one provider_id.", call. = FALSE)
  }

  pdf_paths <- unique(as.character(pdf_paths))
  pdf_paths <- pdf_paths[!is.na(pdf_paths) & nzchar(pdf_paths)]
  if (isTRUE(inspect_files)) {
    pdf_info <- file.info(pdf_paths)
    existing_files <- !is.na(pdf_info$size) & !is.na(pdf_info$isdir) & !pdf_info$isdir
    pdf_paths <- pdf_paths[existing_files]
    pdf_info <- pdf_info[existing_files, , drop = FALSE]
  } else {
    pdf_info <- data.frame(size = rep(NA_real_, length(pdf_paths)))
  }
  if (!length(pdf_paths)) return(.mp_empty_file_manifest())

  provider <- providers[[1L]]
  repository <- repository %||% switch(provider, aul_primo = "AUL", fhs_diva = "FHS", fndu_doria = "FNDU", fak_esploro = "FAK", nduc_nva = "NDUC", toupper(provider))
  stems <- tools::file_path_sans_ext(basename(pdf_paths))
  record_keys <- tolower(trimws(as.character(records$provider_record_id)))

  if (provider %in% mp_available_primo_providers()) {
    valid_name <- grepl("^[^_]+_.+$", stems)
    pdf_paths <- pdf_paths[valid_name]
    pdf_info <- pdf_info[valid_name, , drop = FALSE]
    stems <- stems[valid_name]
    parent_ids <- sub("_.*$", "", stems)
    file_ids <- sub("^[^_]+_", "", stems)
    matched <- match(tolower(parent_ids), record_keys)
    file_provider_ids <- paste(parent_ids, file_ids, sep = ":")
    file_military_ids <- mp_make_id(
      provider, file_provider_ids, provider_id_type = "alma_file"
    )
  } else if (identical(provider, "fhs_diva")) {
    parent_ids <- sub("^diva2_", "", stems, ignore.case = TRUE)
    file_ids <- parent_ids
    matched <- match(tolower(parent_ids), record_keys)
    file_provider_ids <- as.character(records$provider_record_id[matched])
    file_military_ids <- as.character(records$military_id[matched])
  } else if (identical(provider, "fndu_doria")) {
    parent_ids <- gsub("_", "/", stems, fixed = TRUE)
    file_ids <- parent_ids
    matched <- match(tolower(parent_ids), record_keys)
    file_provider_ids <- as.character(records$provider_record_id[matched])
    file_military_ids <- as.character(records$military_id[matched])
  } else if (identical(provider, "fak_esploro")) {
    valid_name <- grepl("^[0-9]+_[0-9]+$", stems)
    fallback_name <- grepl("^[0-9]+$", stems)
    keep_name <- valid_name | fallback_name
    pdf_paths <- pdf_paths[keep_name]
    pdf_info <- pdf_info[keep_name, , drop = FALSE]
    stems <- stems[keep_name]
    parent_ids <- ifelse(valid_name[keep_name], sub("_.*$", "", stems), stems)
    file_ids <- ifelse(valid_name[keep_name], sub("^[^_]+_", "", stems), stems)
    matched <- match(tolower(parent_ids), record_keys)
    file_provider_ids <- file_ids
    file_military_ids <- mp_make_id("fak_esploro", paste(parent_ids, file_ids, sep = ":"), provider_id_type = "file")
  } else if (identical(provider, "nduc_nva")) {
    valid_name <- grepl("^[^_]+_.+$", stems)
    pdf_paths <- pdf_paths[valid_name]
    pdf_info <- pdf_info[valid_name, , drop = FALSE]
    stems <- stems[valid_name]
    parent_ids <- sub("_.*$", "", stems)
    file_ids <- sub("^[^_]+_", "", stems)
    matched <- match(tolower(parent_ids), record_keys)
    file_provider_ids <- file_ids
    file_military_ids <- mp_make_id("nduc_nva", paste(parent_ids, file_ids, sep = ":"), provider_id_type = "file")
  } else {
    stop("File manifest parsing is not implemented for provider: ", provider, call. = FALSE)
  }

  keep <- !is.na(matched)
  if (!any(keep)) return(.mp_empty_file_manifest())
  pdf_paths <- pdf_paths[keep]
  pdf_info <- pdf_info[keep, , drop = FALSE]
  file_ids <- file_ids[keep]
  file_provider_ids <- file_provider_ids[keep]
  file_military_ids <- file_military_ids[keep]
  record_rows <- records[matched[keep], , drop = FALSE]
  path_directories <- dirname(pdf_paths)
  unique_directories <- unique(path_directories)
  normalized_directories <- normalizePath(
    unique_directories, winslash = "/", mustWork = TRUE
  )
  local_paths <- file.path(
    normalized_directories[match(path_directories, unique_directories)],
    basename(pdf_paths)
  )

  fallback <- function(primary, candidates) {
    if (!is.null(primary)) return(rep(as.character(primary), nrow(record_rows)))
    hit <- candidates[candidates %in% names(record_rows)][1L]
    if (length(hit) && !is.na(hit)) as.character(record_rows[[hit]]) else rep(NA_character_, nrow(record_rows))
  }

  out <- data.frame(
    manifest_schema_version = "file_manifest_v1",
    repository = rep(as.character(repository), nrow(record_rows)),
    provider_id = as.character(record_rows$provider_id),
    collection_label = fallback(collection_label, c("collection_titles", "pme_org_names")),
    collection_id = fallback(collection_id, c("collection_ids", "pme_org_ids")),
    record_military_id = as.character(record_rows$military_id),
    file_military_id = file_military_ids,
    provider_record_id = as.character(record_rows$provider_record_id),
    provider_file_id = file_ids,
    record_id = fallback(NULL, c("record_id", "native_id", "ad_number")),
    title = fallback(NULL, "title"),
    creator = fallback(NULL, c("creator", "authors")),
    year = fallback(NULL, c("creation_year", "year")),
    file_name = basename(pdf_paths),
    local_path = local_paths,
    file_size_bytes = as.numeric(pdf_info$size),
    file_extension = tolower(tools::file_ext(pdf_paths)),
    file_content_type = .mp_file_content_type_from_extension(tools::file_ext(pdf_paths)),
    pdf_status = ifelse(tolower(tools::file_ext(pdf_paths)) == "pdf", "available_local", "available_local_non_pdf"),
    file_status = "available_local",
    manifest_updated_at = rep(format(updated_at, "%Y-%m-%d %H:%M:%S"), nrow(record_rows)),
    stringsAsFactors = FALSE
  )
  out <- out[!duplicated(out$file_military_id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_update_file_manifest <- function(data, path) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  if (!"file_military_id" %in% names(data)) {
    stop("data must contain file_military_id.", call. = FALSE)
  }
  existing <- if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else .mp_empty_file_manifest()
  columns <- names(.mp_empty_file_manifest())
  add_columns <- function(x) {
    for (column in setdiff(columns, names(x))) x[[column]] <- NA
    x[, columns, drop = FALSE]
  }
  existing <- add_columns(existing)
  data <- add_columns(data)
  replace_ids <- unique(as.character(data$file_military_id))
  existing <- existing[!as.character(existing$file_military_id) %in% replace_ids, , drop = FALSE]
  out <- rbind(existing, data)
  out <- out[!is.na(out$file_military_id) & nzchar(out$file_military_id), , drop = FALSE]
  out <- out[order(out$repository, out$record_military_id, out$file_military_id), , drop = FALSE]
  rownames(out) <- NULL

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp")
  utils::write.csv(out, temporary, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  if (!file.rename(temporary, path)) {
    if (!file.copy(temporary, path, overwrite = TRUE)) {
      stop("Could not write file manifest: ", path, call. = FALSE)
    }
    unlink(temporary)
  }
  invisible(out)
}

.mp_empty_file_manifest <- function() {
  data.frame(
    manifest_schema_version = character(), repository = character(), provider_id = character(),
    collection_label = character(), collection_id = character(), record_military_id = character(),
    file_military_id = character(), provider_record_id = character(), provider_file_id = character(),
    record_id = character(), title = character(), creator = character(), year = character(),
    file_name = character(), local_path = character(), file_size_bytes = numeric(),
    file_extension = character(), file_content_type = character(),
    pdf_status = character(), file_status = character(),
    manifest_updated_at = character(), stringsAsFactors = FALSE
  )
}

.mp_file_content_type_from_extension <- function(extension) {
  extension <- tolower(trimws(as.character(extension)))
  out <- rep(NA_character_, length(extension))
  out[extension == "pdf"] <- "application/pdf"
  out[extension == "doc"] <- "application/msword"
  out[extension == "docx"] <- "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
  out[extension == "xls"] <- "application/vnd.ms-excel"
  out[extension == "xlsx"] <- "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  out[extension == "ppt"] <- "application/vnd.ms-powerpoint"
  out[extension == "pptx"] <- "application/vnd.openxmlformats-officedocument.presentationml.presentation"
  out[extension == "txt"] <- "text/plain"
  out[extension == "html"] <- "text/html"
  out[extension == "jpg"] <- "image/jpeg"
  out[extension == "jpeg"] <- "image/jpeg"
  out[extension == "png"] <- "image/png"
  out[extension == "gif"] <- "image/gif"
  out[extension == "zip"] <- "application/zip"
  out[extension == "bin"] <- "application/octet-stream"
  out
}
