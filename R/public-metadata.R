# Public-safe metadata export helpers.

mp_prepare_public_metadata <- function(data,
                                       include_abstract = TRUE,
                                       include_local_paths = FALSE) {
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  public_cols <- c(
    "schema_version",
    "dataset_id",
    "military_id",
    "provider_id",
    "provider_record_id",
    "provider_id_type",
    "record_id",
    "native_id",
    "mms_id",
    "ad_number",
    "title",
    "authors",
    "year",
    "creator",
    "contributor",
    "publisher",
    "creation_date",
    "creation_year",
    "language",
    "resource_type",
    "format",
    "genre",
    "subjects",
    "abstract",
    "doi",
    "issn",
    "oclc_id",
    "place",
    "notes",
    "collection_ids",
    "collection_titles",
    "collection_paths",
    "source_id",
    "source_system",
    "source_record_id",
    "has_digital_claim",
    "delivery_access_status",
    "thumbnail_url",
    "full_record_url",
    "source_row_count",
    "corporate_source",
    "corporate_source_code",
    "doc_type",
    "classification",
    "distribution_code",
    "url_landing",
    "url_fulltext",
    "lastmod",
    "date_harvested",
    "iac_subject_terms_text",
    "descriptor_text",
    "note_text",
    "report_number_text",
    "series_text",
    "document_type_text",
    "pme_org_count",
    "pme_org_link_count",
    "pme_org_ids",
    "pme_org_short_names",
    "pme_org_names",
    "org_link_confidence_tiers",
    "max_confidence_score",
    "pme_confidence_tier",
    "pme_core_v1",
    "pdf_status",
    "pdf_status_v1",
    "pdf_access_status",
    "pdf_size",
    "pdf_coverage_group"
  )

  if (!isTRUE(include_abstract)) {
    public_cols <- setdiff(public_cols, "abstract")
  }
  if (isTRUE(include_local_paths)) {
    public_cols <- c(public_cols, "pdf_path")
  }

  keep <- intersect(public_cols, names(data))
  out <- data[, keep, drop = FALSE]

  if ("pdf_path" %in% names(out) && !isTRUE(include_local_paths)) {
    out$pdf_path <- NULL
  }
  if ("pdf_error" %in% names(out)) {
    out$pdf_error <- NULL
  }

  rownames(out) <- NULL
  out
}

mp_write_public_metadata <- function(data,
                                     path,
                                     include_abstract = TRUE,
                                     include_local_paths = FALSE) {
  public <- mp_prepare_public_metadata(
    data,
    include_abstract = include_abstract,
    include_local_paths = include_local_paths
  )

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    saveRDS(public, path)
  } else {
    utils::write.csv(public, path, row.names = FALSE, fileEncoding = "UTF-8")
  }
  invisible(public)
}
