# Generic filtering and summarisation helpers.

mp_filter_records <- function(data,
                              provider = NULL,
                              years = NULL,
                              resource_types = NULL,
                              collection_ids = NULL,
                              delivery_status = NULL,
                              digital_only = FALSE,
                              source_codes = NULL,
                              org_ids = NULL,
                              confidence_tiers = NULL,
                              pdf_status = NULL,
                              pdf_coverage = NULL,
                              core_only = FALSE,
                              custom_filter = NULL) {
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  out <- data

  if (!is.null(provider)) {
    .mp_require_column(out, "provider_id")
    out <- out[out$provider_id %in% provider, , drop = FALSE]
  }

  if (!is.null(years)) {
    column <- .mp_first_existing_column(out, c("year", "creation_year"), "year")
    out <- out[suppressWarnings(as.integer(out[[column]])) %in% as.integer(years), , drop = FALSE]
  }

  if (!is.null(resource_types)) {
    column <- .mp_first_existing_column(out, c("resource_type", "doc_type"), "resource type")
    out <- out[trimws(as.character(out[[column]])) %in% resource_types, , drop = FALSE]
  }

  if (!is.null(collection_ids)) {
    .mp_require_column(out, "collection_ids")
    pattern <- paste0("(^|;\\s*)(", paste(.mp_escape_regex(collection_ids), collapse = "|"), ")(\\s*;|$)")
    out <- out[grepl(pattern, out$collection_ids), , drop = FALSE]
  }

  if (!is.null(delivery_status)) {
    .mp_require_column(out, "delivery_access_status")
    out <- out[out$delivery_access_status %in% delivery_status, , drop = FALSE]
  }

  if (isTRUE(digital_only)) {
    column <- .mp_first_existing_column(out, c("has_digital_claim"), "digital claim")
    out <- out[!is.na(out[[column]]) & as.logical(out[[column]]), , drop = FALSE]
  }

  if (!is.null(source_codes)) {
    .mp_require_column(out, "corporate_source_code")
    out <- out[trimws(as.character(out$corporate_source_code)) %in% source_codes, , drop = FALSE]
  }

  if (!is.null(org_ids)) {
    .mp_require_column(out, "pme_org_ids")
    pattern <- paste0("(^|;\\s*)(", paste(.mp_escape_regex(org_ids), collapse = "|"), ")(\\s*;|$)")
    out <- out[grepl(pattern, out$pme_org_ids), , drop = FALSE]
  }

  if (!is.null(confidence_tiers)) {
    .mp_require_column(out, "pme_confidence_tier")
    out <- out[out$pme_confidence_tier %in% confidence_tiers, , drop = FALSE]
  }

  if (!is.null(pdf_status)) {
    .mp_require_column(out, "pdf_status_v1")
    out <- out[out$pdf_status_v1 %in% pdf_status, , drop = FALSE]
  }

  if (!is.null(pdf_coverage)) {
    .mp_require_column(out, "pdf_coverage_group")
    out <- out[out$pdf_coverage_group %in% pdf_coverage, , drop = FALSE]
  }

  if (isTRUE(core_only)) {
    .mp_require_column(out, "pme_core_v1")
    out <- out[as.integer(out$pme_core_v1) == 1L, , drop = FALSE]
  }

  if (!is.null(custom_filter)) {
    if (!is.function(custom_filter)) {
      stop("custom_filter must be a function.", call. = FALSE)
    }
    keep <- custom_filter(out)
    if (!is.logical(keep) || length(keep) != nrow(out)) {
      stop("custom_filter must return one logical value per row.", call. = FALSE)
    }
    out <- out[keep & !is.na(keep), , drop = FALSE]
  }

  rownames(out) <- NULL
  out
}

mp_summarize_collection <- function(data) {
  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  stack_counts <- function(column, section) {
    if (!column %in% names(data)) {
      return(data.frame(section = character(0L), value = character(0L), n = integer(0L)))
    }
    tab <- sort(table(data[[column]], useNA = "ifany"), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  stack_first <- function(columns, section) {
    column <- columns[columns %in% names(data)][1L]
    if (is.na(column)) return(data.frame(section = character(), value = character(), n = integer()))
    stack_counts(column, section)
  }
  stack_multivalue <- function(column, section) {
    if (!column %in% names(data)) return(data.frame(section = character(), value = character(), n = integer()))
    values <- trimws(unlist(strsplit(ifelse(is.na(data[[column]]), "", as.character(data[[column]])), ";", fixed = TRUE)))
    values <- values[nzchar(values)]
    if (!length(values)) return(data.frame(section = character(), value = character(), n = integer()))
    tab <- sort(table(values), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }

  overview <- data.frame(
    section = "overview",
    value = c("records", "unique_military_id", "duplicate_military_id"),
    n = c(
      nrow(data),
      if ("military_id" %in% names(data)) length(unique(data$military_id)) else NA_integer_,
      if ("military_id" %in% names(data)) sum(duplicated(data$military_id)) else NA_integer_
    ),
    stringsAsFactors = FALSE
  )

  rbind(
    overview,
    stack_counts("provider_id", "provider"),
    stack_counts("provider_id_type", "provider_id_type"),
    stack_first(c("year", "creation_year"), "year"),
    stack_first(c("resource_type", "doc_type"), "resource_type"),
    stack_multivalue("collection_ids", "collection_id"),
    stack_counts("delivery_access_status", "delivery_access_status"),
    stack_counts("pme_confidence_tier", "pme_confidence_tier"),
    stack_counts("pdf_status_v1", "pdf_status_v1"),
    stack_counts("pdf_coverage_group", "pdf_coverage_group")
  )
}

.mp_require_column <- function(data, column) {
  if (!column %in% names(data)) {
    stop("data must include column: ", column, call. = FALSE)
  }
  invisible(TRUE)
}

.mp_escape_regex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

.mp_first_existing_column <- function(data, choices, label) {
  found <- choices[choices %in% names(data)]
  if (!length(found)) stop("data must include a ", label, " column.", call. = FALSE)
  found[[1L]]
}
