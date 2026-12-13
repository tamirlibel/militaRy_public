# Norwegian Defence University College / Forsvarets hogskole NVA mapper.

.mp_nduc_nva_org_uri <- function() {
  "https://api.nva.unit.no/cristin/organization/1627.0.0.0"
}

mp_get_nduc_nva_units <- function() {
  data.frame(
    unit_id = c(
      "nduc_air_force_academy", "nduc_naval_academy",
      "nduc_military_academy", "nduc_cyber_academy",
      "nduc_defence_studies", "nduc_staff_college",
      "nduc_nco_school", "nduc_language_intelligence"
    ),
    unit_uri = paste0(
      "https://api.nva.unit.no/cristin/organization/",
      c("1627.2.0.0", "1627.3.0.0", "1627.4.0.0", "1627.5.0.0", "1627.7.0.0", "1627.8.0.0", "1627.9.0.0", "1627.60.0.0")
    ),
    unit_label = c(
      "Royal Norwegian Air Force Academy",
      "Royal Norwegian Naval Academy",
      "Norwegian Military Academy",
      "Norwegian Defence Cyber Academy",
      "Norwegian Institute for Defence Studies",
      "Norwegian Defence Command and Staff College",
      "Norwegian Defence NCO School",
      "Norwegian Defence Language and Intelligence Academy"
    ),
    acronym = c("LKSK", "SKSK", "KS", "FIH", "IFF", "FSK", "BEFAL", "SESK"),
    stringsAsFactors = FALSE
  )
}

mp_get_nduc_nva_collections <- function() {
  data.frame(
    collection_id = c(
      "all", "theses", "degree_bachelor", "degree_master", "degree_phd",
      "reports", "research_reports", "working_papers", "basic_reports",
      "service_academies", "air_force_academy", "naval_academy",
      "military_academy", "cyber_academy"
    ),
    collection_label = c(
      "Norwegian Defence University College all NVA outputs",
      "Norwegian Defence University College degree theses",
      "Bachelor theses",
      "Master theses",
      "PhD theses",
      "Reports",
      "Research reports",
      "Working papers",
      "Basic reports",
      "Service academies",
      "Royal Norwegian Air Force Academy",
      "Royal Norwegian Naval Academy",
      "Norwegian Military Academy",
      "Norwegian Defence Cyber Academy"
    ),
    nva_types = c(
      NA_character_,
      "DegreeBachelor; DegreeMaster; DegreePhd",
      "DegreeBachelor",
      "DegreeMaster",
      "DegreePhd",
      "ReportResearch; ReportWorkingPaper; ReportBasic",
      "ReportResearch",
      "ReportWorkingPaper",
      "ReportBasic",
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_
    ),
    unit_ids = c(
      rep(NA_character_, 9L),
      "nduc_air_force_academy; nduc_naval_academy; nduc_military_academy; nduc_cyber_academy",
      "nduc_air_force_academy",
      "nduc_naval_academy",
      "nduc_military_academy",
      "nduc_cyber_academy"
    ),
    aliases = c(
      "everything; outputs; ndu; nduc; fhs; forsvarets hogskole",
      "thesis; degree; degrees; student works",
      "bachelor; ba",
      "master; ma",
      "phd; doctoral; doctorate",
      "report; reports",
      "research report; research_reports",
      "working paper; working_papers",
      "basic report; basic_reports",
      "academies; service academy; service academies; military schools",
      "air; air force; air force academy; lksk; luftkrigsskolen; rnoafa",
      "naval; navy; naval academy; sksk; sjokrigsskolen; sjoekrigsskolen; rnona",
      "army; military; military academy; krigsskolen; ks",
      "cyber; cyber academy; cyberingeniorskolen; cyberingenioerskolen; fih"
    ),
    stringsAsFactors = FALSE
  )
}

mp_map_nduc_nva <- function(export_dir = .mp_default_export_dir(),
                            collection = "all",
                            max_records = Inf,
                            page_size = 100L,
                            sleep = 0.05,
                            write = TRUE,
                            verbose = TRUE,
                            fetcher = NULL) {
  if (is.na(max_records) || max_records < 1) stop("max_records must be positive or Inf.", call. = FALSE)
  page_size <- as.integer(page_size)
  if (is.na(page_size) || page_size < 1L || page_size > 1000L) stop("page_size must be between 1 and 1000.", call. = FALSE)
  if (is.na(sleep) || sleep < 0) stop("sleep must be non-negative.", call. = FALSE)
  if (is.null(fetcher)) fetcher <- .mp_fetch_nduc_nva_json

  scope <- .mp_normalize_nduc_nva_scope(collection)
  types <- scope$nva_types
  units <- scope$unit_uris
  if (!length(types) && length(units)) {
    types <- NA_character_
  } else if (!length(types)) {
    type_buckets <- .mp_nduc_nva_type_buckets(fetcher)
    types <- type_buckets$type
  }
  if (!length(units)) units <- NA_character_

  pages <- list()
  rows <- list()
  total_seen <- 0L
  for (unit in units) {
    for (type in types) {
      offset <- 0L
      total <- NA_integer_
      next_url <- .mp_nduc_nva_search_url(type = type, unit = unit, size = page_size, from = offset)
      repeat {
        parsed <- fetcher(next_url)
        hits <- parsed$hits %||% list()
        if (is.na(total)) total <- as.integer(parsed$totalHits %||% length(hits))
        source <- paste(
          ifelse(is.na(unit), "all_units", .mp_nduc_nva_unit_id_from_uri(unit)),
          ifelse(is.na(type), "all_types", type),
          sep = ":"
        )
        pages[[length(pages) + 1L]] <- data.frame(
          source = source,
          offset = offset,
          records = length(hits),
          total_hits = total,
          fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          stringsAsFactors = FALSE
        )
        if (length(hits)) {
          rows <- c(rows, lapply(hits, .mp_parse_nduc_nva_hit))
          total_seen <- total_seen + length(hits)
        }
        if (isTRUE(verbose)) {
          cat(sprintf(
            "[%s] NDUC NVA %s offset %d: %d/%s records\n",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            source,
            offset,
            min(offset + length(hits), total),
            total
          ))
          utils::flush.console()
        }
        if (!length(hits) || offset + length(hits) >= total || total_seen >= max_records) break
        offset <- offset + length(hits)
        next_url <- parsed$nextResults %||% parsed$nextSearchAfterResults %||% NA_character_
        if (is.na(next_url) || !nzchar(next_url)) break
        if (sleep > 0) Sys.sleep(sleep)
      }
      if (total_seen >= max_records) break
    }
    if (total_seen >= max_records) break
  }

  records <- if (length(rows)) do.call(rbind, rows) else .mp_empty_nduc_nva_records()
  records <- records[!duplicated(records$military_id), , drop = FALSE]
  if (is.finite(max_records)) records <- utils::head(records, as.integer(max_records))
  records <- mp_filter_nduc_nva(records, collection = collection)
  records <- records[order(records$creation_year, records$title, records$provider_record_id), , drop = FALSE]
  rownames(records) <- NULL
  pages <- if (length(pages)) do.call(rbind, pages) else data.frame(source = character(), offset = integer(), records = integer(), total_hits = integer(), fetched_at = character(), stringsAsFactors = FALSE)
  summary <- .mp_nduc_nva_summary(records)

  if (isTRUE(write)) {
    mp_write_nduc_nva_v1(records, summary = summary, pages = pages, export_dir = export_dir, collection = collection)
  }
  list(records = records, summary = summary, pages = pages)
}

mp_write_nduc_nva_v1 <- function(records,
                                 summary = NULL,
                                 pages = NULL,
                                 export_dir = .mp_default_export_dir(),
                                 collection = "all") {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  scope <- .mp_normalize_nduc_nva_scope(collection)
  scope_slug <- .mp_slug_nduc_nva_scope(scope$collection_ids)
  write_set <- function(prefix) {
    .mp_write_rds(records, file.path(export_dir, paste0(prefix, "_latest.rds")))
    .mp_write_csv(mp_prepare_public_metadata(records), file.path(export_dir, paste0(prefix, "_latest.csv")))
    if (!is.null(summary)) .mp_write_csv(summary, file.path(export_dir, paste0(prefix, "_summary_latest.csv")))
    if (!is.null(pages)) .mp_write_csv(pages, file.path(export_dir, paste0(prefix, "_pages_latest.csv")))
  }
  if (identical(scope_slug, "all")) {
    write_set("nduc_nva_v1")
  } else {
    write_set(paste0("nduc_nva_", scope_slug, "_v1"))
  }
  invisible(records)
}

mp_read_nduc_nva_v1 <- function(export_dir = .mp_default_export_dir(),
                                format = c("rds", "csv")) {
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0("nduc_nva_v1_latest.", ext))
  if (!file.exists(path)) stop("NDUC NVA artifact not found: ", path, call. = FALSE)
  if (identical(format, "rds")) readRDS(path) else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

mp_filter_nduc_nva <- function(records, collection = "all") {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  scope <- .mp_normalize_nduc_nva_scope(collection)
  keep <- rep(TRUE, nrow(records))
  if (length(scope$nva_types)) {
    keep <- keep & records$nva_publication_type %in% scope$nva_types
  }
  if (length(scope$unit_ids)) {
    if ("nduc_unit_ids" %in% names(records)) {
      keep <- keep & vapply(records$nduc_unit_ids, function(x) {
        any(scope$unit_ids %in% .mp_split_semicolon(x))
      }, logical(1L), USE.NAMES = FALSE)
    } else {
      keep <- keep & .mp_nduc_nva_text_unit_match(records, scope$unit_ids)
    }
  }
  out <- records[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_expand_nduc_nva_file_candidates <- function(records) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  required <- c("military_id", "provider_id", "provider_record_id", "nva_public_file_ids")
  missing <- setdiff(required, names(records))
  if (length(missing)) stop("records is missing required column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  rows <- list()
  for (i in seq_len(nrow(records))) {
    ids <- .mp_split_semicolon(records$nva_public_file_ids[[i]])
    if (!length(ids)) next
    names <- .mp_split_semicolon(records$nva_public_file_names[[i]] %||% NA_character_)
    mime <- .mp_split_semicolon(records$nva_public_file_mime_types[[i]] %||% NA_character_)
    sizes <- .mp_split_semicolon(records$nva_public_file_sizes[[i]] %||% NA_character_)
    for (j in seq_along(ids)) {
      row <- records[i, , drop = FALSE]
      row$nva_file_identifier <- ids[[j]]
      row$nva_file_name <- names[[min(j, length(names))]] %||% NA_character_
      row$nva_file_mime_type <- mime[[min(j, length(mime))]] %||% NA_character_
      row$nva_file_size <- sizes[[min(j, length(sizes))]] %||% NA_character_
      row$pdf_content_type <- row$nva_file_mime_type
      row$url_fulltext <- .mp_nduc_nva_filelink_url(row$provider_record_id, row$nva_file_identifier)
      rows[[length(rows) + 1L]] <- row
    }
  }
  if (length(rows)) do.call(rbind, rows) else records[0, , drop = FALSE]
}

.mp_fetch_nduc_nva_json <- function(url, timeout = 120) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("The jsonlite package is required for NDUC NVA harvesting.", call. = FALSE)
  }
  tryCatch(
    .mp_http_get_json(url, timeout = timeout),
    error = function(e) stop("NDUC NVA fetch failed: ", conditionMessage(e), call. = FALSE)
  )
}

.mp_nduc_nva_search_url <- function(type = NA_character_, unit = NA_character_, size = 100L, from = 0L) {
  query <- c(
    topLevelOrganization = utils::URLencode(.mp_nduc_nva_org_uri(), reserved = TRUE),
    aggregation = "none",
    size = as.character(as.integer(size)),
    sort = "relevance%2Cidentifier",
    from = as.character(as.integer(from))
  )
  type <- as.character(type)
  if (length(type) == 1L && !is.na(type) && nzchar(type)) {
    query <- c(query, type = utils::URLencode(type, reserved = TRUE))
  }
  unit <- as.character(unit %||% NA_character_)
  if (length(unit) == 1L && !is.na(unit) && nzchar(unit)) {
    query <- c(query, unit = utils::URLencode(unit, reserved = TRUE))
  }
  paste0("https://api.nva.unit.no/search/resources?", paste(names(query), query, sep = "=", collapse = "&"))
}

.mp_nduc_nva_type_buckets <- function(fetcher) {
  url <- paste0(
    "https://api.nva.unit.no/search/resources?",
    "topLevelOrganization=", utils::URLencode(.mp_nduc_nva_org_uri(), reserved = TRUE),
    "&aggregation=all&size=0"
  )
  parsed <- fetcher(url)
  buckets <- parsed$aggregations$type %||% list()
  if (!length(buckets)) return(data.frame(type = NA_character_, count = as.integer(parsed$totalHits %||% 0L), stringsAsFactors = FALSE))
  rows <- lapply(buckets, function(x) {
    data.frame(
      type = .mp_nduc_nva_scalar(x$key %||% NA_character_),
      count = as.integer(x$count %||% 0L),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[!is.na(out$type) & nzchar(out$type), , drop = FALSE]
  out <- out[order(out$count, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.mp_nduc_nva_filelink_url <- function(publication_id, file_id) {
  paste0(
    "https://api.nva.unit.no/publication/",
    utils::URLencode(as.character(publication_id), reserved = TRUE),
    "/filelink/",
    utils::URLencode(as.character(file_id), reserved = TRUE)
  )
}

.mp_parse_nduc_nva_hit <- function(hit) {
  ed <- hit$entityDescription %||% list()
  reference <- ed$reference %||% list()
  instance <- reference$publicationInstance %||% list()
  context <- reference$publicationContext %||% list()
  contributors <- ed$contributors %||% ed$contributorsPreview %||% list()
  creators <- vapply(contributors, function(x) {
    role <- .mp_nduc_nva_scalar(x$role$type %||% "")
    if (!identical(role, "Creator")) return(NA_character_)
    .mp_nduc_nva_scalar(x$identity$name %||% NA_character_)
  }, character(1L), USE.NAMES = FALSE)
  creators <- creators[!is.na(creators) & nzchar(creators)]
  publication_id <- .mp_nduc_nva_publication_id(hit$identifier %||% hit$id)
  files <- .mp_nduc_nva_public_files(hit$associatedArtifacts %||% list())
  handle <- .mp_nduc_nva_identifier(hit$additionalIdentifiers %||% list(), "HandleIdentifier")
  cristin <- .mp_nduc_nva_identifier(hit$additionalIdentifiers %||% list(), "CristinIdentifier")
  year <- .mp_nduc_nva_year(ed$publicationDate %||% instance$submittedDate %||% list())
  publication_type <- .mp_nduc_nva_scalar(instance$type %||% NA_character_)
  collection_ids <- .mp_nduc_nva_collection_ids(publication_type)
  org_ids <- .mp_nduc_nva_contributor_org_ids(hit, contributors)
  unit_ids <- .mp_nduc_nva_unit_ids_from_uris(org_ids)

  data.frame(
    schema_version = "nduc_nva_v1",
    dataset_id = "nduc_nva",
    military_id = mp_make_id("nduc_nva", publication_id, provider_id_type = "publication"),
    provider_id = "nduc_nva",
    provider_record_id = publication_id,
    provider_id_type = "publication",
    nva_publication_id = publication_id,
    nva_record_url = hit$id %||% paste0("https://api.nva.unit.no/publication/", publication_id),
    contributor_organization_uris = paste(org_ids, collapse = "; "),
    nduc_unit_ids = paste(unit_ids, collapse = "; "),
    nduc_unit_titles = paste(.mp_nduc_nva_unit_titles(unit_ids), collapse = "; "),
    handle_url = handle,
    cristin_identifier = cristin,
    title = .mp_nduc_nva_scalar(ed$mainTitle %||% NA_character_),
    creator = paste(creators, collapse = "; "),
    creation_year = year,
    language = .mp_nduc_nva_scalar(ed$language %||% NA_character_),
    abstract = .mp_nduc_nva_scalar(ed$abstract %||% NA_character_),
    nva_publication_type = publication_type,
    nva_publication_context_type = .mp_nduc_nva_scalar(context$type %||% NA_character_),
    publisher = .mp_nduc_nva_scalar(context$publisher$name %||% NA_character_),
    series = .mp_nduc_nva_scalar(context$series$title %||% context$series$name %||% NA_character_),
    files_status = .mp_nduc_nva_scalar(hit$filesStatus %||% NA_character_),
    has_digital_claim = length(files$id) > 0L,
    delivery_access_status = ifelse(length(files$id) > 0L, "has_public_files", "no_public_files"),
    url_fulltext = if (length(files$id)) .mp_nduc_nva_filelink_url(publication_id, files$id[[1L]]) else NA_character_,
    nva_file_identifier = if (length(files$id)) files$id[[1L]] else NA_character_,
    nva_file_name = if (length(files$name)) files$name[[1L]] else NA_character_,
    nva_file_mime_type = if (length(files$mime)) files$mime[[1L]] else NA_character_,
    pdf_content_type = if (length(files$mime)) files$mime[[1L]] else NA_character_,
    nva_public_file_ids = paste(files$id, collapse = "; "),
    nva_public_file_names = paste(files$name, collapse = "; "),
    nva_public_file_mime_types = paste(files$mime, collapse = "; "),
    nva_public_file_sizes = paste(files$size, collapse = "; "),
    downloadable_file_count = length(files$id),
    collection_ids = paste(collection_ids$id, collapse = "; "),
    collection_titles = paste(collection_ids$title, collapse = "; "),
    source_system = "nduc_nva_search_api",
    source_record_id = publication_id,
    source_url = paste0("https://nva.sikt.no/registration/", publication_id),
    full_record_url = paste0("https://nva.sikt.no/registration/", publication_id),
    stringsAsFactors = FALSE
  )
}

.mp_nduc_nva_publication_id <- function(x) {
  x <- .mp_nduc_nva_scalar(x %||% NA_character_)
  x <- sub("^https://api\\.nva\\.unit\\.no/publication/", "", x)
  x
}

.mp_nduc_nva_public_files <- function(artifacts) {
  if (!length(artifacts)) return(list(id = character(), name = character(), mime = character(), size = character()))
  rows <- lapply(artifacts, function(file) {
    type <- file$type %||% NA_character_
    if (!identical(type, "OpenFile")) return(NULL)
    id <- .mp_nduc_nva_scalar(file$identifier %||% NA_character_)
    if (is.na(id) || !nzchar(id)) return(NULL)
    data.frame(
      id = id,
      name = .mp_nduc_nva_scalar(file$name %||% id),
      mime = .mp_nduc_nva_scalar(file$mimeType %||% NA_character_),
      size = .mp_nduc_nva_scalar(file$size %||% NA_character_),
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(list(id = character(), name = character(), mime = character(), size = character()))
  out <- do.call(rbind, rows)
  list(id = out$id, name = out$name, mime = out$mime, size = out$size)
}

.mp_nduc_nva_identifier <- function(ids, type) {
  if (!length(ids)) return(NA_character_)
  values <- vapply(ids, function(x) {
    if (identical(.mp_nduc_nva_scalar(x$type %||% NA_character_), type)) .mp_nduc_nva_scalar(x$value %||% NA_character_) else NA_character_
  }, character(1L), USE.NAMES = FALSE)
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values)) values[[1L]] else NA_character_
}

.mp_nduc_nva_year <- function(date) {
  year <- .mp_nduc_nva_scalar(date$year %||% NA_character_)
  if (length(year) && !is.na(year) && nzchar(as.character(year))) return(as.character(year))
  NA_character_
}

.mp_nduc_nva_scalar <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  if (is.list(x) && !is.data.frame(x)) x <- unlist(x, use.names = FALSE)
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x)) x[[1L]] else NA_character_
}

.mp_nduc_nva_collection_ids <- function(type) {
  type <- as.character(type)
  id <- switch(
    type,
    DegreeBachelor = "degree_bachelor",
    DegreeMaster = "degree_master",
    DegreePhd = "degree_phd",
    ReportResearch = "research_reports",
    ReportWorkingPaper = "working_papers",
    ReportBasic = "basic_reports",
    "all"
  )
  title <- mp_get_nduc_nva_collections()$collection_label[match(id, mp_get_nduc_nva_collections()$collection_id)]
  data.frame(id = id, title = title %||% "NVA outputs", stringsAsFactors = FALSE)
}

.mp_nduc_nva_contributor_org_ids <- function(hit, contributors) {
  ids <- as.character(unlist(hit$contributorOrganizations %||% character(), use.names = FALSE))
  aff <- unlist(lapply(contributors, function(x) {
    affiliations <- x$affiliations %||% list()
    vapply(affiliations, function(a) .mp_nduc_nva_scalar(a$id %||% NA_character_), character(1L), USE.NAMES = FALSE)
  }), use.names = FALSE)
  ids <- unique(c(ids, aff))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  ids
}

.mp_nduc_nva_unit_ids_from_uris <- function(uris) {
  units <- mp_get_nduc_nva_units()
  hit <- units$unit_id[match(uris, units$unit_uri)]
  hit <- hit[!is.na(hit) & nzchar(hit)]
  unique(hit)
}

.mp_nduc_nva_unit_titles <- function(unit_ids) {
  units <- mp_get_nduc_nva_units()
  hit <- units$unit_label[match(unit_ids, units$unit_id)]
  hit <- hit[!is.na(hit) & nzchar(hit)]
  unique(hit)
}

.mp_nduc_nva_unit_id_from_uri <- function(uri) {
  hit <- .mp_nduc_nva_unit_ids_from_uris(uri)
  if (length(hit)) hit[[1L]] else as.character(uri)
}

.mp_nduc_nva_text_unit_match <- function(records, unit_ids) {
  haystack <- paste(
    .mp_record_manifest_col(records, "title"),
    .mp_record_manifest_col(records, "abstract"),
    .mp_record_manifest_col(records, "publisher"),
    .mp_record_manifest_col(records, "series"),
    .mp_record_manifest_col(records, "collection_titles")
  )
  patterns <- c(
    nduc_air_force_academy = "Luftkrigsskolen|Royal Norwegian Air Force Academy|RNoAFA|LKSK",
    nduc_naval_academy = "Sj.krigsskolen|Sjoekrigsskolen|Royal Norwegian Naval Academy|RNoNA|SKSK",
    nduc_military_academy = "(?<![[:alpha:]])Krigsskolen(?![[:alpha:]])|Norwegian Military Academy",
    nduc_cyber_academy = "Cyberingeni.rskolen|Norwegian Defence Cyber Academy|FIH"
  )
  selected <- patterns[names(patterns) %in% unit_ids]
  if (!length(selected)) return(rep(FALSE, nrow(records)))
  grepl(paste(selected, collapse = "|"), haystack, ignore.case = TRUE, perl = TRUE)
}

.mp_normalize_nduc_nva_scope <- function(collection = "all") {
  values <- tolower(trimws(unlist(strsplit(paste(collection, collapse = ";"), "\\s*[,;]\\s*"), use.names = FALSE)))
  values <- values[nzchar(values)]
  if (!length(values) || any(values %in% c("all", "everything", "*"))) {
    return(list(collection_ids = "all", nva_types = character(), unit_ids = character(), unit_uris = character()))
  }
  registry <- mp_get_nduc_nva_collections()
  aliases <- stats::setNames(registry$collection_id, tolower(registry$collection_id))
  alias_rows <- strsplit(registry$aliases, "\\s*;\\s*")
  for (i in seq_along(alias_rows)) aliases[tolower(alias_rows[[i]])] <- registry$collection_id[[i]]
  mapped <- vapply(values, function(value) {
    if (value %in% names(aliases)) return(unname(aliases[[value]]))
    stop("Unsupported NDUC NVA collection: ", value, call. = FALSE)
  }, character(1L), USE.NAMES = FALSE)
  type_rows <- registry[match(unique(mapped), registry$collection_id), "nva_types"]
  types <- unique(.mp_split_semicolon(paste(type_rows, collapse = "; ")))
  types <- types[!is.na(types) & nzchar(types) & !tolower(types) %in% "na"]
  unit_rows <- registry[match(unique(mapped), registry$collection_id), "unit_ids"]
  unit_ids <- unique(.mp_split_semicolon(paste(unit_rows, collapse = "; ")))
  unit_ids <- unit_ids[!is.na(unit_ids) & nzchar(unit_ids) & !tolower(unit_ids) %in% "na"]
  units <- mp_get_nduc_nva_units()
  unit_uris <- units$unit_uri[match(unit_ids, units$unit_id)]
  unit_uris <- unit_uris[!is.na(unit_uris) & nzchar(unit_uris)]
  list(collection_ids = unique(mapped), nva_types = types, unit_ids = unit_ids, unit_uris = unit_uris)
}

.mp_slug_nduc_nva_scope <- function(collection_ids) {
  ids <- collection_ids[!is.na(collection_ids) & nzchar(collection_ids)]
  if (!length(ids) || identical(ids, "all")) return("all")
  slug <- paste(sort(unique(ids)), collapse = "_")
  slug <- tolower(gsub("[^A-Za-z0-9]+", "_", slug))
  gsub("^_|_$", "", slug)
}

.mp_split_semicolon <- function(x) {
  x <- as.character(x %||% NA_character_)
  if (length(x) == 0L || is.na(x[[1L]]) || !nzchar(x[[1L]])) return(character())
  out <- trimws(unlist(strsplit(x[[1L]], "\\s*;\\s*"), use.names = FALSE))
  out[!is.na(out) & nzchar(out)]
}

.mp_nduc_nva_summary <- function(records) {
  stack <- function(column, section) {
    if (!column %in% names(records)) return(data.frame(section = character(), value = character(), n = integer(), stringsAsFactors = FALSE))
    tab <- sort(table(records[[column]], useNA = "ifany"), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  rbind(
    data.frame(section = "overview", value = "metadata_records", n = nrow(records), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "public_file_records", n = sum(records$downloadable_file_count > 0L, na.rm = TRUE), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "public_files", n = sum(as.integer(records$downloadable_file_count), na.rm = TRUE), stringsAsFactors = FALSE),
    stack("nva_publication_type", "publication_type"),
    stack("files_status", "files_status")
  )
}

.mp_empty_nduc_nva_records <- function() {
  data.frame(
    schema_version = character(), dataset_id = character(), military_id = character(),
    provider_id = character(), provider_record_id = character(), provider_id_type = character(),
    nva_publication_id = character(), nva_record_url = character(), handle_url = character(),
    contributor_organization_uris = character(), nduc_unit_ids = character(),
    nduc_unit_titles = character(), cristin_identifier = character(), title = character(), creator = character(),
    creation_year = character(), language = character(), abstract = character(),
    nva_publication_type = character(), nva_publication_context_type = character(),
    publisher = character(), series = character(), files_status = character(),
    has_digital_claim = logical(), delivery_access_status = character(),
    url_fulltext = character(), nva_file_identifier = character(), nva_file_name = character(),
    nva_file_mime_type = character(), pdf_content_type = character(),
    nva_public_file_ids = character(), nva_public_file_names = character(),
    nva_public_file_mime_types = character(), nva_public_file_sizes = character(),
    downloadable_file_count = integer(), collection_ids = character(),
    collection_titles = character(), source_system = character(), source_record_id = character(),
    source_url = character(), full_record_url = character(), stringsAsFactors = FALSE
  )
}

.mp_download_nduc_nva_filelink <- function(url, dest, timeout = 120, validate_pdf = FALSE) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    return(list(ok = FALSE, status = "failed_download", size = NA_real_, error = "jsonlite is required."))
  }
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  meta <- .mp_download_response_file(
    url, tmp, timeout = timeout,
    accept = "application/json,text/plain,*/*;q=0.8"
  )
  if (!isTRUE(meta$ok)) return(meta)
  parsed <- tryCatch(jsonlite::fromJSON(tmp, simplifyVector = FALSE), error = function(e) e)
  if (inherits(parsed, "error") || is.null(parsed$id) || !nzchar(parsed$id)) {
    return(list(ok = FALSE, status = "failed_download", size = NA_real_, error = "NVA filelink did not return a downloadable URL."))
  }
  .mp_download_file(parsed$id, dest, timeout = timeout, validate_pdf = validate_pdf)
}
