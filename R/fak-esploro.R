# Royal Danish Defence College / Forsvarsakademiet Esploro mapper.

mp_get_fak_esploro_collections <- function() {
  data.frame(
    collection_id = c(
      "RDDCpublications", "ETDFLOS", "ETDHO", "ETDSOS", "ETDMMS", "ETDJSSC"
    ),
    collection_label = c(
      "FAK Forlag publications",
      "Thesis collection - Royal Danish Air",
      "Thesis collection - Royal Danish Military",
      "Thesis collection - Royal Danish Naval",
      "Thesis collection - Master of Military",
      "Thesis collection - Joint Senior Staff"
    ),
    collection_type = c("publication", rep("thesis", 5L)),
    aliases = c(
      "rddc; fak forlag; publications; forlag",
      "air; royal danish air; air officer; flyvevaernets officersskole",
      "army; military; royal danish military; haerens officersskole",
      "naval; navy; royal danish naval; soevaernets officersskole",
      "master; master of military; military studies; master i militaere",
      "joint senior staff; jssc; staff"
    ),
    stringsAsFactors = FALSE
  )
}

mp_map_fak_esploro <- function(export_dir = .mp_default_export_dir(),
                               collection = "all",
                               max_records = Inf,
                               sleep = 0.1,
                               write = TRUE,
                               verbose = TRUE,
                               fetcher = NULL) {
  if (is.na(max_records) || max_records < 1) stop("max_records must be positive or Inf.", call. = FALSE)
  if (is.na(sleep) || sleep < 0) stop("sleep must be non-negative.", call. = FALSE)
  if (is.null(fetcher)) fetcher <- .mp_fetch_fak_esploro_json

  scope <- .mp_normalize_fak_collection_scope(collection)
  # A limited harvest (finite max_records) stops collecting IDs once it has
  # enough, instead of paging through every collection first.
  membership <- .mp_fak_collection_membership(fetcher = fetcher, max_ids = max_records)
  ids <- .mp_fak_scope_ids(scope, fetcher = fetcher, membership = membership, max_ids = max_records)
  source_counts <- attr(ids, "source_counts") %||% integer()
  ids <- ids[!duplicated(ids)]
  if (is.finite(max_records)) ids <- utils::head(ids, as.integer(max_records))

  pages <- data.frame(
    source = names(source_counts),
    records = as.integer(source_counts),
    fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE
  )

  rows <- vector("list", length(ids))
  progress <- if (isTRUE(verbose) && length(ids) > 25L) {
    utils::txtProgressBar(min = 0, max = length(ids), style = 3)
  } else NULL
  on.exit(if (!is.null(progress)) close(progress), add = TRUE)
  for (i in seq_along(ids)) {
    if (isTRUE(verbose) && is.null(progress)) {
      cat(sprintf(
        "[%s] FAK Esploro metadata %d/%d: %s\n",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"), i, length(ids), ids[[i]]
      ))
      utils::flush.console()
    }
    rows[[i]] <- .mp_parse_fak_esploro_record(
      ids[[i]],
      .mp_fetch_fak_esploro_viewer(ids[[i]], fetcher = fetcher),
      membership = membership
    )
    if (!is.null(progress)) utils::setTxtProgressBar(progress, i)
    if (sleep > 0 && i < length(ids)) Sys.sleep(sleep)
  }
  if (!is.null(progress)) {
    close(progress)
    progress <- NULL
  }

  records <- if (length(rows)) do.call(rbind, rows) else .mp_empty_fak_esploro_records()
  records <- records[!duplicated(records$military_id), , drop = FALSE]
  records <- records[order(records$creation_year, records$title, records$provider_record_id), , drop = FALSE]
  rownames(records) <- NULL
  summary <- .mp_fak_esploro_summary(records)
  if (isTRUE(write)) {
    mp_write_fak_esploro_v1(records, summary = summary, pages = pages, export_dir = export_dir)
  }
  list(records = records, summary = summary, pages = pages)
}

mp_write_fak_esploro_v1 <- function(records,
                                    summary = NULL,
                                    pages = NULL,
                                    export_dir = .mp_default_export_dir()) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  .mp_write_rds(records, file.path(export_dir, "fak_esploro_v1_latest.rds"))
  .mp_write_csv(mp_prepare_public_metadata(records), file.path(export_dir, "fak_esploro_v1_latest.csv"))
  if (!is.null(summary)) .mp_write_csv(summary, file.path(export_dir, "fak_esploro_summary_latest.csv"))
  if (!is.null(pages)) .mp_write_csv(pages, file.path(export_dir, "fak_esploro_pages_latest.csv"))
  invisible(records)
}

mp_read_fak_esploro_v1 <- function(export_dir = .mp_default_export_dir(),
                                   format = c("rds", "csv")) {
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0("fak_esploro_v1_latest.", ext))
  if (!file.exists(path)) stop("FAK Esploro artifact not found: ", path, call. = FALSE)
  if (identical(format, "rds")) readRDS(path) else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

mp_filter_fak_esploro <- function(records, collection = "all") {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  scope <- .mp_normalize_fak_collection_scope(collection)
  if (identical(scope$type, "all")) return(records)
  if (identical(scope$type, "research_etd")) {
    out <- records[tolower(records$is_research_etd) %in% c("true", "1") | grepl("ETD", records$resource_type, fixed = TRUE), , drop = FALSE]
  } else if (identical(scope$type, "fak_unit")) {
    out <- records[grepl("45FBI_INST___FAK", records$unit_codes, fixed = TRUE), , drop = FALSE]
  } else {
    out <- records[vapply(records$collection_ids, function(x) {
      any(scope$collection_ids %in% unlist(strsplit(ifelse(is.na(x), "", x), "\\s*;\\s*"), use.names = FALSE))
    }, logical(1L), USE.NAMES = FALSE), , drop = FALSE]
  }
  rownames(out) <- NULL
  out
}

.mp_normalize_fak_collection_scope <- function(collection = "all") {
  if (length(collection) == 1L && is.na(collection)) collection <- "all"
  values <- tolower(trimws(unlist(strsplit(paste(collection, collapse = ";"), "\\s*[,;]\\s*"), use.names = FALSE)))
  values <- values[nzchar(values)]
  if (!length(values) || any(values %in% c("all", "everything", "*"))) {
    return(list(type = "all", collection_ids = character()))
  }
  if (any(values %in% c("research", "all_research", "college_output", "outputs"))) {
    return(list(type = "all", collection_ids = character()))
  }
  if (any(values %in% c("researchetd", "research_etd", "etd", "theses", "thesis"))) {
    return(list(type = "research_etd", collection_ids = character()))
  }
  if (any(values %in% c("fak", "fak_unit", "royal_danish_defence_college", "college"))) {
    return(list(type = "fak_unit", collection_ids = character()))
  }
  registry <- mp_get_fak_esploro_collections()
  aliases <- stats::setNames(registry$collection_id, tolower(registry$collection_id))
  alias_rows <- strsplit(registry$aliases, "\\s*;\\s*")
  for (i in seq_along(alias_rows)) {
    aliases[tolower(alias_rows[[i]])] <- registry$collection_id[[i]]
  }
  mapped <- vapply(values, function(value) {
    if (value %in% names(aliases)) return(unname(aliases[[value]]))
    stop("Unsupported FAK Esploro collection: ", value, call. = FALSE)
  }, character(1L), USE.NAMES = FALSE)
  list(type = "collections", collection_ids = unique(mapped))
}

.mp_fak_scope_ids <- function(scope, fetcher, membership, max_ids = Inf) {
  source_counts <- integer()
  if (identical(scope$type, "all")) {
    ids <- .mp_fak_search_ids("any,contains,*", scope = "Research", enable_asterisk_search = TRUE, fetcher = fetcher, max_ids = max_ids)
    source_counts["Research"] <- length(ids)
  } else if (identical(scope$type, "research_etd")) {
    ids <- .mp_fak_search_ids("any,contains,*", scope = "ResearchETD", enable_asterisk_search = TRUE, fetcher = fetcher, max_ids = max_ids)
    source_counts["ResearchETD"] <- length(ids)
  } else if (identical(scope$type, "fak_unit")) {
    ids <- .mp_fak_search_ids("any,contains,*", scope = "Research", unit = "45FBI_INST___FAK", enable_asterisk_search = TRUE, fetcher = fetcher, max_ids = max_ids)
    source_counts["FAK_unit"] <- length(ids)
  } else {
    ids <- character()
    for (collection_id in scope$collection_ids) {
      hit <- membership[membership$collection_id == collection_id, "provider_record_id"]
      ids <- c(ids, hit)
      source_counts[collection_id] <- length(hit)
    }
  }
  attr(ids, "source_counts") <- source_counts
  ids
}

.mp_fak_collection_membership <- function(fetcher, max_ids = Inf) {
  registry <- mp_get_fak_esploro_collections()
  rows <- list()
  for (i in seq_len(nrow(registry))) {
    ids <- .mp_fak_search_ids(
      paste0("esploro_asset_collection,exact,", registry$collection_id[[i]]),
      scope = "Research",
      enable_asterisk_search = FALSE,
      fetcher = fetcher,
      max_ids = max_ids
    )
    rows[[i]] <- data.frame(
      provider_record_id = ids,
      collection_id = registry$collection_id[[i]],
      collection_label = registry$collection_label[[i]],
      collection_type = registry$collection_type[[i]],
      stringsAsFactors = FALSE
    )
  }
  if (length(rows)) do.call(rbind, rows) else data.frame(
    provider_record_id = character(), collection_id = character(),
    collection_label = character(), collection_type = character(), stringsAsFactors = FALSE
  )
}

.mp_fak_search_ids <- function(q,
                               scope = "Research",
                               unit = NULL,
                               enable_asterisk_search = TRUE,
                               limit = 100L,
                               fetcher = .mp_fetch_fak_esploro_json,
                               max_ids = Inf) {
  if (is.finite(max_ids)) limit <- as.integer(min(limit, max(1, max_ids)))
  offset <- 0L
  ids <- character()
  total <- NA_integer_
  repeat {
    url <- .mp_fak_search_url(
      q = q, scope = scope, offset = offset, limit = limit, unit = unit,
      enable_asterisk_search = enable_asterisk_search
    )
    parsed <- fetcher(url)
    if (is.na(total)) total <- as.integer(parsed$info$total %||% 0L)
    docs <- parsed$docs %||% list()
    page_ids <- vapply(docs, function(x) as.character(x$id %||% NA_character_), character(1L), USE.NAMES = FALSE)
    ids <- c(ids, page_ids[!is.na(page_ids) & nzchar(page_ids)])
    if (length(ids) >= total || !length(page_ids) || length(ids) >= max_ids) break
    offset <- offset + as.integer(limit)
  }
  ids
}

.mp_fetch_fak_esploro_viewer <- function(mms_id, fetcher = .mp_fetch_fak_esploro_json) {
  fetcher(.mp_fak_viewer_url(mms_id))
}

.mp_parse_fak_esploro_record <- function(mms_id, viewer, membership) {
  md <- viewer$metadata %||% list()
  files <- viewer$files %||% list()
  field <- function(label, collapse = "; ") {
    values <- vapply(md, function(x) {
      if (identical(as.character(x$label %||% ""), label)) .mp_fak_clean_text(x$value %||% NA_character_) else NA_character_
    }, character(1L), USE.NAMES = FALSE)
    values <- unique(values[!is.na(values) & nzchar(values)])
    if (length(values)) paste(values, collapse = collapse) else NA_character_
  }
  fields_multi <- function(label) field(label, collapse = "; ")
  file_rows <- .mp_fak_files_table(files)
  hit <- membership[membership$provider_record_id == as.character(mms_id), , drop = FALSE]
  collection_ids <- if (nrow(hit)) paste(unique(hit$collection_id), collapse = "; ") else NA_character_
  collection_labels <- if (nrow(hit)) paste(unique(hit$collection_label), collapse = "; ") else NA_character_
  published <- field("Published")
  year <- suppressWarnings(as.integer(.mp_fak_first_regex(published, "([12][0-9]{3})")))
  title <- field("Title")
  authors <- fields_multi("Author/Creator")
  full_record_url <- paste0("https://research.fak.dk/esploro/outputs/", mms_id, "?institution=45FBI_INST")
  url_fulltext <- if (nrow(file_rows)) file_rows$download_url[[1L]] else NA_character_
  restricted <- nrow(file_rows) && any(file_rows$is_restricted %in% TRUE)
  data.frame(
    schema_version = "fak_esploro_v1",
    dataset_id = "fak_esploro",
    military_id = mp_make_id("fak_esploro", as.character(mms_id), provider_id_type = "mms"),
    provider_id = "fak_esploro",
    provider_record_id = as.character(mms_id),
    provider_id_type = "mms",
    record_id = paste0("mms:", mms_id),
    native_id = as.character(mms_id),
    title = title,
    creator = authors,
    authors = authors,
    contributors = fields_multi("Contributor"),
    publisher = field("Publisher"),
    published = published,
    creation_year = year,
    year = year,
    language = field("Language"),
    resource_type = field("Asset type"),
    subjects = fields_multi("Keyword"),
    abstract = field("Abstract"),
    collection_ids = collection_ids,
    collection_titles = collection_labels,
    unit_codes = NA_character_,
    source_system = "fak_esploro_public",
    source_record_id = paste0("fak_esploro:", mms_id),
    has_digital_claim = nrow(file_rows) > 0L,
    delivery_access_status = if (nrow(file_rows)) {
      if (restricted) "restricted_file_claim" else "verified_direct_pdf"
    } else "no_file"
    ,
    full_record_url = full_record_url,
    url_landing = full_record_url,
    url_fulltext = url_fulltext,
    pdf_file_pid = if (nrow(file_rows)) file_rows$file_pid[[1L]] else NA_character_,
    pdf_file_name = if (nrow(file_rows)) file_rows$label[[1L]] else NA_character_,
    pdf_content_type = if (nrow(file_rows)) file_rows$content_type[[1L]] else NA_character_,
    pdf_all_file_pids = if (nrow(file_rows)) paste(file_rows$file_pid, collapse = "; ") else NA_character_,
    is_research_etd = grepl("^ETD", field("Asset type") %||% "", ignore.case = TRUE),
    degree_program = field("Degree program"),
    degree_level_raw = field("Degree level"),
    degree_name = field("Degree name"),
    degree_grantor = field("Degree grantor"),
    date_harvested = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE
  )
}

.mp_fak_files_table <- function(files) {
  if (is.null(files) || !length(files)) return(.mp_empty_fak_files())
  if (is.data.frame(files)) files <- lapply(seq_len(nrow(files)), function(i) as.list(files[i, , drop = FALSE]))
  rows <- lapply(files, function(x) {
    download_url <- as.character(x$downloadUrl %||% NA_character_)
    file_pid <- .mp_fak_query_param(download_url, "filePid")
    data.frame(
      label = .mp_fak_clean_text(x$label %||% NA_character_),
      file_pid = file_pid,
      url = as.character(x$url %||% NA_character_),
      thumbnail = as.character(x$thumbnail %||% NA_character_),
      content_type = as.character(x$contentType %||% NA_character_),
      download_url = download_url,
      is_restricted = isTRUE(x$isResricted %||% FALSE),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out[
    !is.na(out$download_url) & nzchar(out$download_url) &
      !is.na(out$file_pid) & nzchar(out$file_pid) &
      !grepl("^LINK_", out$file_pid, ignore.case = TRUE),
    ,
    drop = FALSE
  ]
}

.mp_empty_fak_files <- function() {
  data.frame(
    label = character(), file_pid = character(), url = character(), thumbnail = character(),
    content_type = character(), download_url = character(), is_restricted = logical(),
    stringsAsFactors = FALSE
  )
}

.mp_fak_search_url <- function(q,
                               scope = "Research",
                               offset = 0L,
                               limit = 100L,
                               unit = NULL,
                               enable_asterisk_search = TRUE,
                               institution = "45FBI_INST",
                               lang = "en",
                               sort = "date_d") {
  params <- c(
    institution = institution,
    q = q,
    scope = scope,
    tab = "Research",
    offset = as.character(offset),
    limit = as.character(limit),
    sort = sort,
    lang = lang,
    enableAsteriskSearch = if (isTRUE(enable_asterisk_search)) "true" else "false"
  )
  if (!is.null(unit) && nzchar(unit)) params <- c(params, unit = unit)
  paste0(
    "https://research.fak.dk/esplorows/rest/research/simpleSearch/assets?",
    paste(names(params), utils::URLencode(params, reserved = TRUE), sep = "=", collapse = "&")
  )
}

.mp_fak_viewer_url <- function(mms_id,
                               institution = "45FBI_INST",
                               lang = "en") {
  paste0(
    "https://research.fak.dk/esplorows/rest/research/viewer/representationInfo?",
    "institution=", utils::URLencode(institution, reserved = TRUE),
    "&mmsId=", utils::URLencode(as.character(mms_id), reserved = TRUE),
    "&lang=", utils::URLencode(lang, reserved = TRUE)
  )
}

.mp_fetch_fak_esploro_json <- function(url, timeout = 120) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("The jsonlite package is required for FAK Esploro harvesting.", call. = FALSE)
  }
  tryCatch(
    .mp_http_get_json(url, timeout = timeout),
    error = function(e) {
      stop("Failed to fetch FAK Esploro JSON: ", url, " (", conditionMessage(e), ")", call. = FALSE)
    }
  )
}

.mp_fak_esploro_summary <- function(records) {
  if (!nrow(records)) return(data.frame(section = "overview", value = "records", n = 0L, stringsAsFactors = FALSE))
  stack <- function(values, section) {
    values <- unlist(strsplit(ifelse(is.na(values), "", as.character(values)), "\\s*;\\s*"), use.names = FALSE)
    values <- values[nzchar(values)]
    if (!length(values)) return(data.frame(section = character(), value = character(), n = integer(), stringsAsFactors = FALSE))
    tab <- sort(table(values), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  rbind(
    data.frame(section = "overview", value = "records", n = nrow(records), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "records_with_pdf", n = sum(!is.na(records$url_fulltext) & nzchar(records$url_fulltext)), stringsAsFactors = FALSE),
    stack(records$collection_ids, "collection_id"),
    stack(records$resource_type, "resource_type"),
    stack(records$creation_year, "year")
  )
}

.mp_empty_fak_esploro_records <- function() {
  data.frame(
    schema_version = character(), dataset_id = character(), military_id = character(),
    provider_id = character(), provider_record_id = character(), provider_id_type = character(),
    record_id = character(), native_id = character(), title = character(), creator = character(),
    authors = character(), contributors = character(), publisher = character(), published = character(),
    creation_year = integer(), year = integer(), language = character(), resource_type = character(),
    subjects = character(), abstract = character(), collection_ids = character(),
    collection_titles = character(), unit_codes = character(), source_system = character(),
    source_record_id = character(), has_digital_claim = logical(),
    delivery_access_status = character(), full_record_url = character(), url_landing = character(),
    url_fulltext = character(), pdf_file_pid = character(), pdf_file_name = character(),
    pdf_content_type = character(), pdf_all_file_pids = character(), is_research_etd = logical(),
    date_harvested = character(), stringsAsFactors = FALSE
  )
}

.mp_fak_query_param <- function(url, param) {
  if (is.null(url) || is.na(url) || !nzchar(url)) return(NA_character_)
  pattern <- paste0("(?:[?&])", param, "=([^&]+)")
  hit <- .mp_fak_first_regex(url, pattern)
  if (is.na(hit)) NA_character_ else utils::URLdecode(hit)
}

.mp_fak_first_regex <- function(x, pattern) {
  if (length(x) == 0L || is.na(x)) return(NA_character_)
  m <- regexec(pattern, x, perl = TRUE, ignore.case = TRUE)
  hit <- regmatches(x, m)[[1L]]
  if (!length(hit)) return(NA_character_)
  if (length(hit) > 1L) hit[[2L]] else hit[[1L]]
}

.mp_fak_clean_text <- function(x) {
  if (length(x) == 0L) return(character())
  out <- as.character(x)
  out[is.na(out)] <- NA_character_
  out <- gsub("<[^>]+>", " ", out, perl = TRUE)
  out <- gsub("&nbsp;", " ", out, fixed = TRUE)
  out <- gsub("&lt;", "<", out, fixed = TRUE)
  out <- gsub("&gt;", ">", out, fixed = TRUE)
  out <- gsub("&amp;", "&", out, fixed = TRUE)
  out <- gsub("&quot;", "\"", out, fixed = TRUE)
  out <- gsub("&apos;", "'", out, fixed = TRUE)
  out <- gsub("\\s+", " ", out, perl = TRUE)
  trimws(enc2utf8(out))
}
