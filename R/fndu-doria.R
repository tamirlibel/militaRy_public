# Finnish National Defence University Doria thesis mapper.

mp_get_fndu_doria_collections <- function(include_restricted = TRUE) {
  out <- data.frame(
    collection_id = c("fndu_doria_theses", "fndu_doria_restricted_theses"),
    collection_label = c(
      "Maanpuolustuskorkeakoulu - Opinnaytteet / National Defence University - Theses",
      "Maanpuolustuskorkeakoulu - Rajoitetun saatavuuden opinnaytetyot / restricted theses"
    ),
    set_spec = c("col_10024_73992", "col_10024_166881"),
    handle = c("10024/73992", "10024/166881"),
    public_access = c(TRUE, FALSE),
    aliases = c("public; thesis; theses; opinnaytteet", "restricted; rajoitetut"),
    stringsAsFactors = FALSE
  )
  if (!isTRUE(include_restricted)) out <- out[out$public_access, , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_map_fndu_doria_theses <- function(export_dir = .mp_default_export_dir(),
                                     collections = "all",
                                     max_pages = Inf,
                                     sleep = 0.25,
                                     write = TRUE,
                                     verbose = TRUE,
                                     fetcher = NULL,
                                     from = NULL) {
  if (is.na(max_pages) || max_pages < 1) stop("max_pages must be positive or Inf.", call. = FALSE)
  if (is.na(sleep) || sleep < 0) stop("sleep must be non-negative.", call. = FALSE)
  if (is.null(fetcher)) fetcher <- .mp_fetch_fndu_doria_oai

  selected <- .mp_normalize_fndu_doria_collection_scope(collections)
  registry <- mp_get_fndu_doria_collections(include_restricted = TRUE)
  if (!identical(selected, "all")) {
    registry <- registry[registry$collection_id %in% selected, , drop = FALSE]
  }

  records <- list()
  pages <- list()
  page_key <- 0L
  for (i in seq_len(nrow(registry))) {
    collection <- registry[i, , drop = FALSE]
    next_url <- .mp_fndu_doria_oai_url(set_spec = collection$set_spec[[1L]], from = from)
    page_number <- 0L
    repeat {
      if (page_number >= max_pages || is.na(next_url) || !nzchar(next_url)) break
      page_number <- page_number + 1L
      if (isTRUE(verbose)) {
        cat(sprintf(
          "[%s] FNDU Doria %s OAI page %d\n",
          format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          collection$collection_id[[1L]], page_number
        ))
        utils::flush.console()
      }
      xml <- fetcher(next_url)
      parsed <- mp_prepare_fndu_doria_v1(
        xml,
        collection_id = collection$collection_id[[1L]],
        collection_label = collection$collection_label[[1L]]
      )
      records[[length(records) + 1L]] <- parsed
      token <- .mp_fndu_doria_resumption_token(xml)
      page_key <- page_key + 1L
      pages[[page_key]] <- data.frame(
        collection_id = collection$collection_id[[1L]],
        set_spec = collection$set_spec[[1L]],
        page = page_number,
        records = nrow(parsed),
        records_with_pdf = sum(!is.na(parsed$url_fulltext) & nzchar(parsed$url_fulltext)),
        resumption_token = token %||% NA_character_,
        fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        stringsAsFactors = FALSE
      )
      if (isTRUE(write)) .mp_write_fndu_doria_checkpoint(records, pages, export_dir)
      next_url <- if (!is.na(token) && nzchar(token)) .mp_fndu_doria_oai_url(resumption_token = token) else NA_character_
      if (!is.na(next_url) && nzchar(next_url) && sleep > 0) Sys.sleep(sleep)
    }
  }

  records <- if (length(records)) do.call(rbind, records) else .mp_empty_fndu_doria_records()
  records <- records[!duplicated(records$military_id), , drop = FALSE]
  records <- records[order(records$collection_ids, records$creation_year, records$title), , drop = FALSE]
  rownames(records) <- NULL
  pages <- if (length(pages)) do.call(rbind, pages) else data.frame(
    collection_id = character(), set_spec = character(), page = integer(),
    records = integer(), records_with_pdf = integer(), resumption_token = character(),
    fetched_at = character(), stringsAsFactors = FALSE
  )
  summary <- .mp_fndu_doria_summary(records)
  if (isTRUE(write)) mp_write_fndu_doria_theses_v1(records, summary = summary, pages = pages, export_dir = export_dir)
  list(records = records, summary = summary, pages = pages)
}

mp_prepare_fndu_doria_v1 <- function(xml,
                                     collection_id = NA_character_,
                                     collection_label = NA_character_,
                                     dataset_id = "fndu_doria_theses",
                                     schema_version = "fndu_doria_v1") {
  blocks <- .mp_fndu_doria_record_blocks(xml)
  if (!length(blocks)) return(.mp_empty_fndu_doria_records())
  rows <- lapply(
    blocks, .mp_parse_fndu_doria_record,
    collection_id = collection_id,
    collection_label = collection_label,
    dataset_id = dataset_id,
    schema_version = schema_version
  )
  rows <- rows[vapply(rows, nrow, integer(1L)) > 0L]
  if (length(rows)) do.call(rbind, rows) else .mp_empty_fndu_doria_records()
}

mp_write_fndu_doria_theses_v1 <- function(records,
                                          summary = NULL,
                                          pages = NULL,
                                          export_dir = .mp_default_export_dir()) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  .mp_write_rds(records, file.path(export_dir, "fndu_doria_theses_v1_latest.rds"))
  .mp_write_csv(mp_prepare_public_metadata(records), file.path(export_dir, "fndu_doria_theses_v1_latest.csv"))
  if (!is.null(summary)) .mp_write_csv(summary, file.path(export_dir, "fndu_doria_theses_summary_latest.csv"))
  if (!is.null(pages)) .mp_write_csv(pages, file.path(export_dir, "fndu_doria_theses_pages_latest.csv"))
  invisible(records)
}

mp_read_fndu_doria_theses_v1 <- function(export_dir = .mp_default_export_dir(),
                                         format = c("rds", "csv")) {
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0("fndu_doria_theses_v1_latest.", ext))
  if (!file.exists(path)) stop("FNDU Doria artifact not found: ", path, call. = FALSE)
  if (identical(format, "rds")) readRDS(path) else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

mp_filter_fndu_doria_theses <- function(records,
                                        collections = "all",
                                        courses = NULL) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  out <- records
  ids <- .mp_normalize_fndu_doria_collection_scope(collections)
  if (!identical(ids, "all") && "collection_ids" %in% names(out)) {
    keep <- vapply(out$collection_ids, function(x) {
      any(ids %in% unlist(strsplit(ifelse(is.na(x), "", as.character(x)), "\\s*;\\s*"), use.names = FALSE))
    }, logical(1L), USE.NAMES = FALSE)
    out <- out[keep, , drop = FALSE]
  }
  if (!is.null(courses) && length(courses)) {
    pattern <- paste(courses, collapse = "|")
    course_text <- paste(
      if ("course_id" %in% names(out)) out$course_id else "",
      if ("course_label" %in% names(out)) out$course_label else ""
    )
    out <- out[grepl(pattern, course_text, ignore.case = TRUE, perl = TRUE), , drop = FALSE]
  }
  rownames(out) <- NULL
  out
}

.mp_normalize_fndu_doria_collection_scope <- function(collections = "all") {
  if (length(collections) == 1L && is.na(collections)) collections <- "all"
  values <- tolower(trimws(unlist(strsplit(paste(collections, collapse = ";"), "\\s*[,;]\\s*"), use.names = FALSE)))
  values <- values[nzchar(values)]
  if (!length(values) || any(values %in% c("all", "everything", "*"))) return("all")
  registry <- mp_get_fndu_doria_collections(include_restricted = TRUE)
  aliases <- stats::setNames(registry$collection_id, registry$collection_id)
  aliases <- c(
    aliases,
    theses = "fndu_doria_theses",
    thesis = "fndu_doria_theses",
    public = "fndu_doria_theses",
    opinnaytteet = "fndu_doria_theses",
    restricted = "fndu_doria_restricted_theses",
    rajoitetut = "fndu_doria_restricted_theses"
  )
  by_set <- stats::setNames(registry$collection_id, tolower(registry$set_spec))
  by_handle <- stats::setNames(registry$collection_id, tolower(registry$handle))
  mapped <- vapply(values, function(value) {
    if (value %in% names(aliases)) return(unname(aliases[[value]]))
    if (value %in% names(by_set)) return(unname(by_set[[value]]))
    if (value %in% names(by_handle)) return(unname(by_handle[[value]]))
    stop("Unsupported FNDU Doria collection: ", value, call. = FALSE)
  }, character(1L), USE.NAMES = FALSE)
  unique(mapped)
}

.mp_write_fndu_doria_checkpoint <- function(records, pages, export_dir) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  checkpoint_records <- if (length(records)) do.call(rbind, records) else .mp_empty_fndu_doria_records()
  checkpoint_records <- checkpoint_records[!duplicated(checkpoint_records$military_id), , drop = FALSE]
  checkpoint_pages <- if (length(pages)) do.call(rbind, pages) else data.frame(
    collection_id = character(), set_spec = character(), page = integer(),
    records = integer(), records_with_pdf = integer(), resumption_token = character(),
    fetched_at = character(), stringsAsFactors = FALSE
  )
  .mp_write_rds(checkpoint_records, file.path(export_dir, "fndu_doria_theses_v1_checkpoint.rds"))
  .mp_write_csv(mp_prepare_public_metadata(checkpoint_records), file.path(export_dir, "fndu_doria_theses_v1_checkpoint.csv"))
  .mp_write_csv(checkpoint_pages, file.path(export_dir, "fndu_doria_theses_pages_checkpoint.csv"))
}

.mp_fetch_fndu_doria_oai <- function(url, timeout = 120) {
  tryCatch(
    .mp_http_get_text(url, accept = "application/xml,text/xml,*/*;q=0.8", timeout = timeout),
    error = function(e) {
      stop("Failed to fetch Doria OAI page: ", url, " (", conditionMessage(e), ")", call. = FALSE)
    }
  )
}

.mp_fndu_doria_oai_url <- function(set_spec = NULL,
                                   metadata_prefix = "kk",
                                   resumption_token = NULL,
                                   from = NULL) {
  base <- "https://www.doria.fi/oai/request"
  if (!is.null(resumption_token) && !is.na(resumption_token) && nzchar(resumption_token)) {
    return(paste0(base, "?verb=ListRecords&resumptionToken=", utils::URLencode(resumption_token, reserved = TRUE)))
  }
  paste0(
    base,
    "?verb=ListRecords&metadataPrefix=", utils::URLencode(metadata_prefix, reserved = TRUE),
    "&set=", utils::URLencode(set_spec, reserved = TRUE),
    .mp_oai_from_param(from)
  )
}

.mp_fndu_doria_resumption_token <- function(xml) {
  token <- .mp_fndu_clean_text(.mp_fndu_first_tag_value(xml, "resumptionToken"))
  if (is.na(token) || !nzchar(token)) NA_character_ else token
}

.mp_parse_fndu_doria_record <- function(record,
                                        collection_id,
                                        collection_label,
                                        dataset_id,
                                        schema_version) {
  if (grepl("<header\\b[^>]*status=[\"']deleted[\"']", record, perl = TRUE)) return(.mp_empty_fndu_doria_records())
  handle <- .mp_fndu_attr_value(.mp_fndu_first_regex(record, "<kk:identifier\\b[^>]*type=[\"']handle[\"'][^>]*/>"), "value")
  if (is.na(handle) || !nzchar(handle)) {
    handle <- .mp_fndu_clean_text(.mp_fndu_first_regex(record, "<identifier>(oai:[^<]*10024/[0-9]+)</identifier>"))
    handle <- sub("^.*?(10024/[0-9]+).*$", "\\1", handle, perl = TRUE)
  }
  if (is.na(handle) || !grepl("^10024/[0-9]+$", handle)) return(.mp_empty_fndu_doria_records())
  fields <- .mp_fndu_doria_fields(record)
  files <- .mp_fndu_doria_files(record)
  pdf_files <- files[grepl("pdf", files$type, ignore.case = TRUE) | grepl("[.]pdf($|[?#])", files$href, ignore.case = TRUE), , drop = FALSE]
  fulltext <- if (nrow(pdf_files)) pdf_files$href[[1L]] else NA_character_
  set_specs <- .mp_fndu_tag_values(record, "setSpec")
  registry <- mp_get_fndu_doria_collections(include_restricted = TRUE)
  collection_hits <- registry[registry$set_spec %in% set_specs | registry$collection_id %in% collection_id, , drop = FALSE]
  if (!nrow(collection_hits) && !is.na(collection_id) && nzchar(collection_id)) {
    collection_hits <- data.frame(collection_id = collection_id, collection_label = collection_label, stringsAsFactors = FALSE)
  }

  issued <- .mp_fndu_field_value(fields, "date", "issued")
  year <- suppressWarnings(as.integer(.mp_fndu_first_regex(issued, "([12][0-9]{3})")))
  title <- .mp_fndu_field_value(fields, "title", NULL)
  creator <- paste(.mp_fndu_field_values(fields, "contributor", "author"), collapse = "; ")
  contributors <- paste(.mp_fndu_field_values(fields, "contributor", NA), collapse = "; ")
  subjects <- paste(.mp_fndu_field_values(fields, "subject", NULL), collapse = "; ")
  course <- .mp_fndu_field_value(fields, "identifier", "kurssi")
  branch <- .mp_fndu_field_value(fields, "subject", "opintosuunta")
  discipline <- .mp_fndu_field_value(fields, "subject", "oppiaine")
  thesis_level <- .mp_fndu_field_value(fields, "type", "mpkktaso")
  rights_level <- .mp_fndu_field_value(fields, "rights", "suojaustaso")

  data.frame(
    schema_version = schema_version,
    dataset_id = dataset_id,
    military_id = mp_make_id("fndu_doria", handle, provider_id_type = "handle"),
    provider_id = "fndu_doria",
    provider_record_id = handle,
    provider_id_type = "handle",
    record_id = paste0("hdl:", handle),
    native_id = handle,
    oai_id = .mp_fndu_clean_text(.mp_fndu_first_tag_value(record, "identifier")),
    urn = .mp_fndu_field_value(fields, "identifier", "urn"),
    title = title,
    creator = creator,
    authors = creator,
    contributor = contributors,
    publisher = "Maanpuolustuskorkeakoulu",
    creation_date = issued,
    creation_year = year,
    year = year,
    language = .mp_fndu_field_value(fields, "language", "iso"),
    resource_type = "thesis",
    format = .mp_fndu_field_value(fields, "format", "extent"),
    subjects = subjects,
    abstract = .mp_fndu_field_value(fields, "description", "abstract"),
    course_id = course,
    course_label = course,
    study_branch = branch,
    discipline = discipline,
    thesis_level = thesis_level,
    rights_level = rights_level,
    collection_ids = paste(unique(collection_hits$collection_id), collapse = "; "),
    collection_titles = paste(unique(collection_hits$collection_label), collapse = "; "),
    source_system = "fndu_doria_oai_kk",
    source_record_id = .mp_fndu_clean_text(.mp_fndu_first_tag_value(record, "identifier")),
    has_digital_claim = !is.na(fulltext) & nzchar(fulltext),
    delivery_access_status = ifelse(!is.na(fulltext) & nzchar(fulltext), "verified_direct_pdf", "no_fulltext_url"),
    full_record_url = paste0("https://www.doria.fi/handle/", handle),
    url_landing = paste0("https://www.doria.fi/handle/", handle),
    url_fulltext = fulltext,
    pdf_file_name = if (nrow(pdf_files)) pdf_files$name[[1L]] else NA_character_,
    pdf_size = if (nrow(pdf_files)) suppressWarnings(as.numeric(pdf_files$size[[1L]])) else NA_real_,
    pdf_checksum = if (nrow(pdf_files)) pdf_files$checksum[[1L]] else NA_character_,
    date_harvested = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE
  )
}

.mp_fndu_doria_fields <- function(record) {
  blocks <- .mp_fndu_tag_blocks(record, "kk:field")
  if (!length(blocks)) return(data.frame(schema = character(), element = character(), qualifier = character(), language = character(), value = character()))
  out <- data.frame(
    schema = .mp_fndu_attr_value(blocks, "schema"),
    element = .mp_fndu_attr_value(blocks, "element"),
    qualifier = .mp_fndu_attr_value(blocks, "qualifier"),
    language = .mp_fndu_attr_value(blocks, "language"),
    value = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "value")),
    stringsAsFactors = FALSE
  )
  out$qualifier[is.na(out$qualifier)] <- ""
  out
}

.mp_fndu_doria_files <- function(record) {
  blocks <- .mp_fndu_tag_blocks(record, "kk:file")
  if (!length(blocks)) {
    return(data.frame(href = character(), name = character(), type = character(), size = character(), checksum = character(), stringsAsFactors = FALSE))
  }
  data.frame(
    href = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "href")),
    name = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "name")),
    type = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "type")),
    size = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "size")),
    checksum = .mp_fndu_clean_text(.mp_fndu_attr_value(blocks, "checksum")),
    stringsAsFactors = FALSE
  )
}

.mp_fndu_field_values <- function(fields, element, qualifier = NULL) {
  if (!nrow(fields)) return(character())
  keep <- fields$element == element
  if (!is.null(qualifier)) {
    if (is.na(qualifier)) keep <- keep & !nzchar(fields$qualifier) else keep <- keep & fields$qualifier == qualifier
  }
  unique(fields$value[keep & !is.na(fields$value) & nzchar(fields$value)])
}

.mp_fndu_field_value <- function(fields, element, qualifier = NULL) {
  values <- .mp_fndu_field_values(fields, element, qualifier)
  if (length(values)) values[[1L]] else NA_character_
}

.mp_fndu_doria_summary <- function(records) {
  if (!nrow(records)) return(data.frame(section = "overview", value = "records", n = 0L, stringsAsFactors = FALSE))
  stack <- function(values, section) {
    values <- unlist(strsplit(ifelse(is.na(values), "", as.character(values)), "\\s*;\\s*"), use.names = FALSE)
    values <- values[nzchar(values)]
    if (!length(values)) {
      return(data.frame(section = character(), value = character(), n = integer(), stringsAsFactors = FALSE))
    }
    tab <- sort(table(values), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  rbind(
    data.frame(section = "overview", value = "records", n = nrow(records), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "records_with_pdf", n = sum(!is.na(records$url_fulltext) & nzchar(records$url_fulltext)), stringsAsFactors = FALSE),
    stack(records$collection_ids, "collection_id"),
    stack(records$course_id, "course_id"),
    stack(records$thesis_level, "thesis_level"),
    stack(records$creation_year, "year")
  )
}

.mp_empty_fndu_doria_records <- function() {
  data.frame(
    schema_version = character(), dataset_id = character(), military_id = character(),
    provider_id = character(), provider_record_id = character(), provider_id_type = character(),
    record_id = character(), native_id = character(), oai_id = character(), urn = character(),
    title = character(), creator = character(), authors = character(), contributor = character(),
    publisher = character(), creation_date = character(), creation_year = integer(), year = integer(),
    language = character(), resource_type = character(), format = character(),
    subjects = character(), abstract = character(), course_id = character(),
    course_label = character(), study_branch = character(), discipline = character(),
    thesis_level = character(), rights_level = character(),
    collection_ids = character(), collection_titles = character(),
    source_system = character(), source_record_id = character(), has_digital_claim = logical(),
    delivery_access_status = character(), full_record_url = character(),
    url_landing = character(), url_fulltext = character(), pdf_file_name = character(),
    pdf_size = numeric(), pdf_checksum = character(), date_harvested = character(),
    stringsAsFactors = FALSE
  )
}

.mp_fndu_doria_record_blocks <- function(xml) {
  m <- gregexpr("<record\\b[^>]*>[\\s\\S]*?</record>", xml, perl = TRUE)
  if (m[[1L]][[1L]] < 0) return(character())
  regmatches(xml, m)[[1L]]
}

.mp_fndu_tag_blocks <- function(xml, tag) {
  if (length(xml) == 0L || all(is.na(xml))) return(character())
  xml <- paste(as.character(xml), collapse = "\n")
  pattern <- paste0("<", tag, "\\b[^>]*(?:/>|>[\\s\\S]*?</", tag, ">)")
  m <- gregexpr(pattern, xml, perl = TRUE)
  if (m[[1L]][[1L]] < 0) return(character())
  regmatches(xml, m)[[1L]]
}

.mp_fndu_tag_values <- function(xml, tag) {
  if (length(xml) == 0L || all(is.na(xml))) return(character())
  xml <- paste(as.character(xml), collapse = "\n")
  pattern <- paste0("<", tag, "\\b[^>]*>([\\s\\S]*?)</", tag, ">")
  matches <- gregexpr(pattern, xml, perl = TRUE)
  if (matches[[1L]][[1L]] < 0) return(character())
  raw <- regmatches(xml, matches)[[1L]]
  vals <- sub(pattern, "\\1", raw, perl = TRUE)
  .mp_fndu_clean_text(vals)
}

.mp_fndu_first_tag_value <- function(xml, tag) {
  values <- .mp_fndu_tag_values(xml, tag)
  if (length(values)) values[[1L]] else NA_character_
}

.mp_fndu_attr_value <- function(xml, attr) {
  x <- as.character(xml)
  out <- rep(NA_character_, length(x))
  pattern <- paste0(attr, "\\s*=\\s*(['\"])(.*?)\\1")
  for (i in seq_along(x)) {
    m <- regexec(pattern, x[[i]], perl = TRUE)
    hit <- regmatches(x[[i]], m)[[1L]]
    if (length(hit) > 2L) out[[i]] <- hit[[3L]]
  }
  out
}

.mp_fndu_first_regex <- function(x, pattern) {
  if (length(x) == 0L || is.na(x)) return(NA_character_)
  m <- regexec(pattern, x, perl = TRUE, ignore.case = TRUE)
  hit <- regmatches(x, m)[[1L]]
  if (!length(hit)) return(NA_character_)
  if (length(hit) > 1L) hit[[2L]] else hit[[1L]]
}

.mp_fndu_clean_text <- function(x) {
  if (length(x) == 0L) return(character())
  out <- as.character(x)
  out[is.na(out)] <- NA_character_
  out <- gsub("<[^>]+>", " ", out, perl = TRUE)
  out <- gsub("&#x0*a;", "\n", out, ignore.case = TRUE, perl = TRUE)
  out <- gsub("&lt;", "<", out, fixed = TRUE)
  out <- gsub("&gt;", ">", out, fixed = TRUE)
  out <- gsub("&amp;", "&", out, fixed = TRUE)
  out <- gsub("&quot;", "\"", out, fixed = TRUE)
  out <- gsub("&apos;", "'", out, fixed = TRUE)
  out <- gsub("\\s+", " ", out, perl = TRUE)
  trimws(enc2utf8(out))
}
