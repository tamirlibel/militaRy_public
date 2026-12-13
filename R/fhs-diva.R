# Swedish Defence University DiVA officer-programme thesis mapper.

mp_get_fhs_diva_officer_programmes <- function(include_hsu = TRUE) {
  out <- data.frame(
    collection_id = c(
      "fhs_diva_chp_t", "fhs_diva_chp", "fhs_diva_hop",
      "fhs_diva_op", "fhs_diva_yop"
    ),
    collection_label = c(
      "Chefsprogrammet. Milit\u00e4rteknisk inriktning (ChP T) (upph\u00f6rt)",
      "Chefsprogrammet. (ChP) (upph\u00f6rt)",
      "H\u00f6gre officersprogrammet (HOP)",
      "Officersprogrammet (OP)",
      "Yrkesofficersprogrammet (YOP) (upph\u00f6rt)"
    ),
    programme_abbrev = c("ChP T", "ChP", "HOP", "OP", "YOP"),
    diva_educational_program_id = c("5955", "5954", "35150", "8600", "5953"),
    diva_ui_total_hint = c(90L, 422L, 579L, 1378L, 262L),
    visible_in_current_menu = TRUE,
    hsu_marker = FALSE,
    pattern = c(
      "Chefsprogrammet.*Milit\\S*rteknisk.*\\(ChP T\\)",
      "Chefsprogrammet\\..*\\(ChP\\)",
      "H\\S*gre officersprogrammet.*\\(HOP\\)",
      "(^|[^A-Za-z])Officersprogrammet.*\\(OP\\)",
      "Yrkesofficersprogrammet.*\\(YOP\\)"
    ),
    stringsAsFactors = FALSE
  )

  if (isTRUE(include_hsu)) {
    out <- rbind(
      out,
      data.frame(
        collection_id = c("fhs_diva_hsu_t", "fhs_diva_hsu"),
        collection_label = c(
          "H\u00f6gre stabsofficersutbildning med teknisk inriktning (HSU T)",
          "H\u00f6gre stabsofficersutbildning (HSU)"
        ),
        programme_abbrev = c("HSU T", "HSU"),
        diva_educational_program_id = c("5958", "5957"),
        diva_ui_total_hint = c(25L, 190L),
        visible_in_current_menu = FALSE,
        hsu_marker = TRUE,
        pattern = c(
          "H\\S*gre stabsofficersutbildning.*teknisk.*\\(HSU T\\)|\\bHSU T\\b",
          "H\\S*gre stabsofficersutbildning.*\\(HSU\\)|\\bHSU\\b"
        ),
        stringsAsFactors = FALSE
      )
    )
  }
  rownames(out) <- NULL
  out
}

mp_map_fhs_diva_officer_programmes <- function(export_dir = .mp_default_export_dir(),
                                               max_pages = Inf,
                                               sleep = 0.25,
                                               write = TRUE,
                                               verbose = TRUE,
                                               fetcher = NULL,
                                               from = NULL) {
  # DiVA's OAI-PMH interface is the only source: the earlier result-list
  # route needed a headless browser to get past an anti-bot page.
  .mp_map_fhs_diva_oai_officer_programmes(
    export_dir = export_dir, max_pages = max_pages, sleep = sleep,
    write = write, verbose = verbose, fetcher = fetcher, from = from
  )
}

.mp_map_fhs_diva_oai_officer_programmes <- function(export_dir = .mp_default_export_dir(),
                                                    max_pages = Inf,
                                                    sleep = 0.25,
                                                    write = TRUE,
                                                    verbose = TRUE,
                                                    fetcher = NULL,
                                                    from = NULL) {
  if (is.na(max_pages) || max_pages < 1) stop("max_pages must be positive or Inf.", call. = FALSE)
  if (is.na(sleep) || sleep < 0) stop("sleep must be non-negative.", call. = FALSE)
  if (is.null(fetcher)) fetcher <- .mp_fetch_fhs_diva_oai

  next_url <- .mp_fhs_diva_oai_url(from = from)
  pages <- list()
  records <- list()
  page_number <- 0L

  repeat {
    if (page_number >= max_pages || is.na(next_url) || !nzchar(next_url)) break
    page_number <- page_number + 1L
    if (isTRUE(verbose)) {
      cat(sprintf("[%s] FHS DiVA OAI page %d\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), page_number))
      utils::flush.console()
    }
    xml <- fetcher(next_url)
    parsed <- mp_prepare_fhs_diva_v1(xml)
    records[[page_number]] <- parsed
    token <- .mp_fhs_diva_resumption_token(xml)
    if (isTRUE(verbose)) {
      cat(sprintf(
        "  page records: %d; officer-programme records: %d; PDF links: %d; HSU markers: %d\n",
        nrow(parsed),
        sum(nzchar(parsed$collection_ids), na.rm = TRUE),
        sum(nzchar(parsed$url_fulltext), na.rm = TRUE),
        sum(parsed$fhs_hsu_marker, na.rm = TRUE)
      ))
      utils::flush.console()
    }
    pages[[page_number]] <- data.frame(
      page = page_number,
      records = nrow(parsed),
      officer_records = sum(nzchar(parsed$collection_ids), na.rm = TRUE),
      resumption_token = token %||% NA_character_,
      fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
    if (isTRUE(write)) {
      .mp_write_fhs_diva_checkpoint(records, pages, export_dir)
    }
    next_url <- if (!is.na(token) && nzchar(token)) .mp_fhs_diva_oai_url(resumption_token = token) else NA_character_
    if (!is.na(next_url) && nzchar(next_url) && sleep > 0) Sys.sleep(sleep)
  }

  records <- if (length(records)) do.call(rbind, records) else .mp_empty_fhs_diva_records()
  records <- records[nzchar(records$collection_ids), , drop = FALSE]
  records <- records[!duplicated(records$military_id), , drop = FALSE]
  records <- records[order(records$collection_ids, records$creation_year, records$title), , drop = FALSE]
  rownames(records) <- NULL
  pages <- if (length(pages)) do.call(rbind, pages) else data.frame(
    page = integer(), records = integer(), officer_records = integer(),
    resumption_token = character(), fetched_at = character(), stringsAsFactors = FALSE
  )
  summary <- .mp_fhs_diva_summary(records)

  if (isTRUE(write)) {
    mp_write_fhs_diva_officer_programmes_v1(records, summary = summary, pages = pages, export_dir = export_dir)
  }
  list(records = records, summary = summary, pages = pages)
}

mp_prepare_fhs_diva_v1 <- function(xml,
                                   dataset_id = "fhs_diva_officer_programmes",
                                   schema_version = "fhs_diva_v1") {
  xml <- paste(enc2utf8(as.character(xml)), collapse = "\n")
  records <- .mp_fhs_record_blocks(xml)
  if (!length(records)) return(.mp_empty_fhs_diva_records())

  rows <- lapply(records, .mp_parse_fhs_diva_record, dataset_id = dataset_id, schema_version = schema_version)
  out <- do.call(rbind, rows)
  out <- out[!is.na(out$provider_record_id) & nzchar(out$provider_record_id), , drop = FALSE]
  out <- out[!duplicated(out$provider_record_id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_write_fhs_diva_officer_programmes_v1 <- function(records,
                                                    summary = NULL,
                                                    pages = NULL,
                                                    export_dir = .mp_default_export_dir()) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  .mp_write_rds(records, file.path(export_dir, "fhs_diva_officer_programmes_v1_latest.rds"))
  .mp_write_csv(mp_prepare_public_metadata(records), file.path(export_dir, "fhs_diva_officer_programmes_v1_latest.csv"))
  if (!is.null(summary)) .mp_write_csv(summary, file.path(export_dir, "fhs_diva_officer_programmes_summary_latest.csv"))
  if (!is.null(pages)) .mp_write_csv(pages, file.path(export_dir, "fhs_diva_officer_programmes_pages_latest.csv"))
  invisible(records)
}

.mp_write_fhs_diva_checkpoint <- function(records, pages, export_dir) {
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  checkpoint_records <- if (length(records)) do.call(rbind, records) else .mp_empty_fhs_diva_records()
  checkpoint_records <- checkpoint_records[nzchar(checkpoint_records$collection_ids), , drop = FALSE]
  checkpoint_records <- checkpoint_records[!duplicated(checkpoint_records$military_id), , drop = FALSE]
  rownames(checkpoint_records) <- NULL
  checkpoint_pages <- if (length(pages)) do.call(rbind, pages) else data.frame(
    page = integer(), records = integer(), officer_records = integer(),
    resumption_token = character(), fetched_at = character(), stringsAsFactors = FALSE
  )
  .mp_write_rds(checkpoint_records, file.path(export_dir, "fhs_diva_officer_programmes_v1_checkpoint.rds"))
  .mp_write_csv(mp_prepare_public_metadata(checkpoint_records), file.path(export_dir, "fhs_diva_officer_programmes_v1_checkpoint.csv"))
  .mp_write_csv(checkpoint_pages, file.path(export_dir, "fhs_diva_officer_programmes_pages_checkpoint.csv"))
  invisible(checkpoint_records)
}

mp_read_fhs_diva_officer_programmes_v1 <- function(export_dir = .mp_default_export_dir(),
                                                   format = c("rds", "csv")) {
  format <- match.arg(format)
  ext <- if (identical(format, "rds")) "rds" else "csv"
  path <- file.path(export_dir, paste0("fhs_diva_officer_programmes_v1_latest.", ext))
  if (!file.exists(path)) {
    stop("FHS DiVA officer-programme artifact not found: ", path, call. = FALSE)
  }
  if (identical(format, "rds")) readRDS(path) else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

mp_filter_fhs_diva_officer_programmes <- function(records,
                                                  collections = "all",
                                                  include_hsu = TRUE) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  if (!"collection_ids" %in% names(records)) {
    stop("records is missing required column: collection_ids", call. = FALSE)
  }
  collection_ids <- .mp_normalize_fhs_diva_collection_scope(collections, include_hsu = include_hsu)
  if (identical(collection_ids, "__all__")) return(records)

  row_ids <- strsplit(ifelse(is.na(records$collection_ids), "", records$collection_ids), "\\s*;\\s*")
  keep <- vapply(row_ids, function(ids) any(ids %in% collection_ids), logical(1L))
  out <- records[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

.mp_normalize_fhs_diva_collection_scope <- function(collections = "all", include_hsu = TRUE) {
  collections <- unlist(strsplit(paste(collections, collapse = ","), "\\s*[,;]\\s*"), use.names = FALSE)
  collections <- collections[!is.na(collections) & nzchar(collections)]
  if (!length(collections)) collections <- "all"
  key <- tolower(gsub("[^a-z0-9]+", "_", collections))
  key <- gsub("^_|_$", "", key)

  registry <- mp_get_fhs_diva_officer_programmes(include_hsu = include_hsu)
  alias <- data.frame(
    key = c(
      "all", "officer_programme", "officer_programmes", "all_officer_programmes",
      "current", "visible", "current_menu",
      "legacy", "legacy_hsu", "hsu_all",
      "op", "officersprogrammet",
      "hop", "hogre_officersprogrammet", "h_gre_officersprogrammet",
      "chp", "chefsprogrammet",
      "chp_t", "chpt", "chefsprogrammet_militarteknisk", "chefsprogrammet_milit_rteknisk",
      "yop", "yrkesofficersprogrammet",
      "hsu", "hogre_stabsofficersutbildning", "h_gre_stabsofficersutbildning",
      "hsu_t", "hsut", "hogre_stabsofficersutbildning_teknisk", "h_gre_stabsofficersutbildning_teknisk"
    ),
    collection_id = c(
      rep("__all__", 4),
      rep("__current__", 3),
      rep("__hsu_all__", 3),
      rep("fhs_diva_op", 2),
      rep("fhs_diva_hop", 3),
      rep("fhs_diva_chp", 2),
      rep("fhs_diva_chp_t", 4),
      rep("fhs_diva_yop", 2),
      rep("fhs_diva_hsu", 3),
      rep("fhs_diva_hsu_t", 4)
    ),
    stringsAsFactors = FALSE
  )
  alias <- rbind(
    alias,
    data.frame(key = registry$collection_id, collection_id = registry$collection_id, stringsAsFactors = FALSE),
    data.frame(
      key = tolower(gsub("[^a-z0-9]+", "_", registry$programme_abbrev)),
      collection_id = registry$collection_id,
      stringsAsFactors = FALSE
    )
  )

  matched <- alias$collection_id[match(key, alias$key)]
  missing <- collections[is.na(matched)]
  if (length(missing)) {
    valid <- c("all", "current", "op", "hop", "chp", "chp_t", "yop", "hsu", "hsu_t")
    stop("Unknown FHS DiVA collection scope(s): ", paste(missing, collapse = ", "),
         ". Use one or more of: ", paste(valid, collapse = ", "), call. = FALSE)
  }
  if ("__all__" %in% matched) return("__all__")
  if ("__current__" %in% matched) {
    matched <- c(matched, registry$collection_id[registry$visible_in_current_menu %in% TRUE])
    matched <- setdiff(matched, "__current__")
  }
  if ("__hsu_all__" %in% matched) {
    matched <- c(matched, registry$collection_id[registry$hsu_marker %in% TRUE])
    matched <- setdiff(matched, "__hsu_all__")
  }
  unique(matched[matched %in% registry$collection_id])
}

.mp_fetch_fhs_diva_oai <- function(url, timeout = 120) {
  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp), add = TRUE)
  dl <- .mp_download_response_file(url, tmp, timeout = timeout, accept = "application/xml,text/xml,*/*;q=0.8")
  if (!isTRUE(dl$ok)) stop("FHS DiVA OAI fetch failed: ", dl$error, call. = FALSE)
  paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.mp_fhs_diva_oai_url <- function(resumption_token = NULL, from = NULL) {
  base <- "https://fhs.diva-portal.org/dice/oai"
  if (!is.null(resumption_token) && !is.na(resumption_token) && nzchar(resumption_token)) {
    return(paste0(base, "?verb=ListRecords&resumptionToken=", utils::URLencode(resumption_token, reserved = TRUE)))
  }
  paste0(base, "?verb=ListRecords&metadataPrefix=swepub_mods&set=studentThesis", .mp_oai_from_param(from))
}

# OAI-PMH selective harvesting: "&from=YYYY-MM-DD", or "" for a full harvest.
.mp_oai_from_param <- function(from) {
  if (is.null(from) || length(from) != 1L || is.na(from) || !nzchar(as.character(from))) return("")
  day <- format(as.Date(from), "%Y-%m-%d")
  paste0("&from=", day)
}

.mp_semicolon_unique <- function(x) {
  x <- unlist(strsplit(ifelse(is.na(x), "", as.character(x)), "\\s*;\\s*"), use.names = FALSE)
  x <- unique(x[nzchar(x)])
  paste(x, collapse = "; ")
}

.mp_fhs_record_blocks <- function(xml) {
  m <- gregexpr("<record\\b[^>]*>[\\s\\S]*?</record>", xml, perl = TRUE)
  if (m[[1L]][[1L]] < 0) return(character())
  regmatches(xml, m)[[1L]]
}

.mp_parse_fhs_diva_record <- function(record, dataset_id, schema_version) {
  if (grepl("<header\\b[^>]*status=[\"']deleted[\"']", record, perl = TRUE)) return(.mp_empty_fhs_diva_records())
  mods <- .mp_first_regex(record, "<mods\\b[^>]*>[\\s\\S]*?</mods>")
  if (is.na(mods)) return(.mp_empty_fhs_diva_records())

  oai_id <- .mp_clean_xml_text(.mp_first_regex(record, "<header\\b[^>]*>.*?<identifier>(.*?)</identifier>"))
  diva2 <- .mp_clean_xml_text(.mp_first_tag_value(mods, "recordIdentifier"))
  provider_record_id <- sub("^diva2:", "", diva2, ignore.case = TRUE)
  urn_url <- .mp_clean_xml_text(.mp_first_regex(mods, "<identifier\\b[^>]*type=[\"']uri[\"'][^>]*>(.*?)</identifier>"))
  urn <- sub("^https?://urn[.]kb[.]se/resolve[?]urn=", "", urn_url, ignore.case = TRUE)
  title <- .mp_fhs_title(mods)
  creator <- paste(.mp_fhs_names_by_role(mods, "aut"), collapse = "; ")
  supervisors <- paste(.mp_fhs_names_by_role(mods, "ths|mon"), collapse = "; ")
  year <- suppressWarnings(as.integer(.mp_clean_xml_text(.mp_first_tag_value(mods, "dateIssued"))))
  language <- .mp_clean_xml_text(.mp_first_regex(mods, "<languageTerm\\b[^>]*type=[\"']code[\"'][^>]*>(.*?)</languageTerm>"))
  abstract <- .mp_clean_xml_text(.mp_first_tag_value(mods, "abstract"))
  level <- .mp_clean_xml_text(.mp_first_regex(mods, "<note\\b[^>]*type=[\"']level[\"'][^>]*>(.*?)</note>"))
  credits <- .mp_clean_xml_text(.mp_first_regex(mods, "<note\\b[^>]*type=[\"']universityCredits[\"'][^>]*>(.*?)</note>"))
  programmes <- .mp_fhs_educational_programmes(mods)
  classed <- .mp_classify_fhs_diva_programmes(programmes)
  fulltext <- .mp_fhs_fulltext_url(mods)

  data.frame(
    schema_version = schema_version,
    dataset_id = dataset_id,
    military_id = mp_make_id("fhs_diva", provider_record_id, provider_id_type = "diva2"),
    provider_id = "fhs_diva",
    provider_record_id = provider_record_id,
    provider_id_type = "diva2",
    record_id = diva2,
    native_id = provider_record_id,
    oai_id = oai_id,
    urn = ifelse(identical(urn, urn_url), NA_character_, urn),
    title = title,
    creator = creator,
    supervisors = supervisors,
    creation_year = year,
    year = year,
    language = language,
    resource_type = "studentThesis",
    thesis_level = level,
    university_credits = credits,
    abstract = abstract,
    educational_programmes = paste(programmes, collapse = "; "),
    collection_ids = paste(classed$collection_id, collapse = "; "),
    collection_titles = paste(classed$collection_label, collapse = "; "),
    fhs_hsu_marker = any(classed$hsu_marker),
    url_fulltext = fulltext,
    delivery_access_status = ifelse(!is.na(fulltext) & nzchar(fulltext), "verified_direct_pdf", "no_fulltext_url"),
    full_record_url = ifelse(
      nzchar(provider_record_id),
      paste0("https://fhs.diva-portal.org/smash/record.jsf?pid=diva2:", provider_record_id),
      NA_character_
    ),
    source_system = "fhs_diva_oai_mods",
    stringsAsFactors = FALSE
  )
}

.mp_fhs_title <- function(mods) {
  title_info <- .mp_first_regex(mods, "<titleInfo\\b[^>]*>[\\s\\S]*?</titleInfo>")
  title <- .mp_clean_xml_text(.mp_first_tag_value(title_info, "title"))
  sub <- .mp_clean_xml_text(.mp_first_tag_value(title_info, "subTitle"))
  if (!is.na(sub) && nzchar(sub)) paste(title, sub, sep = ": ") else title
}

.mp_fhs_names_by_role <- function(mods, role_pattern) {
  blocks <- .mp_tag_blocks(mods, "name")
  keep <- grepl(paste0("<roleTerm\\b[^>]*>", role_pattern, "</roleTerm>"), blocks, ignore.case = TRUE, perl = TRUE)
  blocks <- blocks[keep]
  names <- vapply(blocks, function(block) {
    family <- .mp_clean_xml_text(.mp_first_regex(block, "<namePart\\b[^>]*type=[\"']family[\"'][^>]*>(.*?)</namePart>"))
    given <- .mp_clean_xml_text(.mp_first_regex(block, "<namePart\\b[^>]*type=[\"']given[\"'][^>]*>(.*?)</namePart>"))
    if (!is.na(family) && nzchar(family) && !is.na(given) && nzchar(given)) return(paste(given, family))
    paste(.mp_tag_values(block, "namePart"), collapse = " ")
  }, character(1L), USE.NAMES = FALSE)
  unique(names[nzchar(names)])
}

.mp_fhs_educational_programmes <- function(mods) {
  subjects <- .mp_tag_blocks(mods, "subject")
  subjects <- subjects[grepl("<genre\\b[^>]*>\\s*Educational program\\s*</genre>", subjects, ignore.case = TRUE, perl = TRUE)]
  unique(.mp_tag_values(paste(subjects, collapse = "\n"), "topic"))
}

.mp_classify_fhs_diva_programmes <- function(programmes) {
  registry <- mp_get_fhs_diva_officer_programmes(include_hsu = TRUE)
  if (!length(programmes)) return(registry[0, c("collection_id", "collection_label", "programme_abbrev", "hsu_marker"), drop = FALSE])
  text <- paste(programmes, collapse = " ; ")
  keep <- vapply(registry$pattern, function(pattern) grepl(pattern, text, ignore.case = TRUE, perl = TRUE), logical(1L))
  registry[keep, c("collection_id", "collection_label", "programme_abbrev", "hsu_marker"), drop = FALSE]
}

.mp_fhs_fulltext_url <- function(mods) {
  urls <- .mp_tag_blocks(mods, "url")
  urls <- urls[grepl("displayLabel=[\"']fulltext[\"']", urls, ignore.case = TRUE)]
  values <- .mp_clean_xml_text(urls)
  values <- values[grepl("[.]pdf($|[?#])", values, ignore.case = TRUE)]
  if (length(values)) values[[1L]] else NA_character_
}

.mp_fhs_diva_resumption_token <- function(xml) {
  token <- .mp_clean_xml_text(.mp_first_tag_value(xml, "resumptionToken"))
  if (is.na(token) || !nzchar(token)) NA_character_ else token
}

.mp_fhs_diva_summary <- function(records) {
  if (!nrow(records)) {
    return(data.frame(section = "overview", value = "records", n = 0L, stringsAsFactors = FALSE))
  }
  stack <- function(values, section) {
    values <- as.character(values)
    values <- unlist(strsplit(ifelse(is.na(values), "", values), "\\s*;\\s*"), use.names = FALSE)
    values <- values[nzchar(values)]
    tab <- sort(table(values), decreasing = TRUE)
    data.frame(section = section, value = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)
  }
  rbind(
    data.frame(section = "overview", value = "records", n = nrow(records), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "records_with_pdf", n = sum(nzchar(records$url_fulltext)), stringsAsFactors = FALSE),
    data.frame(section = "overview", value = "hsu_marker_records", n = sum(records$fhs_hsu_marker, na.rm = TRUE), stringsAsFactors = FALSE),
    stack(records$collection_ids, "collection_id"),
    stack(records$collection_titles, "collection_title"),
    stack(records$creation_year, "year")
  )
}

.mp_empty_fhs_diva_records <- function() {
  data.frame(
    schema_version = character(), dataset_id = character(), military_id = character(),
    provider_id = character(), provider_record_id = character(), provider_id_type = character(),
    record_id = character(), native_id = character(), oai_id = character(), urn = character(),
    title = character(), creator = character(), supervisors = character(),
    creation_year = integer(), year = integer(), language = character(),
    resource_type = character(), thesis_level = character(), university_credits = character(),
    abstract = character(), educational_programmes = character(),
    collection_ids = character(), collection_titles = character(), fhs_hsu_marker = logical(),
    url_fulltext = character(), delivery_access_status = character(),
    full_record_url = character(), source_system = character(), stringsAsFactors = FALSE
  )
}

.mp_tag_blocks <- function(xml, tag) {
  if (length(xml) == 0L || all(is.na(xml))) return(character())
  xml <- paste(as.character(xml), collapse = "\n")
  pattern <- paste0("<", tag, "\\b[^>]*>[\\s\\S]*?</", tag, ">")
  m <- gregexpr(pattern, xml, perl = TRUE)
  if (m[[1L]][[1L]] < 0) return(character())
  regmatches(xml, m)[[1L]]
}

.mp_tag_values <- function(xml, tag) {
  if (length(xml) == 0L || all(is.na(xml))) return(character())
  xml <- paste(as.character(xml), collapse = "\n")
  pattern <- paste0("<", tag, "\\b[^>]*>([\\s\\S]*?)</", tag, ">")
  matches <- gregexpr(pattern, xml, perl = TRUE)
  if (matches[[1L]][[1L]] < 0) return(character())
  raw <- regmatches(xml, matches)[[1L]]
  vals <- sub(pattern, "\\1", raw, perl = TRUE)
  .mp_clean_xml_text(vals)
}

.mp_first_tag_value <- function(xml, tag) {
  values <- .mp_tag_values(xml, tag)
  if (length(values)) values[[1L]] else NA_character_
}

.mp_first_regex <- function(x, pattern) {
  m <- regexec(pattern, x, perl = TRUE, ignore.case = TRUE)
  hit <- regmatches(x, m)[[1L]]
  if (!length(hit)) return(NA_character_)
  if (length(hit) > 1L) hit[[2L]] else hit[[1L]]
}

.mp_clean_xml_text <- function(x) {
  if (length(x) == 0L) return(character())
  out <- as.character(x)
  out[is.na(out)] <- NA_character_
  out <- gsub("<[^>]+>", " ", out, perl = TRUE)
  out <- gsub("&lt;", "<", out, fixed = TRUE)
  out <- gsub("&gt;", ">", out, fixed = TRUE)
  out <- gsub("&amp;", "&", out, fixed = TRUE)
  out <- gsub("&quot;", "\"", out, fixed = TRUE)
  out <- gsub("&apos;", "'", out, fixed = TRUE)
  out <- gsub("\\s+", " ", out, perl = TRUE)
  trimws(enc2utf8(out))
}
