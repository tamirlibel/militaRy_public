# Standard document schema.
#
# Every provider adapter returns records in its own V1 layout. `.mp_as_documents()`
# turns those into one shared table so that search and download code never
# needs to know which provider a row came from. `source_collection` is kept for
# internal bookkeeping only; users filter on `doc_type`, `degree_level`,
# `organisation` and `programme` instead.

.mp_document_columns <- c(
  "doc_id", "provider", "organisation", "country", "doc_type", "degree_level",
  "programme", "title", "abstract", "subjects", "authors", "year", "language",
  "url_landing", "has_file", "source_collection"
)

.mp_doc_types <- c("thesis", "research_paper", "report", "article", "book", "book_chapter", "other")

.mp_degree_levels <- c("bachelor", "master", "doctoral", "military_professional", "professional")

.mp_schema_version <- "1.0"

# One row per provider: the readable facts users see in list_providers().
.mp_provider_info <- function() {
  data.frame(
    provider = c("aul_primo", "usmcu_primo", "fhs_diva", "fndu_doria", "fak_esploro", "nduc_nva"),
    code = c("AUL", "USMCU", "FHS", "FNDU", "FAK", "NDUC"),
    organisation = c(
      "Air University",
      "Marine Corps University",
      "Swedish Defence University",
      "Finnish National Defence University",
      "Royal Danish Defence College",
      "Norwegian Defence University College"
    ),
    country = c("United States", "United States", "Sweden", "Finland", "Denmark", "Norway"),
    platform = c("Primo", "Primo", "DiVA", "Doria", "Esploro", "NVA"),
    protocol = c("Primo JSON", "Primo JSON", "OAI-PMH", "OAI-PMH", "Esploro REST", "NVA REST API"),
    stringsAsFactors = FALSE
  )
}

# ---- small vector helpers ---------------------------------------------------

.mp_col <- function(x, name, n = nrow(x)) {
  if (name %in% names(x)) as.character(x[[name]]) else rep(NA_character_, n)
}

.mp_first_filled <- function(...) {
  vals <- list(...)
  out <- vals[[1L]]
  for (v in vals[-1L]) {
    empty <- is.na(out) | !nzchar(trimws(out))
    out[empty] <- v[empty]
  }
  out[!is.na(out) & !nzchar(trimws(out))] <- NA_character_
  out
}

.mp_year <- function(...) {
  raw <- .mp_first_filled(...)
  yr <- suppressWarnings(as.integer(sub("^.*?([12][0-9]{3}).*$", "\\1", raw)))
  yr[!is.na(yr) & (yr < 1800L | yr > 2100L)] <- NA_integer_
  yr
}

.mp_language_map <- c(
  eng = "en", swe = "sv", fin = "fi", nor = "no", nob = "nb", nno = "nn",
  dan = "da", deu = "de", ger = "de", fra = "fr", fre = "fr", rus = "ru",
  spa = "es", est = "et", pol = "pl", ita = "it", nld = "nl", dut = "nl",
  ukr = "uk", chi = "zh", zho = "zh", ara = "ar", heb = "he", jpn = "ja",
  kor = "ko", por = "pt", lit = "lt", lav = "lv", isl = "is", ice = "is"
)

# Normalise language values to two-letter ISO 639-1 codes where possible.
# Accepts ISO 639-1/2/3 codes, lexvo URIs and BCP 47 tags such as "en-US".
.mp_normalise_language <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^.*/", "", x)
  x <- sub("[-_].*$", "", x)
  x <- sub("[;,|].*$", "", x)
  mapped <- unname(.mp_language_map[x])
  out <- ifelse(!is.na(mapped), mapped, x)
  out[is.na(x) | !nzchar(x) | x %in% c("und", "zxx", "mul", "na")] <- NA_character_
  out
}

.mp_has_file <- function(x) {
  n <- nrow(x)
  fulltext <- .mp_col(x, "url_fulltext", n)
  claim <- if ("has_digital_claim" %in% names(x)) as.logical(x$has_digital_claim) else rep(NA, n)
  status <- .mp_col(x, "delivery_access_status", n)
  out <- rep(NA, n)
  # Where records carry a file-URL column, a missing URL means no public file;
  # NA is kept for providers whose records say nothing either way.
  if ("url_fulltext" %in% names(x)) out[is.na(fulltext) | !nzchar(fulltext)] <- FALSE
  out[claim %in% FALSE | status %in% c("no_file", "no_public_files", "restricted", "no_digital_claim")] <- FALSE
  out[(!is.na(fulltext) & nzchar(fulltext)) | claim %in% TRUE | grepl("^verified", status)] <- TRUE
  out
}

# ---- per-provider rules ---------------------------------------------------------

.mp_doc_rules_fhs_diva <- function(x) {
  n <- nrow(x)
  level_raw <- tolower(.mp_col(x, "thesis_level", n))
  degree <- rep(NA_character_, n)
  degree[grepl("kandidatexamen", level_raw)] <- "bachelor"
  degree[grepl("magisterexamen|masterexamen", level_raw)] <- "master"
  degree[grepl("doktorsexamen|licentiat", level_raw)] <- "doctoral"
  degree[grepl("yrkesexamen", level_raw)] <- "military_professional"
  list(
    doc_type = rep("thesis", n),
    degree_level = degree,
    programme = .mp_first_filled(.mp_col(x, "collection_titles", n), .mp_col(x, "educational_programmes", n))
  )
}

.mp_doc_rules_fndu_doria <- function(x) {
  n <- nrow(x)
  level_raw <- tolower(.mp_col(x, "thesis_level", n))
  course <- .mp_col(x, "course_label", n)
  hint <- paste(level_raw, tolower(course))
  degree <- rep(NA_character_, n)
  degree[grepl("kandidaat|kandidat", hint)] <- "bachelor"
  degree[grepl("pro gradu|maisteri|master", hint)] <- "master"
  # Finnish letters are written as \u escapes because CRAN requires ASCII R code.
  degree[grepl("v\u00e4it\u00f6skirja|doktor", hint)] <- "doctoral"
  degree[grepl("esiupseerikurs|yleisesikuntaupseerikurs|diplomity\u00f6|stabsofficerskurs|generalstabsofficerskurs", hint) &
           is.na(degree)] <- "military_professional"
  list(
    doc_type = rep("thesis", n),
    degree_level = degree,
    # "Esiupseerikurssi 63" -> "Esiupseerikurssi": the cohort number is not a programme.
    programme = .mp_first_filled(trimws(sub("\\s+[0-9]+$", "", course)), .mp_col(x, "study_branch", n)),
    # Theses in Doria's restricted collection list a bitstream URL, but it
    # returns a login page rather than the file.
    has_file = ifelse(.mp_fndu_doria_restricted(x), FALSE, NA)
  )
}

.mp_fndu_doria_restricted <- function(x) {
  colls <- mp_get_fndu_doria_collections()
  restricted <- colls$collection_id[!colls$public_access %in% TRUE]
  ids <- as.character(.mp_col(x, "collection_ids", nrow(x)))
  ids[is.na(ids)] <- ""
  vapply(strsplit(ids, "\\s*[;|]\\s*"), function(v) {
    length(v) > 0L && all(v %in% restricted)
  }, logical(1L))
}

# Fallback only: FAK records normally state their own degree level (see below).
# The officer academies award a "militær professionsbachelor" and the Master of
# Military Studies is a level 7 master (Forsvarets masterbekendtgørelse).
# Joint Senior Staff Course theses are recorded in Esploro as MMS master theses.
.mp_fak_collection_levels <- c(
  ETDFLOS = "bachelor",
  ETDHO = "bachelor",
  ETDSOS = "bachelor",
  ETDMMS = "master",
  ETDJSSC = "master"
)

# Map Esploro's own degree fields ("Degree level", asset type "ETD-Graduate",
# "Degree name") to the package vocabulary. The military diploma ("Den militære
# diplomuddannelse") is a level 6 qualification but not an academic degree, so
# it is military_professional even though Esploro files it as "Undergraduate".
.mp_fak_degree_from_fields <- function(level_raw, asset_type, degree_name) {
  hint <- tolower(paste(level_raw, asset_type, degree_name))
  out <- rep(NA_character_, length(hint))
  out[grepl("undergraduate|bachelor", hint)] <- "bachelor"
  out[grepl("(^|[^r])graduate|master", hint) & is.na(out)] <- "master"
  out[grepl("doctoral|ph\\.?d", hint)] <- "doctoral"
  out[grepl("diplomuddannelse", hint)] <- "military_professional"
  out
}

.mp_doc_rules_fak_esploro <- function(x) {
  n <- nrow(x)
  coll <- .mp_col(x, "collection_ids", n)
  first_coll <- sub("[;|].*$", "", coll)
  type_raw <- tolower(.mp_col(x, "resource_type", n))
  is_thesis <- first_coll %in% names(.mp_fak_collection_levels) |
    (if ("is_research_etd" %in% names(x)) as.logical(x$is_research_etd) %in% TRUE else FALSE)
  doc_type <- rep("other", n)
  doc_type[grepl("article", type_raw)] <- "article"
  doc_type[grepl("^book$", type_raw)] <- "book"
  doc_type[grepl("chapter", type_raw)] <- "book_chapter"
  doc_type[grepl("report|working paper", type_raw)] <- "report"
  doc_type[grepl("thesis|dissertation|etd", type_raw) | is_thesis] <- "thesis"

  degree <- .mp_fak_degree_from_fields(
    .mp_col(x, "degree_level_raw", n), .mp_col(x, "resource_type", n), .mp_col(x, "degree_name", n)
  )
  fallback <- unname(.mp_fak_collection_levels[first_coll])
  degree[is.na(degree) & is_thesis] <- fallback[is.na(degree) & is_thesis]
  degree[doc_type != "thesis"] <- NA_character_

  labels <- mp_get_fak_esploro_collections()
  coll_label <- labels$collection_label[match(first_coll, labels$collection_id)]
  list(
    doc_type = doc_type,
    degree_level = degree,
    programme = ifelse(doc_type == "thesis", .mp_first_filled(.mp_col(x, "degree_program", n), coll_label), NA_character_)
  )
}

.mp_nva_doc_types <- c(
  DegreeBachelor = "thesis", DegreeMaster = "thesis", DegreePhd = "thesis", DegreeLicentiate = "thesis",
  OtherStudentWork = "thesis",
  ReportResearch = "report", ReportWorkingPaper = "report", ReportBasic = "report",
  ReportPolicy = "report", ReportBookOfAbstract = "report",
  AcademicArticle = "article", AcademicLiteratureReview = "article", JournalArticle = "article",
  PopularScienceArticle = "article", ProfessionalArticle = "article",
  AcademicMonograph = "book", PopularScienceMonograph = "book", Textbook = "book", NonFictionMonograph = "book",
  AcademicChapter = "book_chapter", NonFictionChapter = "book_chapter", PopularScienceChapter = "book_chapter"
)

.mp_nva_degree_levels <- c(
  DegreeBachelor = "bachelor", DegreeMaster = "master", DegreePhd = "doctoral", DegreeLicentiate = "doctoral"
)

.mp_doc_rules_nduc_nva <- function(x) {
  n <- nrow(x)
  type_raw <- .mp_col(x, "nva_publication_type", n)
  doc_type <- unname(.mp_nva_doc_types[type_raw])
  doc_type[is.na(doc_type)] <- "other"
  units <- .mp_col(x, "nduc_unit_titles", n)
  units[!is.na(units) & !nzchar(trimws(units))] <- NA_character_
  list(
    doc_type = doc_type,
    degree_level = unname(.mp_nva_degree_levels[type_raw]),
    programme = units
  )
}

.mp_doc_rules_primo <- function(x) {
  n <- nrow(x)
  genre <- tolower(.mp_col(x, "genre", n))
  type_raw <- tolower(.mp_col(x, "resource_type", n))
  format_raw <- tolower(.mp_col(x, "format", n))
  doc_type <- rep("research_paper", n)
  doc_type[grepl("academic theses|thesis|dissertation", paste(genre, type_raw))] <- "thesis"
  doc_type[grepl("annual report|technical report", genre)] <- "report"
  doc_type[type_raw %in% c("article", "articles")] <- "article"
  # Archival, audio-visual and image material is not a paper.
  doc_type[grepl("archival|audio|video|image|sound|map", type_raw) |
             grepl("\\b(wav|mp3|mp4|mov)\\b", format_raw) |
             grepl("interviews|oral histor", genre)] <- "other"
  list(
    doc_type = doc_type,
    degree_level = rep(NA_character_, n),
    programme = .mp_first_filled(.mp_col(x, "school", n), .mp_col(x, "collection_titles", n))
  )
}

.mp_doc_rules <- function(provider) {
  switch(
    provider,
    fhs_diva = .mp_doc_rules_fhs_diva,
    fndu_doria = .mp_doc_rules_fndu_doria,
    fak_esploro = .mp_doc_rules_fak_esploro,
    nduc_nva = .mp_doc_rules_nduc_nva,
    aul_primo = ,
    usmcu_primo = ,
    usmcu_non_primo = .mp_doc_rules_primo,
    stop("No document rules for provider: ", provider, call. = FALSE)
  )
}

# ---- normaliser ---------------------------------------------------------------

.mp_as_documents_one <- function(x, provider) {
  n <- nrow(x)
  rules <- .mp_doc_rules(provider)(x)
  info <- .mp_provider_info()
  info_row <- match(if (identical(provider, "usmcu_non_primo")) "usmcu_primo" else provider, info$provider)

  doc_id <- .mp_col(x, "military_id", n)
  missing_id <- is.na(doc_id) | !nzchar(doc_id)
  if (any(missing_id)) {
    native <- .mp_first_filled(.mp_col(x, "native_id", n), .mp_col(x, "record_id", n), .mp_col(x, "provider_record_id", n))
    doc_id[missing_id] <- mp_make_id(provider, native[missing_id])
  }

  # Provider rules may override the generic file flag where they know better.
  has_file <- .mp_has_file(x)
  if (!is.null(rules$has_file)) {
    override <- as.logical(rules$has_file)
    has_file[!is.na(override)] <- override[!is.na(override)]
  }

  data.frame(
    doc_id = doc_id,
    provider = rep(provider, n),
    organisation = rep(info$organisation[info_row], n),
    country = rep(info$country[info_row], n),
    doc_type = rules$doc_type,
    degree_level = rules$degree_level,
    programme = rules$programme,
    title = .mp_first_filled(.mp_col(x, "title", n)),
    abstract = .mp_first_filled(.mp_col(x, "abstract", n)),
    subjects = .mp_first_filled(.mp_col(x, "subjects", n)),
    authors = .mp_first_filled(.mp_col(x, "authors", n), .mp_col(x, "creator", n)),
    year = .mp_year(.mp_col(x, "year", n), .mp_col(x, "creation_year", n), .mp_col(x, "creation_date", n)),
    language = .mp_normalise_language(.mp_col(x, "language", n)),
    url_landing = .mp_first_filled(.mp_col(x, "url_landing", n), .mp_col(x, "full_record_url", n),
                                   .mp_col(x, "nva_record_url", n)),
    has_file = has_file,
    source_collection = .mp_first_filled(.mp_col(x, "collection_ids", n)),
    stringsAsFactors = FALSE
  )
}

# Convert provider V1 records (one or several providers) to the document schema.
.mp_as_documents <- function(records, provider = NULL) {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  if (!nrow(records)) return(.mp_empty_documents())
  providers <- if (!is.null(provider)) {
    rep(provider, nrow(records))
  } else if ("provider_id" %in% names(records)) {
    as.character(records$provider_id)
  } else {
    stop("records need a provider_id column, or pass provider.", call. = FALSE)
  }
  parts <- lapply(unique(providers), function(p) {
    .mp_as_documents_one(records[providers == p, , drop = FALSE], p)
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  .mp_validate_documents(out)
}

.mp_empty_documents <- function() {
  out <- data.frame(
    doc_id = character(), provider = character(), organisation = character(), country = character(),
    doc_type = character(), degree_level = character(), programme = character(), title = character(),
    abstract = character(), subjects = character(), authors = character(), year = integer(),
    language = character(), url_landing = character(), has_file = logical(),
    source_collection = character(), stringsAsFactors = FALSE
  )
  out
}

# Check that `x` follows the document schema. Returns `x` invisibly so it can
# be used in a pipe; stops with a message naming the first problem found.
.mp_validate_documents <- function(x, arg = "x") {
  if (!is.data.frame(x)) stop(arg, " must be a data frame.", call. = FALSE)
  missing <- setdiff(.mp_document_columns, names(x))
  if (length(missing)) {
    stop(arg, " is missing document columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (anyNA(x$doc_id) || any(!nzchar(x$doc_id))) stop(arg, " has rows without a doc_id.", call. = FALSE)
  dup <- unique(x$doc_id[duplicated(x$doc_id)])
  if (length(dup)) {
    stop(arg, " has duplicated doc_id values, e.g. ", dup[[1L]], call. = FALSE)
  }
  bad_type <- setdiff(stats::na.omit(unique(x$doc_type)), .mp_doc_types)
  if (length(bad_type)) stop(arg, " has unknown doc_type values: ", paste(bad_type, collapse = ", "), call. = FALSE)
  bad_level <- setdiff(stats::na.omit(unique(x$degree_level)), .mp_degree_levels)
  if (length(bad_level)) stop(arg, " has unknown degree_level values: ", paste(bad_level, collapse = ", "), call. = FALSE)
  if (!is.integer(x$year)) stop(arg, "$year must be integer.", call. = FALSE)
  if (!is.logical(x$has_file)) stop(arg, "$has_file must be logical.", call. = FALSE)
  invisible(x)
}
