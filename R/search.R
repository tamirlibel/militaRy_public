# Search over the local catalogue.

#' List the providers militaRy can search
#'
#' @returns A tibble with one row per provider: its short `provider` code
#'   (used in [search_documents()] and the download functions), the
#'   `organisation`, `country` and repository `platform`, and, once its
#'   catalogue has been harvested, the document types and years it covers,
#'   the number of documents, the share with an abstract and with a public
#'   file, and when the catalogue was fetched.
#' @examples
#' list_providers()
#' @export
list_providers <- function() {
  info <- .mp_provider_info()
  cat_info <- catalogue_info("all")
  rows <- lapply(info$provider, function(id) {
    entry <- .mp_read_catalogue_entry(id)
    docs <- entry$documents
    ci <- cat_info[cat_info$provider == id, , drop = FALSE]
    years <- if (is.null(docs)) integer() else stats::na.omit(docs$year)
    data.frame(
      provider = info$code[info$provider == id],
      organisation = info$organisation[info$provider == id],
      country = info$country[info$provider == id],
      platform = info$platform[info$provider == id],
      doc_types = if (is.null(docs)) NA_character_ else
        paste(names(sort(table(docs$doc_type), decreasing = TRUE)), collapse = ", "),
      years = if (length(years)) paste0(min(years), "-", max(years)) else NA_character_,
      n_documents = if (is.null(docs)) NA_integer_ else nrow(docs),
      with_abstract = if (is.null(docs) || !nrow(docs)) NA_real_ else round(mean(!is.na(docs$abstract)), 2),
      with_file = if (is.null(docs) || !nrow(docs)) NA_real_ else round(mean(docs$has_file %in% TRUE), 2),
      cached = ci$cached,
      fetched_at = ci$fetched_at,
      stringsAsFactors = FALSE
    )
  })
  tibble::as_tibble(do.call(rbind, rows))
}

# ---- text matching -----------------------------------------------------------------

# Fold case and common diacritics so that "forsvar" matches "försvar" and
# "Forsvar". Written with \u escapes because R code must be ASCII.
.mp_fold_text <- function(x) {
  x <- tolower(as.character(x))
  x[is.na(x)] <- ""
  from <- "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e6\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff"
  to <- "aaaaaaaceeeeiiiinoooooouuuuyy"
  # chartr needs equal lengths: map ae-ligature to "a" here, handled as "ae" below.
  x <- gsub("\u00e6", "ae", x, fixed = TRUE)
  x <- gsub("\u00df", "ss", x, fixed = TRUE)
  chartr(from, to, x)
}

# Split a query into terms; "quoted phrases" stay together.
.mp_query_terms <- function(query) {
  if (is.null(query) || !length(query) || all(is.na(query))) return(character())
  query <- paste(query[!is.na(query)], collapse = " ")
  phrases <- regmatches(query, gregexpr('"[^"]+"', query))[[1L]]
  rest <- gsub('"[^"]+"', " ", query)
  terms <- c(gsub('"', "", phrases), strsplit(trimws(rest), "\\s+")[[1L]])
  terms <- .mp_fold_text(trimws(terms))
  unique(terms[nzchar(terms)])
}

.mp_search_fields <- c("title", "abstract", "subjects", "authors", "programme")

# Case- and accent-folded copies of the searchable fields. Computed once when
# the catalogue is written, so each search is a plain substring scan.
.mp_fold_documents <- function(docs) {
  out <- lapply(.mp_search_fields, function(f) .mp_fold_text(docs[[f]]))
  names(out) <- .mp_search_fields
  as.data.frame(out, stringsAsFactors = FALSE)
}

# TRUE for documents where every term appears in at least one of `fields`.
# `folded` is the precomputed .mp_fold_documents() table, when available.
.mp_match_query <- function(docs, terms, fields, folded = NULL) {
  if (!length(terms)) return(rep(TRUE, nrow(docs)))
  if (is.null(folded) || nrow(folded) != nrow(docs)) folded <- .mp_fold_documents(docs)
  haystack <- do.call(paste, c(lapply(fields, function(f) folded[[f]]), sep = " \u0001 "))
  keep <- rep(TRUE, nrow(docs))
  for (term in terms) keep <- keep & grepl(term, haystack, fixed = TRUE)
  keep
}

# ---- argument checks ------------------------------------------------------------------

.mp_check_choice <- function(x, choices, arg) {
  if (identical(x, "all") || is.null(x)) return("all")
  bad <- setdiff(x, choices)
  if (length(bad)) {
    stop(arg, " must be \"all\" or one or more of: ", paste(choices, collapse = ", "),
         ". Unknown: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  x
}

.mp_check_year_range <- function(year_range) {
  if (length(year_range) != 2L) stop("year_range must have two values, e.g. c(2000, NA).", call. = FALSE)
  yr <- suppressWarnings(as.integer(year_range))
  if (any(!is.na(year_range) & is.na(yr))) stop("year_range must be numeric years or NA.", call. = FALSE)
  if (!anyNA(yr) && yr[1] > yr[2]) stop("year_range must be c(from, to) with from <= to.", call. = FALSE)
  yr
}

# ---- catalogue availability ---------------------------------------------------------------

.mp_describe_catalogue <- function(info) {
  info <- info[info$cached %in% TRUE, , drop = FALSE]
  codes <- .mp_provider_info()$code[match(info$provider, .mp_provider_info()$provider)]
  age <- ifelse(info$age_days < 1, "today",
                ifelse(info$age_days < 2, "1 day old", paste0(floor(info$age_days), " days old")))
  part <- ifelse(info$complete %in% FALSE, ", partial", "")
  paste0(codes, " (", format(info$n_documents, big.mark = ",", trim = TRUE), " documents, fetched ",
         format(info$fetched_at, "%Y-%m-%d"), ", ", age, part, ")")
}

.mp_ask_menu <- function(choices, title) utils::menu(choices, title = title)

# Make sure the requested providers are cached. Interactive sessions are
# offered a harvest; scripts get an error naming update_catalogue().
.mp_ensure_catalogue <- function(ids, ask = interactive()) {
  check <- function() {
    info <- catalogue_info(ids)
    usable <- info$cached %in% TRUE & !(info$outdated_schema %in% TRUE)
    list(info = info, usable = usable, missing = info$provider[!usable])
  }
  state <- check()
  if (!length(state$missing)) return(invisible(state$info))

  if (isTRUE(ask)) {
    codes <- .mp_provider_info()$code[match(state$missing, .mp_provider_info()$provider)]
    answer <- .mp_ask_menu(
      c("Yes, harvest it now", "No"),
      title = paste0("No local catalogue for ", paste(codes, collapse = ", "),
                     ". Harvest the metadata now? (This downloads metadata only, not files.)")
    )
    if (identical(answer, 1L)) {
      update_catalogue(state$missing, verbose = TRUE)
      state <- check()
      if (!length(state$missing)) return(invisible(state$info))
    }
  }
  info <- state$info
  usable <- state$usable
  missing <- state$missing
  codes <- .mp_provider_info()$code[match(missing, .mp_provider_info()$provider)]
  if (!any(usable)) {
    stop(
      "No local catalogue for ", paste(codes, collapse = ", "), ". ",
      "Run update_catalogue(", if (length(missing) < length(.mp_adapter_ids()))
        paste0("c(", paste0('"', codes, '"', collapse = ", "), ")") else "", ") first.",
      call. = FALSE
    )
  }
  warning(
    "Not searching ", paste(codes, collapse = ", "), ": no usable local catalogue. ",
    "Run update_catalogue() to include them.",
    call. = FALSE
  )
  invisible(info)
}

# ---- search_documents --------------------------------------------------------------------

#' Search PME theses and papers across providers
#'
#' Searches the local metadata catalogue built by [update_catalogue()]. Every
#' call reports which cached catalogues it used and how old they are.
#'
#' @param query Words to look for. All words must appear (in any of `fields`);
#'   put a phrase in double quotes to match it exactly. Matching ignores case
#'   and accents. `NULL` returns every document that passes the filters.
#' @param fields Which text to search: any of `"title"`, `"abstract"`,
#'   `"subjects"`, `"authors"` and `"programme"`.
#' @param providers `"all"`, or provider codes, IDs or organisation names from
#'   [list_providers()].
#' @param doc_type `"all"` or one or more of `"thesis"`, `"research_paper"`,
#'   `"report"`, `"article"`, `"book"`, `"book_chapter"`, `"other"`.
#' @param degree_level `"all"` or one or more of `"bachelor"`, `"master"`,
#'   `"doctoral"`, `"military_professional"`, `"professional"`. Documents
#'   without a known level are dropped when a level is given.
#' @param year_range Two years, `c(from, to)`; use `NA` for an open end.
#' @param language Two-letter language codes such as `"en"` or `"sv"`, or
#'   `NULL` for all languages.
#' @param has_file `TRUE` for documents with a public file, `FALSE` for
#'   metadata-only records, `NA` for both.
#' @param refresh Update the catalogue before searching.
#' @returns A tibble with one row per document. Pass it, or a filtered
#'   version of it, to [download_documents()] or [bulk_download()].
#' @examples
#' \donttest{
#' old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
#' update_catalogue("NDUC", max_records = 50)
#' if (isTRUE(catalogue_info("NDUC")$cached)) {
#'   theses <- search_documents("security", providers = "NDUC", doc_type = "thesis")
#'   theses[, c("year", "title")]
#' }
#' options(old)
#' }
#' @export
search_documents <- function(query = NULL,
                             fields = c("title", "abstract", "subjects"),
                             providers = "all",
                             doc_type = "all",
                             degree_level = "all",
                             year_range = c(NA, NA),
                             language = NULL,
                             has_file = NA,
                             refresh = FALSE) {
  fields <- unique(fields)
  bad_fields <- setdiff(fields, c("title", "abstract", "subjects", "authors", "programme"))
  if (length(bad_fields)) stop("Unknown field: ", paste(bad_fields, collapse = ", "), call. = FALSE)
  doc_type <- .mp_check_choice(doc_type, .mp_doc_types, "doc_type")
  degree_level <- .mp_check_choice(degree_level, .mp_degree_levels, "degree_level")
  years <- .mp_check_year_range(year_range)
  if (length(has_file) != 1L || !is.logical(has_file)) stop("has_file must be TRUE, FALSE or NA.", call. = FALSE)
  ids <- .mp_resolve_providers(providers)

  if (isTRUE(refresh)) update_catalogue(ids, verbose = interactive())
  .mp_ensure_catalogue(ids)

  docs <- .mp_read_catalogue(ids)
  info <- attr(docs, "catalogue")
  folded <- attr(docs, "folded")
  info <- info[info$cached %in% TRUE & !(info$outdated_schema %in% TRUE), , drop = FALSE]
  usable <- docs$provider %in% info$provider
  docs <- docs[usable, , drop = FALSE]
  folded <- folded[usable, , drop = FALSE]
  message("Searching cached catalogue: ", paste(.mp_describe_catalogue(info), collapse = "; "))

  keep <- .mp_match_query(docs, .mp_query_terms(query), fields, folded = folded)
  if (!identical(doc_type, "all")) keep <- keep & docs$doc_type %in% doc_type
  if (!identical(degree_level, "all")) keep <- keep & docs$degree_level %in% degree_level
  if (!is.na(years[1])) keep <- keep & !is.na(docs$year) & docs$year >= years[1]
  if (!is.na(years[2])) keep <- keep & !is.na(docs$year) & docs$year <= years[2]
  if (length(language)) keep <- keep & docs$language %in% .mp_normalise_language(language)
  if (!is.na(has_file)) keep <- keep & docs$has_file %in% has_file

  out <- docs[keep, , drop = FALSE]
  out <- out[order(-ifelse(is.na(out$year), -Inf, out$year), out$title), , drop = FALSE]
  .mp_as_search_result(out)
}

# Present documents to users: readable provider codes, no internal columns,
# a plain tibble.
.mp_as_search_result <- function(docs) {
  info <- .mp_provider_info()
  docs$provider <- info$code[match(docs$provider, info$provider)]
  docs$source_collection <- NULL
  rownames(docs) <- NULL
  attr(docs, "catalogue") <- NULL
  tibble::as_tibble(docs)
}
