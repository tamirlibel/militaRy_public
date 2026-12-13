# Package-wide deterministic identity helpers.

mp_make_id <- function(provider_id,
                       provider_record_id = NULL,
                       oai_id = NULL,
                       canonical_url = NULL,
                       title = NULL,
                       authors = NULL,
                       year = NULL,
                       institution = NULL,
                       provider_id_type = NULL) {
  lengths <- vapply(
    list(provider_id, provider_record_id, oai_id, canonical_url, title,
         authors, year, institution, provider_id_type),
    function(x) if (is.null(x)) 0L else length(x), integer(1L)
  )
  n <- max(lengths)
  provider_id <- .mp_recycle_id_arg(provider_id, "provider_id", n)
  provider_record_id <- .mp_recycle_id_arg(provider_record_id, "provider_record_id", n)
  oai_id <- .mp_recycle_id_arg(oai_id, "oai_id", n)
  canonical_url <- .mp_recycle_id_arg(canonical_url, "canonical_url", n)
  title <- .mp_recycle_id_arg(title, "title", n)
  authors <- .mp_recycle_id_arg(authors, "authors", n)
  year <- .mp_recycle_id_arg(year, "year", n)
  institution <- .mp_recycle_id_arg(institution, "institution", n)
  provider_id_type <- .mp_recycle_id_arg(provider_id_type, "provider_id_type", n)

  vapply(seq_len(n), function(i) {
    .mp_make_id_one(
      provider_id[[i]], provider_record_id[[i]], oai_id[[i]],
      canonical_url[[i]], title[[i]], authors[[i]], year[[i]],
      institution[[i]], provider_id_type[[i]]
    )
  }, character(1L), USE.NAMES = FALSE)
}

mp_add_ids <- function(data,
                       provider_id,
                       provider_record_id_col = NULL,
                       oai_id_col = NULL,
                       canonical_url_col = NULL,
                       title_col = NULL,
                       authors_col = NULL,
                       year_col = NULL,
                       institution_col = NULL,
                       provider_id_type = NULL) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  n <- nrow(data)
  provider_id_vec <- rep(provider_id, n)
  provider_record_id <- .mp_id_col_or_na(data, provider_record_id_col)
  oai_id <- .mp_id_col_or_na(data, oai_id_col)
  canonical_url <- .mp_id_col_or_na(data, canonical_url_col)
  title <- .mp_id_col_or_na(data, title_col)
  authors <- .mp_id_col_or_na(data, authors_col)
  year <- .mp_id_col_or_na(data, year_col)
  institution <- .mp_id_col_or_na(data, institution_col)
  id_type <- .mp_recycle_id_arg(provider_id_type, "provider_id_type", n)

  data$military_id <- mp_make_id(
    provider_id_vec, provider_record_id, oai_id, canonical_url,
    title, authors, year, institution, id_type
  )
  data$provider_id <- provider_id_vec
  data$provider_record_id <- .mp_primary_provider_record_id(
    provider_record_id, oai_id, canonical_url, title, authors, year, institution
  )
  data$provider_id_type <- .mp_infer_id_type(
    provider_record_id, oai_id, canonical_url, id_type
  )
  first <- c("military_id", "provider_id", "provider_record_id", "provider_id_type")
  data[, c(first, setdiff(names(data), first)), drop = FALSE]
}

.mp_make_id_one <- function(provider_id, provider_record_id, oai_id,
                            canonical_url, title, authors, year, institution,
                            provider_id_type) {
  if (.mp_id_blank(provider_id)) stop("provider_id is required.", call. = FALSE)
  provider_slug <- .mp_id_slug(provider_id)
  if (!.mp_id_blank(provider_record_id)) {
    type <- if (.mp_id_blank(provider_id_type)) "record" else provider_id_type
    return(paste("mil", provider_slug, .mp_id_slug(type), .mp_id_slug(provider_record_id), sep = "_"))
  }
  if (!.mp_id_blank(oai_id)) {
    type <- if (.mp_id_blank(provider_id_type)) "oai" else provider_id_type
    return(paste("mil", provider_slug, .mp_id_slug(type), .mp_id_slug(oai_id), sep = "_"))
  }
  if (!.mp_id_blank(canonical_url)) {
    type <- if (.mp_id_blank(provider_id_type)) "url" else provider_id_type
    return(paste("mil", provider_slug, .mp_id_slug(type), .mp_hash_id_text(canonical_url), sep = "_"))
  }
  if (.mp_id_blank(title) && .mp_id_blank(authors) && .mp_id_blank(year)) {
    stop(
      "Cannot create deterministic ID without a provider record ID, OAI ID, URL, or stable metadata.",
      call. = FALSE
    )
  }
  fingerprint <- paste(provider_id, title, authors, year, institution, sep = "|")
  type <- if (.mp_id_blank(provider_id_type)) "meta" else provider_id_type
  paste("mil", provider_slug, .mp_id_slug(type), .mp_hash_id_text(fingerprint), sep = "_")
}

.mp_recycle_id_arg <- function(x, name, n = NULL) {
  if (is.null(x)) {
    if (is.null(n)) return(NA_character_)
    return(rep(NA_character_, n))
  }
  x <- as.character(x)
  if (is.null(n)) return(x)
  if (length(x) == 1L) return(rep(x, n))
  if (length(x) == n) return(x)
  stop(name, " must have length 1 or ", n, ".", call. = FALSE)
}

.mp_id_col_or_na <- function(data, column) {
  if (is.null(column) || !column %in% names(data)) return(rep(NA_character_, nrow(data)))
  as.character(data[[column]])
}

.mp_infer_id_type <- function(provider_record_id, oai_id, canonical_url,
                              provider_id_type) {
  inferred <- rep("meta", length(provider_record_id))
  inferred[!.mp_id_blank_vec(canonical_url)] <- "url"
  inferred[!.mp_id_blank_vec(oai_id)] <- "oai"
  inferred[!.mp_id_blank_vec(provider_record_id)] <- "record"
  explicit <- !.mp_id_blank_vec(provider_id_type)
  inferred[explicit] <- provider_id_type[explicit]
  inferred
}

.mp_primary_provider_record_id <- function(provider_record_id, oai_id,
                                           canonical_url, title, authors, year,
                                           institution) {
  out <- provider_record_id
  use <- .mp_id_blank_vec(out) & !.mp_id_blank_vec(oai_id)
  out[use] <- oai_id[use]
  use <- .mp_id_blank_vec(out) & !.mp_id_blank_vec(canonical_url)
  out[use] <- canonical_url[use]
  use <- .mp_id_blank_vec(out)
  out[use] <- paste(title[use], authors[use], year[use], institution[use], sep = "|")
  out
}

.mp_id_slug <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  ifelse(nzchar(x), x, "missing")
}

.mp_hash_id_text <- function(x, n = 12L) {
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  writeBin(charToRaw(enc2utf8(as.character(x))), path)
  substr(as.character(tools::md5sum(path)), 1L, n)
}

.mp_id_blank <- function(x) {
  is.null(x) || length(x) == 0L || is.na(x) || !nzchar(trimws(as.character(x)))
}

.mp_id_blank_vec <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
