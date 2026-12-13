# Metadata catalogue cache.
#
# The catalogue is the package's search cache. Each provider's harvest is
# stored as one .rds file in the user cache directory, holding:
#
#   documents  the standard document table (what search_documents() returns)
#   records    the provider's V1 records (what the download engine needs)
#   meta       when and how the harvest was made
#
# Harvests happen on first use or when the user asks for a refresh; every
# other call reuses the cache and reports how old it is.

.mp_catalogue_dir <- function() {
  dir <- getOption("militaRy.catalogue_dir")
  if (is.null(dir) || !nzchar(dir)) dir <- Sys.getenv("MILITARY_CATALOGUE_DIR", unset = "")
  if (!nzchar(dir)) dir <- .mp_user_path("cache", "catalogue")
  dir
}

.mp_catalogue_path <- function(provider, dir = .mp_catalogue_dir()) {
  file.path(dir, paste0(provider, ".rds"))
}

# Resolve user-supplied provider names to adapter IDs. Accepts "all", adapter
# IDs ("fhs_diva"), short codes ("FHS") and organisation names
# ("Swedish Defence University"), case-insensitively.
.mp_resolve_providers <- function(providers = "all") {
  ids <- .mp_adapter_ids()
  if (is.null(providers) || identical(tolower(as.character(providers)), "all")) return(ids)
  info <- .mp_provider_info()
  lookup <- c(
    stats::setNames(ids, tolower(ids)),
    stats::setNames(info$provider, tolower(info$code)),
    stats::setNames(info$provider, tolower(info$organisation))
  )
  key <- tolower(trimws(as.character(providers)))
  out <- unname(lookup[key])
  if (anyNA(out)) {
    stop(
      "Unknown provider: ", paste(providers[is.na(out)], collapse = ", "),
      ". Use list_providers() to see the available providers.",
      call. = FALSE
    )
  }
  unique(out)
}

# Each provider has three files: <id>.rds (documents and folded search text,
# read by searches), <id>.records.rds (provider records, read by downloads)
# and <id>.meta.rds (harvest metadata, read by status checks).
.mp_catalogue_records_path <- function(path) sub("[.]rds$", ".records.rds", path)
.mp_catalogue_meta_path <- function(path) sub("[.]rds$", ".meta.rds", path)

.mp_save_rds_atomic <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  saveRDS(object, tmp)
  if (file.exists(path)) unlink(path)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(path)
}

.mp_write_catalogue_entry <- function(entry, path) {
  # Records first: a documents file never points at records that are missing.
  .mp_save_rds_atomic(entry$records, .mp_catalogue_records_path(path))
  .mp_save_rds_atomic(
    list(documents = entry$documents, meta = entry$meta, folded = .mp_fold_documents(entry$documents)),
    path
  )
  .mp_save_rds_atomic(entry$meta, .mp_catalogue_meta_path(path))
}

# Harvest metadata without loading documents. Falls back to the documents
# file for catalogues written before the meta file existed.
.mp_read_catalogue_meta <- function(provider, dir = .mp_catalogue_dir()) {
  path <- .mp_catalogue_path(provider, dir)
  if (!file.exists(path)) return(NULL)
  mpath <- .mp_catalogue_meta_path(path)
  meta <- if (file.exists(mpath)) tryCatch(readRDS(mpath), error = function(e) NULL) else NULL
  if (is.list(meta) && !is.null(meta$fetched_at)) return(meta)
  .mp_read_catalogue_entry(provider, dir)$meta
}

.mp_read_catalogue_entry <- function(provider, dir = .mp_catalogue_dir(), records = FALSE) {
  path <- .mp_catalogue_path(provider, dir)
  if (!file.exists(path)) return(NULL)
  entry <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(entry) || is.null(entry$meta) || !is.data.frame(entry$documents)) return(NULL)
  if (isTRUE(records)) {
    rpath <- .mp_catalogue_records_path(path)
    entry$records <- if (file.exists(rpath)) tryCatch(readRDS(rpath), error = function(e) NULL) else NULL
  }
  entry
}

.mp_package_version <- function() {
  tryCatch(as.character(utils::packageVersion("militaRy")), error = function(e) "dev")
}

# Row-bind data frames whose columns differ, filling missing columns with NA.
.mp_bind_rows_fill <- function(a, b) {
  cols <- union(names(a), names(b))
  for (col in setdiff(cols, names(a))) a[[col]] <- rep(NA, nrow(a))
  for (col in setdiff(cols, names(b))) b[[col]] <- rep(NA, nrow(b))
  out <- rbind(a[cols], b[cols])
  rownames(out) <- NULL
  out
}

# Replace rows of `old` that reappear in `new` (by `key`) and append the rest.
.mp_merge_by <- function(old, new, key) {
  kept <- old[!old[[key]] %in% new[[key]], , drop = FALSE]
  .mp_bind_rows_fill(kept, new)
}

# An incremental update is possible when the provider supports selective
# harvesting and there is a complete cache made with the current schema.
.mp_can_update_incrementally <- function(adapter, previous, max_records, full) {
  !isTRUE(full) && isTRUE(adapter$incremental) && !is.finite(max_records) &&
    !is.null(previous) && is.data.frame(previous$records) && isTRUE(previous$meta$complete) &&
    identical(previous$meta$schema_version, .mp_schema_version)
}

# Harvest one provider and store it. Returns a one-row summary; a failed
# harvest leaves any existing cache untouched.
.mp_update_catalogue_one <- function(provider, max_records = Inf, full = FALSE, verbose = FALSE,
                                     dir = .mp_catalogue_dir()) {
  adapter <- .mp_adapter(provider)
  previous <- .mp_read_catalogue_entry(provider, dir, records = TRUE)
  incremental <- .mp_can_update_incrementally(adapter, previous, max_records, full)
  # Overlap by a day so records changed during the last harvest are not missed.
  since <- if (incremental) as.Date(substr(previous$meta$fetched_at, 1L, 10L)) - 1L else NULL

  started <- Sys.time()
  result <- tryCatch({
    records <- adapter$harvest(max_records = max_records, verbose = verbose, since = since)
    documents <- adapter$normalise(records)
    list(records = records, documents = documents)
  }, error = function(e) e)
  seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))

  if (inherits(result, "error")) {
    return(data.frame(
      provider = provider, status = "failed", mode = if (incremental) "incremental" else "full",
      n_documents = NA_integer_, n_changed = NA_integer_, seconds = round(seconds, 1),
      message = conditionMessage(result), stringsAsFactors = FALSE
    ))
  }

  n_changed <- nrow(result$documents)
  if (incremental) {
    result$records <- .mp_merge_by(previous$records, result$records, "military_id")
    result$documents <- .mp_merge_by(previous$documents, result$documents, "doc_id")
  }
  fetched_at <- format(started, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  meta <- list(
    provider = provider,
    fetched_at = fetched_at,
    last_full_at = if (incremental) previous$meta$last_full_at %||% previous$meta$fetched_at else fetched_at,
    mode = if (incremental) "incremental" else "full",
    package_version = .mp_package_version(),
    schema_version = .mp_schema_version,
    n_documents = nrow(result$documents),
    n_records = nrow(result$records),
    n_changed = n_changed,
    harvest_seconds = round(seconds, 1),
    complete = !is.finite(max_records)
  )
  .mp_write_catalogue_entry(
    list(documents = result$documents, records = result$records, meta = meta),
    .mp_catalogue_path(provider, dir)
  )
  data.frame(
    provider = provider, status = "updated", mode = meta$mode, n_documents = meta$n_documents,
    n_changed = n_changed, seconds = meta$harvest_seconds, message = NA_character_,
    stringsAsFactors = FALSE
  )
}

#' Harvest or refresh the metadata catalogue
#'
#' Downloads document metadata (titles, authors, abstracts, file links, but
#' no files) from each provider and stores it in the local catalogue, which
#' [search_documents()] then searches. Run it once before searching, and
#' again whenever you want fresher data.
#'
#' @param providers Providers to update: `"all"`, or names from
#'   [list_providers()] (provider IDs, short codes such as `"FHS"`, or
#'   organisation names).
#' @param max_records Maximum records per provider. Use a small number to try
#'   the package quickly; such partial harvests are marked as incomplete.
#' @param full Force a complete re-harvest. By default, providers that
#'   support it (the OAI-PMH repositories) only fetch records changed since
#'   the last complete harvest and merge them into the catalogue.
#' @param verbose Print progress messages.
#' @returns Invisibly, a data frame with one row per provider: `provider`,
#'   `status` (`"updated"` or `"failed"`), `mode` (`"full"` or
#'   `"incremental"`), `n_documents`, `n_changed`, `seconds` and `message`.
#'   A failed provider keeps its previous catalogue.
#' @examples
#' \donttest{
#' # A temporary catalogue, so the example leaves nothing behind.
#' old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
#' update_catalogue("NDUC", max_records = 20)
#' catalogue_info("NDUC")
#' options(old)
#' }
#' @export
update_catalogue <- function(providers = "all", max_records = Inf, full = FALSE, verbose = interactive()) {
  ids <- .mp_resolve_providers(providers)
  .mp_check_web_packages()
  dir <- .mp_catalogue_dir()
  rows <- lapply(ids, function(id) {
    if (isTRUE(verbose)) message("Updating ", .mp_provider_label(id), " ...")
    row <- .mp_update_catalogue_one(id, max_records = max_records, full = full, verbose = FALSE, dir = dir)
    if (isTRUE(verbose)) {
      if (identical(row$status, "updated") && identical(row$mode, "incremental")) {
        message("  ", format(row$n_changed, big.mark = ","), " new or changed; ",
                format(row$n_documents, big.mark = ","), " documents in total (", row$seconds, "s)")
      } else if (identical(row$status, "updated")) {
        message("  ", format(row$n_documents, big.mark = ","), " documents in ", row$seconds, "s")
      } else {
        message("  failed: ", row$message, " (previous catalogue kept)")
      }
    }
    row
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  invisible(out)
}

.mp_provider_label <- function(provider) {
  info <- .mp_provider_info()
  i <- match(provider, info$provider)
  if (is.na(i)) provider else paste0(info$organisation[i], " (", info$platform[i], ")")
}

#' Describe the local metadata catalogue
#'
#' @param providers Providers to describe: `"all"` or names from
#'   [list_providers()].
#' @returns A data frame with one row per provider: whether it is cached, when
#'   it was fetched, its age in days, the number of documents, whether the
#'   harvest was complete, whether it needs refreshing because it was made by
#'   an older schema, and the cache file path.
#' @examples
#' catalogue_info()
#' @export
catalogue_info <- function(providers = "all") {
  ids <- .mp_resolve_providers(providers)
  dir <- .mp_catalogue_dir()
  info <- .mp_provider_info()
  rows <- lapply(ids, function(id) {
    meta <- .mp_read_catalogue_meta(id, dir)
    fetched <- as.POSIXct(if (is.null(meta)) NA_character_ else meta$fetched_at,
                          format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    data.frame(
      provider = id,
      organisation = info$organisation[match(id, info$provider)],
      cached = !is.null(meta),
      fetched_at = fetched,
      age_days = if (is.null(meta)) NA_real_ else
        round(as.numeric(difftime(Sys.time(), fetched, units = "days")), 1),
      n_documents = if (is.null(meta)) NA_integer_ else as.integer(meta$n_documents),
      complete = if (is.null(meta)) NA else isTRUE(meta$complete),
      last_update = if (is.null(meta)) NA_character_ else meta$mode %||% "full",
      outdated_schema = if (is.null(meta)) NA else !identical(meta$schema_version, .mp_schema_version),
      path = .mp_catalogue_path(id, dir),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Remove cached catalogue data
#'
#' Deletes the local metadata catalogue for the chosen providers. Downloaded
#' files are not touched. The next [search_documents()] or
#' [update_catalogue()] call harvests the metadata again.
#'
#' @param providers Providers to clear: `"all"` or names from
#'   [list_providers()].
#' @returns Invisibly, the providers whose catalogue was removed.
#' @examples
#' old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
#' clear_catalogue("NDUC")
#' options(old)
#' @export
clear_catalogue <- function(providers = "all") {
  ids <- .mp_resolve_providers(providers)
  paths <- .mp_catalogue_path(ids, .mp_catalogue_dir())
  present <- file.exists(paths)
  if (any(present)) {
    unlink(c(paths[present], .mp_catalogue_records_path(paths[present]), .mp_catalogue_meta_path(paths[present])))
  }
  invisible(ids[present])
}

# Combined documents for the given providers, with a "catalogue" attribute
# describing where each provider's rows came from and how old they are.
.mp_read_catalogue <- function(providers = "all") {
  ids <- .mp_resolve_providers(providers)
  dir <- .mp_catalogue_dir()
  entries <- lapply(ids, .mp_read_catalogue_entry, dir = dir)
  have <- !vapply(entries, is.null, logical(1L))
  docs <- if (any(have)) do.call(rbind, lapply(entries[have], `[[`, "documents")) else .mp_empty_documents()
  # Folded search text, aligned row by row with `docs`; entries written
  # before it was stored get it computed here.
  folded <- lapply(entries[have], function(e) {
    f <- e$folded
    if (is.data.frame(f) && nrow(f) == nrow(e$documents)) f else .mp_fold_documents(e$documents)
  })
  folded <- if (length(folded)) do.call(rbind, folded) else .mp_fold_documents(docs)
  rownames(docs) <- NULL
  rownames(folded) <- NULL
  attr(docs, "catalogue") <- catalogue_info(ids)
  attr(docs, "folded") <- folded
  docs
}
