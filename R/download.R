# Downloading documents found with search_documents().
#
# Both public download functions take document IDs (or a data frame with a
# doc_id column, such as search results), look the documents up in the local
# catalogue, and hand each provider's records to the single download engine
# (.mp_download_documents()). Progress is kept in a manifest in `dir`, one row
# per document, so runs can be resumed and inspected with download_status().

.mp_manifest_name <- "militaRy_manifest.csv"

.mp_manifest_columns <- c(
  "doc_id", "provider", "title", "year", "status", "files", "bytes",
  "attempts", "last_attempt", "error"
)

.mp_check_dir <- function(dir) {
  if (missing(dir) || is.null(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) {
    stop("dir must be a single directory path where files and the manifest are kept.", call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  normalizePath(dir, winslash = "/", mustWork = TRUE)
}

.mp_doc_ids_from <- function(x) {
  if (is.data.frame(x)) {
    if (!"doc_id" %in% names(x)) {
      stop("x must have a doc_id column, as returned by search_documents().", call. = FALSE)
    }
    x <- x$doc_id
  }
  if (!is.character(x)) stop("x must be document IDs or a data frame with a doc_id column.", call. = FALSE)
  ids <- unique(x[!is.na(x) & nzchar(x)])
  if (!length(ids)) stop("x contains no document IDs.", call. = FALSE)
  ids
}

# Catalogue rows (internal provider IDs) for the requested document IDs.
.mp_lookup_documents <- function(ids) {
  docs <- .mp_read_catalogue("all")
  found <- docs[match(ids, docs$doc_id), , drop = FALSE]
  unknown <- ids[is.na(found$doc_id)]
  if (length(unknown)) {
    shown <- utils::head(unknown, 5L)
    stop(
      length(unknown), " document ID(s) are not in the local catalogue, e.g. ",
      paste(shown, collapse = ", "), ". ",
      "Search with search_documents() first, or run update_catalogue().",
      call. = FALSE
    )
  }
  rownames(found) <- NULL
  found
}

.mp_provider_code <- function(provider) {
  info <- .mp_provider_info()
  out <- info$code[match(provider, info$provider)]
  ifelse(is.na(out), provider, out)
}

.mp_provider_id <- function(code) {
  info <- .mp_provider_info()
  out <- info$provider[match(code, info$code)]
  ifelse(is.na(out), code, out)
}

# ---- manifest -------------------------------------------------------------------------

.mp_empty_manifest <- function() {
  data.frame(
    doc_id = character(), provider = character(), title = character(), year = integer(),
    status = character(), files = character(), bytes = numeric(), attempts = integer(),
    last_attempt = character(), error = character(), stringsAsFactors = FALSE
  )
}

.mp_read_manifest <- function(dir) {
  path <- file.path(dir, .mp_manifest_name)
  if (!file.exists(path)) return(.mp_empty_manifest())
  m <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), encoding = "UTF-8",
                       colClasses = c(year = "integer", bytes = "numeric", attempts = "integer"))
  for (col in setdiff(.mp_manifest_columns, names(m))) m[[col]] <- NA
  m[.mp_manifest_columns]
}

.mp_write_manifest <- function(manifest, dir) {
  path <- file.path(dir, .mp_manifest_name)
  tmp <- paste0(path, ".tmp")
  utils::write.csv(manifest[.mp_manifest_columns], tmp, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  if (file.exists(path)) unlink(path)
  if (!file.rename(tmp, path)) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(path)
}

# Add documents to the manifest as "pending" unless they are already listed.
.mp_manifest_add <- function(manifest, docs) {
  new <- docs[!docs$doc_id %in% manifest$doc_id, , drop = FALSE]
  if (!nrow(new)) return(manifest)
  rows <- data.frame(
    doc_id = new$doc_id, provider = .mp_provider_code(new$provider), title = new$title,
    year = as.integer(new$year), status = "pending", files = NA_character_, bytes = NA_real_,
    attempts = 0L, last_attempt = NA_character_, error = NA_character_, stringsAsFactors = FALSE
  )
  out <- rbind(manifest, rows)
  rownames(out) <- NULL
  out
}

.mp_manifest_update <- function(manifest, outcomes) {
  i <- match(outcomes$doc_id, manifest$doc_id)
  manifest$status[i] <- outcomes$status
  manifest$files[i] <- outcomes$files
  manifest$bytes[i] <- outcomes$bytes
  manifest$error[i] <- outcomes$error
  tried <- outcomes$attempted
  manifest$attempts[i[tried]] <- ifelse(is.na(manifest$attempts[i[tried]]), 0L, manifest$attempts[i[tried]]) + 1L
  manifest$last_attempt[i[tried]] <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  manifest
}

# ---- running the engine ------------------------------------------------------------------

# One row per document from the engine's per-file queue and results.
.mp_document_outcomes <- function(docs, queue, results) {
  rows <- lapply(seq_len(nrow(docs)), function(i) {
    id <- docs$doc_id[[i]]
    key <- function(d) if ("doc_id" %in% names(d)) d$doc_id else d$military_id
    q <- if (!NROW(queue)) NULL else queue[key(queue) %in% id, , drop = FALSE]
    r <- if (!NROW(results)) NULL else results[key(results) %in% id, , drop = FALSE]
    ok_files <- as.character(c(
      if (NROW(q)) q$target_file[q$queue_status == "already_downloaded"],
      if (NROW(r)) r$target_file[grepl("^available_", r$result_status)]
    ))
    ok_files <- unique(ok_files[!is.na(ok_files) & file.exists(ok_files)])
    attempted <- NROW(r) > 0L
    status <- if (length(ok_files)) {
      "downloaded"
    } else if (attempted) {
      "failed"
    } else if (!NROW(q) || all(q$queue_status == "missing_url")) {
      "no_file"
    } else {
      "pending"
    }
    error <- if (identical(status, "failed")) {
      paste(unique(stats::na.omit(c(r$result_status, r$result_error))), collapse = "; ")
    } else NA_character_
    data.frame(
      doc_id = id,
      status = status,
      files = if (length(ok_files)) paste(ok_files, collapse = "; ") else NA_character_,
      bytes = if (length(ok_files)) sum(file.size(ok_files)) else NA_real_,
      error = error,
      attempted = attempted,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Download the given catalogue documents into `dir`, provider by provider.
.mp_run_downloads <- function(docs, dir, wayback = FALSE, sleep = 1, timeout = 120, verbose = TRUE) {
  parts <- lapply(unique(docs$provider), function(p) {
    these <- docs[docs$provider == p, , drop = FALSE]
    entry <- .mp_read_catalogue_entry(p, records = TRUE)
    records <- entry$records
    if (!is.data.frame(records)) records <- data.frame(military_id = character())
    records <- records[records$military_id %in% these$doc_id, , drop = FALSE]
    if (!nrow(records)) return(.mp_document_outcomes(these, NULL, NULL))
    if (isTRUE(verbose)) {
      message(.mp_provider_code(p), ": ", nrow(records), " document(s)")
    }
    res <- tryCatch(
      .mp_download_documents(
        records, p, dir = dir, batch_size = .Machine$integer.max, sleep = sleep,
        timeout = timeout, wayback = wayback, verbose = verbose
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      out <- .mp_document_outcomes(these, NULL, NULL)
      out$status <- "failed"
      out$error <- conditionMessage(res)
      out$attempted <- TRUE
      return(out)
    }
    .mp_document_outcomes(these, res[["queue", exact = TRUE]], res[["results", exact = TRUE]])
  })
  out <- do.call(rbind, parts)
  out[match(docs$doc_id, out$doc_id), , drop = FALSE]
}

.mp_as_download_result <- function(docs, outcomes) {
  tibble::tibble(
    doc_id = docs$doc_id,
    provider = .mp_provider_code(docs$provider),
    title = docs$title,
    status = outcomes$status,
    files = outcomes$files,
    bytes = outcomes$bytes,
    error = outcomes$error
  )
}

# ---- public functions ------------------------------------------------------------------------

#' Download specific documents
#'
#' Downloads the files for a set of documents, typically a filtered result of
#' [search_documents()]. Files are saved in `dir`, one subfolder per
#' provider, and recorded in the manifest that [download_status()] reads.
#' Documents already downloaded into `dir` are not fetched again.
#'
#' @param x Document IDs, or a data frame with a `doc_id` column such as the
#'   result of [search_documents()].
#' @param dir Folder for the downloaded files and the manifest.
#' @param wayback If a file cannot be downloaded from the provider, try an
#'   archived copy from the Internet Archive's Wayback Machine.
#' @param sleep Seconds to wait between files from the same provider.
#' @param timeout Seconds to wait for a single file.
#' @param verbose Print progress.
#' @returns A tibble with one row per document: `doc_id`, `provider`,
#'   `title`, `status` (`"downloaded"`, `"failed"`, `"no_file"` or
#'   `"pending"`), `files` (local paths, separated by `"; "`), `bytes` and
#'   `error`.
#' @examples
#' \donttest{
#' old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
#' update_catalogue("NDUC", max_records = 50)
#' if (isTRUE(catalogue_info("NDUC")$cached)) {
#'   hits <- search_documents(providers = "NDUC", has_file = TRUE)
#'   if (nrow(hits) > 0) {
#'     got <- download_documents(utils::head(hits, 1), dir = file.path(tempdir(), "corpus"))
#'     got[, c("status", "files")]
#'   }
#' }
#' options(old)
#' }
#' @export
download_documents <- function(x, dir, wayback = FALSE, sleep = 1, timeout = 120, verbose = interactive()) {
  dir <- .mp_check_dir(dir)
  .mp_check_web_packages()
  docs <- .mp_lookup_documents(.mp_doc_ids_from(x))
  outcomes <- .mp_run_downloads(docs, dir, wayback = wayback, sleep = sleep, timeout = timeout, verbose = verbose)
  manifest <- .mp_manifest_add(.mp_read_manifest(dir), docs)
  .mp_write_manifest(.mp_manifest_update(manifest, outcomes), dir)
  .mp_as_download_result(docs, outcomes)
}

#' Download many documents in resumable batches
#'
#' Builds a corpus in `dir` over several calls. The first call records which
#' documents to download in a manifest; each call downloads the next
#' `batch_size` of them, so an interrupted run simply continues where it
#' stopped. Use [download_status()] to see progress.
#'
#' @param x The documents to download: document IDs or a data frame with a
#'   `doc_id` column (such as a filtered [search_documents()] result). With
#'   `NULL`, continue the documents already listed in `dir`'s manifest, or,
#'   if there is none yet, take every catalogued document with a public file
#'   from `providers`.
#' @param dir Folder for the downloaded files and the manifest.
#' @param batch_size How many documents to attempt in this call.
#' @param providers Used when `x` is `NULL` and the manifest is new: which
#'   providers' documents to include.
#' @param retry_failed Also retry documents whose earlier attempts failed.
#' @inheritParams download_documents
#' @returns Invisibly, the [download_status()] summary after this batch.
#' @examples
#' \donttest{
#' old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
#' update_catalogue("NDUC", max_records = 50)
#' if (isTRUE(catalogue_info("NDUC")$cached)) {
#'   corpus <- file.path(tempdir(), "corpus")
#'   theses <- search_documents(providers = "NDUC", doc_type = "thesis", has_file = TRUE)
#'   if (nrow(theses) > 0) {
#'     bulk_download(utils::head(theses, 4), dir = corpus, batch_size = 2)
#'     bulk_download(dir = corpus, batch_size = 2)  # continues where it stopped
#'     download_status(corpus)
#'   }
#' }
#' options(old)
#' }
#' @export
bulk_download <- function(x = NULL, dir, batch_size = 100L, providers = "all", retry_failed = FALSE,
                          wayback = FALSE, sleep = 1, timeout = 120, verbose = interactive()) {
  dir <- .mp_check_dir(dir)
  batch_size <- suppressWarnings(as.integer(batch_size))
  if (length(batch_size) != 1L || is.na(batch_size) || batch_size < 1L) {
    stop("batch_size must be a positive whole number.", call. = FALSE)
  }
  .mp_check_web_packages()
  manifest <- .mp_read_manifest(dir)

  if (!is.null(x)) {
    manifest <- .mp_manifest_add(manifest, .mp_lookup_documents(.mp_doc_ids_from(x)))
  } else if (!nrow(manifest)) {
    ids <- .mp_resolve_providers(providers)
    .mp_ensure_catalogue(ids)
    all_docs <- .mp_read_catalogue(ids)
    manifest <- .mp_manifest_add(manifest, all_docs[all_docs$has_file %in% TRUE, , drop = FALSE])
  }
  if (!nrow(manifest)) stop("Nothing to download.", call. = FALSE)

  todo_status <- c("pending", if (isTRUE(retry_failed)) "failed")
  todo <- manifest$doc_id[manifest$status %in% todo_status]
  batch <- utils::head(todo, batch_size)
  if (length(batch)) {
    docs <- .mp_lookup_documents(batch)
    outcomes <- .mp_run_downloads(docs, dir, wayback = wayback, sleep = sleep, timeout = timeout, verbose = verbose)
    manifest <- .mp_manifest_update(manifest, outcomes)
  }
  .mp_write_manifest(manifest, dir)

  remaining <- sum(manifest$status %in% todo_status)
  message(
    "Batch done: ", length(batch), " attempted. ",
    format(sum(manifest$status == "downloaded"), big.mark = ","), " of ",
    format(nrow(manifest), big.mark = ","), " documents downloaded; ",
    format(remaining, big.mark = ","), " still to do",
    if (remaining) ". Run bulk_download() again with the same dir to continue." else "."
  )
  invisible(download_status(dir, quiet = TRUE))
}

#' Check the progress of downloads in a folder
#'
#' @param dir Folder used with [download_documents()] or [bulk_download()].
#' @param quiet Suppress the one-line summary message.
#' @returns A tibble with one row per provider: `documents`, `downloaded`,
#'   `failed`, `no_file`, `pending` and `size_mb`.
#' @examples
#' \donttest{
#' # See bulk_download() for a complete example.
#' corpus <- file.path(tempdir(), "corpus")
#' if (file.exists(file.path(corpus, "militaRy_manifest.csv"))) download_status(corpus)
#' }
#' @export
download_status <- function(dir, quiet = FALSE) {
  dir <- .mp_check_dir(dir)
  m <- .mp_read_manifest(dir)
  if (!nrow(m)) stop("No download manifest in ", dir, ". Use download_documents() or bulk_download().", call. = FALSE)
  rows <- lapply(unique(m$provider), function(p) {
    x <- m[m$provider == p, , drop = FALSE]
    data.frame(
      provider = p,
      documents = nrow(x),
      downloaded = sum(x$status == "downloaded"),
      failed = sum(x$status == "failed"),
      no_file = sum(x$status == "no_file"),
      pending = sum(x$status == "pending"),
      size_mb = round(sum(x$bytes, na.rm = TRUE) / 1e6, 1),
      stringsAsFactors = FALSE
    )
  })
  out <- tibble::as_tibble(do.call(rbind, rows))
  if (!isTRUE(quiet)) {
    message(
      format(sum(out$downloaded), big.mark = ","), " of ", format(sum(out$documents), big.mark = ","),
      " documents downloaded (", sum(out$size_mb), " MB); ", sum(out$failed), " failed, ",
      sum(out$pending), " pending, ", sum(out$no_file), " without a public file."
    )
  }
  out
}
