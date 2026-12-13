# Provider adapters.
#
# Each provider is wrapped in one internal adapter with the same four steps:
#
#   harvest(max_records, verbose, since)
#                                  -> provider V1 records (one row per document);
#                                     `since` (a date) asks only for records
#                                     changed since then, where the provider
#                                     supports it (`incremental = TRUE`)
#   normalise(records)             -> documents in the standard schema
#   files(records, dir, ...)       -> candidate file rows for the download queue
#   resolve(url, dest, timeout, validate_pdf)
#                                  -> downloads one file (list(ok, status, size, error))
#
# The adapters only wrap existing harvesting and download code; they add no
# provider logic of their own. Search and download code talks to adapters and
# never to provider functions directly.

.mp_new_adapter <- function(id, harvest, files = .mp_files_direct, resolve = .mp_resolve_direct,
                            incremental = FALSE) {
  structure(
    list(
      id = id,
      harvest = harvest,
      incremental = incremental,
      normalise = function(records) .mp_as_documents(records, provider = id),
      files = files,
      resolve = resolve
    ),
    class = "mp_adapter"
  )
}

.mp_adapter_ids <- function() {
  c("aul_primo", "usmcu_primo", "fhs_diva", "fndu_doria", "fak_esploro", "nduc_nva")
}

.mp_adapter <- function(provider) {
  if (length(provider) != 1L || !provider %in% .mp_adapter_ids()) {
    stop(
      "Unknown provider: ", paste(provider, collapse = ", "),
      ". Available: ", paste(.mp_adapter_ids(), collapse = ", "),
      call. = FALSE
    )
  }
  switch(
    provider,
    aul_primo = .mp_adapter_primo("aul_primo"),
    usmcu_primo = .mp_adapter_primo("usmcu_primo"),
    fhs_diva = .mp_new_adapter("fhs_diva", harvest = .mp_harvest_fhs_diva, incremental = TRUE),
    fndu_doria = .mp_new_adapter(
      "fndu_doria",
      harvest = .mp_harvest_fndu_doria,
      incremental = TRUE,
      files = function(records, ...) {
        .mp_files_direct(records[!.mp_fndu_doria_restricted(records), , drop = FALSE])
      }
    ),
    fak_esploro = .mp_new_adapter("fak_esploro", harvest = .mp_harvest_fak_esploro),
    nduc_nva = .mp_new_adapter(
      "nduc_nva",
      harvest = .mp_harvest_nduc_nva,
      files = function(records, ...) mp_expand_nduc_nva_file_candidates(records),
      resolve = function(url, dest, timeout = 120, validate_pdf = TRUE) {
        .mp_download_nduc_nva_filelink(url, dest, timeout = timeout, validate_pdf = validate_pdf)
      }
    )
  )
}

# ---- harvest steps ---------------------------------------------------------------

.mp_head_records <- function(records, max_records) {
  if (is.finite(max_records) && nrow(records) > max_records) {
    records <- records[seq_len(max_records), , drop = FALSE]
  }
  rownames(records) <- NULL
  records
}

# OAI and REST mappers fetch 100 records per page.
.mp_pages_for <- function(max_records, page_size = 100) {
  if (is.finite(max_records)) max(1, ceiling(max_records / page_size)) else Inf
}

.mp_harvest_fhs_diva <- function(max_records = Inf, verbose = FALSE, since = NULL) {
  res <- mp_map_fhs_diva_officer_programmes(
    export_dir = tempfile("militaRy_fhs_"),
    max_pages = .mp_pages_for(max_records),
    write = FALSE,
    verbose = verbose,
    from = since
  )
  .mp_head_records(res$records, max_records)
}

.mp_harvest_fndu_doria <- function(max_records = Inf, verbose = FALSE, since = NULL) {
  res <- mp_map_fndu_doria_theses(
    export_dir = tempfile("militaRy_fndu_"),
    max_pages = .mp_pages_for(max_records),
    write = FALSE,
    verbose = verbose,
    from = since
  )
  # Public theses first, so a limited harvest is not all restricted records.
  records <- res$records[order(.mp_fndu_doria_restricted(res$records)), , drop = FALSE]
  .mp_head_records(records, max_records)
}

.mp_harvest_fak_esploro <- function(max_records = Inf, verbose = FALSE, since = NULL) {
  res <- mp_map_fak_esploro(
    export_dir = tempfile("militaRy_fak_"),
    max_records = max_records,
    write = FALSE,
    verbose = verbose
  )
  .mp_head_records(res$records, max_records)
}

# NVA lists every output of the college; only degree theses and reports are
# documents in the package's sense (media interviews, lectures etc. are not).
.mp_nduc_nva_document_collections <- c("theses", "reports")

.mp_harvest_nduc_nva <- function(max_records = Inf, verbose = FALSE, since = NULL) {
  res <- mp_map_nduc_nva(
    export_dir = tempfile("militaRy_nduc_"),
    collection = .mp_nduc_nva_document_collections,
    max_records = max_records,
    page_size = if (is.finite(max_records)) as.integer(min(100, max(1, max_records))) else 100L,
    write = FALSE,
    verbose = verbose
  )
  .mp_head_records(res$records, max_records)
}

.mp_adapter_primo <- function(provider) {
  .mp_new_adapter(
    provider,
    # Every item-bearing collection under the provider's research root
    # ("Air University Research", "MCU Student Papers"). The rest of each
    # library's tree (videos, official publications, oral histories,
    # newspapers...) is not PME research output. A limited harvest (finite
    # max_records) maps only as many collections as it needs.
    harvest = function(max_records = Inf, verbose = FALSE, since = NULL) {
      tree <- mp_fetch_primo_collection_tree(provider = provider, use_cache = FALSE)
      collections <- mp_flatten_primo_collections(tree, provider = provider)
      collections <- .mp_primo_subtree(collections, .mp_primo_config(provider)$root_collection_id)
      limited <- is.finite(max_records)
      if (limited) {
        bearing <- collections[collections$has_items %in% TRUE, , drop = FALSE]
        collections <- bearing[seq_len(min(nrow(bearing), max(1, ceiling(max_records / 50)))), , drop = FALSE]
      }
      mapping <- mp_map_primo_all_collection_items(
        provider = provider,
        collection_map = collections,
        item_bearing_only = TRUE,
        page_size = if (limited) as.integer(min(50, max(1, max_records))) else 50L,
        max_pages = if (limited) 1 else Inf,
        partitioned = !limited,
        use_cache = FALSE,
        continue_on_error = TRUE,
        verbose = verbose,
        progress = FALSE
      )
      .mp_head_records(mp_prepare_primo_v1(mapping, provider = provider), max_records)
    },
    # Primo records need their delivery links resolved before any file URL is
    # known. Resolutions are cached under `dir` so reruns only fetch new ones.
    files = function(records, dir, timeout = 30, sleep = 1, dry_run = FALSE, verbose = FALSE, ...) {
      resolution <- mp_resolve_primo_delivery(
        records,
        provider = provider,
        cache_dir = file.path(dir, "_resolution"),
        batch_size = nrow(records),
        timeout = timeout,
        sleep = sleep,
        dry_run = dry_run,
        resume = TRUE,
        verbose = verbose
      )
      links <- if (isTRUE(resolution$dry_run)) resolution$previous else resolution$checkpoint
      mp_prepare_primo_pdf_candidates(records, provider = provider, resolved_links = links)
    }
  )
}

# The root collection and all of its descendants.
.mp_primo_subtree <- function(collections, root_id) {
  if (!root_id %in% collections$collection_id) {
    stop("Primo root collection ", root_id, " is not in the collection tree.", call. = FALSE)
  }
  keep <- root_id
  repeat {
    children <- collections$collection_id[collections$parent_collection_id %in% keep & !collections$collection_id %in% keep]
    if (!length(children)) break
    keep <- c(keep, children)
  }
  collections[collections$collection_id %in% keep, , drop = FALSE]
}

# ---- default file and resolve steps -----------------------------------------------

# Providers whose V1 records already carry a direct file URL.
.mp_files_direct <- function(records, ...) {
  if (!"url_fulltext" %in% names(records)) return(records[0, , drop = FALSE])
  keep <- !is.na(records$url_fulltext) & nzchar(records$url_fulltext)
  records[keep, , drop = FALSE]
}

.mp_resolve_direct <- function(url, dest, timeout = 120, validate_pdf = TRUE) {
  .mp_download_file(url, dest, timeout = timeout, validate_pdf = validate_pdf)
}

# ---- the single download engine ---------------------------------------------------

# Download files for V1 records of one provider into `dir`, resumably. All
# providers go through the same queue, checkpoint and log; adapters only
# supply the candidate files and the per-file download step.
.mp_download_documents <- function(records,
                                   provider,
                                   dir,
                                   batch_size = 25L,
                                   sleep = 1,
                                   timeout = 120,
                                   wayback = FALSE,
                                   dry_run = FALSE,
                                   allow_non_pdf = FALSE,
                                   verbose = TRUE) {
  if (missing(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) {
    stop("dir must be a single directory path.", call. = FALSE)
  }
  adapter <- .mp_adapter(provider)
  # Files land in <dir>/<provider>/; the queue adds the provider folder itself.
  provider_dir <- file.path(dir, provider)
  candidates <- adapter$files(
    records, dir = provider_dir, timeout = min(timeout, 30), sleep = sleep,
    dry_run = dry_run, verbose = verbose
  )
  queue <- mp_build_pdf_queue(candidates, provider = provider, cache_dir = dir)
  res <- mp_download_pdfs(
    candidates,
    provider = provider,
    cache_dir = dir,
    queue = queue,
    batch_size = batch_size,
    sleep = sleep,
    timeout = timeout,
    use_wayback = wayback,
    dry_run = dry_run,
    log_dir = provider_dir,
    verbose = verbose,
    downloader = function(url, dest, timeout) {
      adapter$resolve(url, dest, timeout = timeout, validate_pdf = !isTRUE(allow_non_pdf))
    },
    allow_non_pdf = allow_non_pdf
  )
  # Queue and result rows are per file. Some providers give files their own
  # IDs (Primo: one per Alma file), so add the document each file belongs to.
  # [[ ]] not $: a dry-run result has no "queue", and $ would partially
  # match "queue_summary".
  doc_of <- .mp_file_document_map(candidates)
  for (part in c("queue", "selected_queue", "results")) {
    d <- res[[part, exact = TRUE]]
    if (is.data.frame(d) && nrow(d)) {
      d$doc_id <- unname(doc_of[d$military_id])
      res[[part]] <- d
    }
  }
  res
}

# Named vector: file-row military_id -> document ID.
.mp_file_document_map <- function(candidates) {
  if (!is.data.frame(candidates) || !nrow(candidates)) return(character())
  file_id <- as.character(candidates$military_id)
  parent <- if ("parent_military_id" %in% names(candidates)) as.character(candidates$parent_military_id) else rep(NA_character_, length(file_id))
  doc <- ifelse(is.na(parent) | !nzchar(parent), file_id, parent)
  stats::setNames(doc, file_id)
}
