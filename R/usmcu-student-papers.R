# Marine Corps University student-paper collection aliases.

mp_get_usmcu_student_paper_collections <- function() {
  data.frame(
    collection_alias = c(
      "usmcu_student_papers",
      "usmcu_four_school_collections",
      "usmcu_csc",
      "usmcu_saw",
      "usmcu_mcwar",
      "usmcu_irp"
    ),
    provider_id = rep("usmcu_primo", 6L),
    collection_id = c(
      "8146690000005241",
      paste(
        c(
          "8145490000005241",
          "8145489990005241",
          "8147040000005241",
          "8179819550005241"
        ),
        collapse = "; "
      ),
      "8145490000005241",
      "8145489990005241",
      "8147040000005241",
      "8179819550005241"
    ),
    collection_title = c(
      "MCU Student Papers",
      "USMCU four school student-paper collections",
      "Command and Staff College Student Papers",
      "School of Advanced Warfighting Student Papers",
      "Marine Corps War College Student Papers",
      "Individual Research Papers Collection"
    ),
    source_type = c(
      "primo_root_collection",
      "primo_collection_group",
      rep("primo_collection", 4L)
    ),
    year_span = c(
      "1935-2025",
      "1935-2025",
      "2001-2025",
      "2001-2023",
      "1991-2014",
      "1935-1989"
    ),
    notes = c(
      "Root Primo collection for Marine Corps University student papers.",
      "Curated recursive harvest of CSC, SAW, MCWAR, and IRP collection branches and their item-bearing subcollections.",
      "Master of Military Studies theses from Command and Staff College.",
      "Master of Operational Studies theses from the School of Advanced Warfighting.",
      "Research papers from the Marine Corps War College.",
      "Staff studies, monographs, theses, and other research products from Marine Corps Schools."
    ),
    stringsAsFactors = FALSE
  )
}

mp_get_usmcu_student_paper_collection <- function(alias = "usmcu_student_papers") {
  aliases <- mp_get_usmcu_student_paper_collections()
  alias <- .mp_match_arg(alias, aliases$collection_alias, "alias")
  out <- aliases[aliases$collection_alias == alias, , drop = FALSE]
  rownames(out) <- NULL
  out
}

mp_make_usmcu_non_primo_id <- function(title,
                                       creator = NULL,
                                       year = NULL,
                                       source = NULL) {
  lengths <- vapply(
    list(title, creator, year, source),
    function(x) if (is.null(x)) 0L else length(x),
    integer(1L)
  )
  n <- max(lengths)
  title <- .mp_recycle_id_arg(title, "title", n)
  creator <- .mp_recycle_id_arg(creator, "creator", n)
  year <- .mp_recycle_id_arg(year, "year", n)
  source <- .mp_recycle_id_arg(source, "source", n)
  fingerprint <- paste("usmcu_non_primo", title, creator, year, source, sep = "|")
  hash <- .mp_usmcu_hash_text(fingerprint)
  paste("mil_usmcu_non_primo_metadata_fingerprint", hash, sep = "_")
}

mp_build_usmcu_non_primo_crosswalk <- function(records) {
  if (!is.data.frame(records)) {
    stop("records must be a data frame.", call. = FALSE)
  }
  if (!nrow(records)) {
    return(.mp_empty_usmcu_non_primo_crosswalk())
  }
  provider_id <- .mp_usmcu_column(records, "provider_id")
  source_type <- .mp_usmcu_column(records, "source_type")
  inventory <- records[
    provider_id %in% c("usmcu_inventory", "usmcu_non_primo") |
      source_type %in% "libguides_inventory",
    ,
    drop = FALSE
  ]
  if (!nrow(inventory)) {
    return(.mp_empty_usmcu_non_primo_crosswalk())
  }

  legacy_id <- .mp_usmcu_column(inventory, "military_id")
  provider_record_id <- .mp_usmcu_column(inventory, "provider_record_id")
  title <- .mp_usmcu_column(inventory, "title")
  creator <- .mp_usmcu_column(inventory, "creator")
  year <- .mp_usmcu_first_present_column(inventory, c("year", "creation_year"))
  source <- .mp_usmcu_first_present_column(
    inventory,
    c("source_record_id", "provider_record_id", "inventory_source", "collection_titles", "source_system", "dataset_id")
  )
  matched_primo <- .mp_usmcu_column(inventory, "matched_primo_military_id")
  match_method <- .mp_usmcu_column(inventory, "match_method")
  matched <- .mp_usmcu_nonempty(matched_primo)

  non_primo_id <- mp_make_usmcu_non_primo_id(
    title = title,
    creator = creator,
    year = year,
    source = source
  )
  canonical_id <- ifelse(matched, matched_primo, non_primo_id)
  canonical_provider <- ifelse(matched, "usmcu_primo", "usmcu_non_primo")
  id_status <- ifelse(matched, "matched_primo", "non_primo_metadata_fingerprint")
  match_method[!matched & !.mp_usmcu_nonempty(match_method)] <- "metadata_fingerprint"

  out <- data.frame(
    legacy_inventory_military_id = legacy_id,
    inventory_provider_record_id = provider_record_id,
    canonical_military_id = canonical_id,
    canonical_provider_id = canonical_provider,
    canonical_id_status = id_status,
    matched_primo_military_id = ifelse(matched, matched_primo, NA_character_),
    non_primo_military_id = non_primo_id,
    match_method = match_method,
    title = title,
    creator = creator,
    year = suppressWarnings(as.integer(year)),
    source = source,
    stringsAsFactors = FALSE
  )
  out <- out[!duplicated(out$legacy_inventory_military_id), , drop = FALSE]
  out[order(out$canonical_id_status, out$year, out$title), , drop = FALSE]
}

.mp_empty_usmcu_non_primo_crosswalk <- function() {
  data.frame(
    legacy_inventory_military_id = character(),
    inventory_provider_record_id = character(),
    canonical_military_id = character(),
    canonical_provider_id = character(),
    canonical_id_status = character(),
    matched_primo_military_id = character(),
    non_primo_military_id = character(),
    match_method = character(),
    title = character(),
    creator = character(),
    year = integer(),
    source = character(),
    stringsAsFactors = FALSE
  )
}

.mp_usmcu_column <- function(records, name, default = NA_character_) {
  if (!name %in% names(records)) return(rep(default, nrow(records)))
  as.character(records[[name]])
}

.mp_usmcu_first_present_column <- function(records, names) {
  out <- rep(NA_character_, nrow(records))
  for (name in names) {
    if (!name %in% names(records)) next
    value <- as.character(records[[name]])
    use <- !.mp_usmcu_nonempty(out) & .mp_usmcu_nonempty(value)
    out[use] <- value[use]
  }
  out
}

.mp_usmcu_nonempty <- function(x) {
  !is.na(x) & nzchar(trimws(as.character(x)))
}

.mp_usmcu_hash_text <- function(x, n = 12L) {
  x <- as.character(x)
  if (requireNamespace("digest", quietly = TRUE)) {
    return(substr(vapply(
      x,
      function(one) digest::digest(one, algo = "md5", serialize = TRUE),
      character(1L),
      USE.NAMES = FALSE
    ), 1L, n))
  }
  vapply(x, .mp_hash_id_text, character(1L), n = n, USE.NAMES = FALSE)
}
