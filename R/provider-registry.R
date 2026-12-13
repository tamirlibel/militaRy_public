# Generic provider and registry helpers.

.mp_default_export_dir <- function() {
  Sys.getenv(
    "MILITARY_EXPORT_DIR",
    unset = .mp_user_path("data", "exports")
  )
}

.mp_match_arg <- function(x, choices, arg = deparse(substitute(x))) {
  if (length(x) != 1L || is.na(x) || !x %in% choices) {
    stop(arg, " must be one of: ", paste(choices, collapse = ", "), call. = FALSE)
  }
  x
}

mp_get_provider_registry <- function() {
  data.frame(
    provider_id = c("aul_primo", "usmcu_primo", "usmcu_non_primo", "fhs_diva", "fndu_doria", "fak_esploro", "nduc_nva"),
    provider_name = c(
      "Air University Library Primo",
      "Marine Corps University Primo",
      "Marine Corps University non-Primo sources",
      "Swedish Defence University DiVA",
      "Finnish National Defence University Doria",
      "Royal Danish Defence College Esploro",
      "Norwegian Defence University College NVA"
    ),
    native_id_type = c("alma_mms_id", "alma_mms_id", "metadata_fingerprint", "diva2", "handle", "mms", "publication"),
    native_id_example = c(
      "991439853406836", "991003735899105241",
      "mil_usmcu_non_primo_metadata_fingerprint_7f9a2d4c0b11",
      "1771267",
      "10024/74181",
      "992023681703741",
      "019929a588e4-5e13beda-3fb0-45f7-b724-37c6cef3b24f"
    ),
    supports_metadata = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
    supports_pdf = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
    curated_collections = c("air_university_research", "student_papers", "student_papers_broader_sources", "officer_programme_theses", "officer_theses", "college_outputs", "college_outputs"),
    notes = c(
      "AUL Primo uses canonical Alma MMS publication IDs and Alma file IDs; mp_download_aul() integrates resolution, queueing, and validated PDF retrieval.",
      "USMCU Primo uses canonical Alma MMS publication IDs and Alma file IDs; mp_download_usmcu() reuses the shared Primo/Alma resolver, queue, and validated PDF retrieval workflow.",
      "USMCU non-Primo source records preserve metadata from LibGuides inventories and other source-first maps with deterministic package fingerprints; PDFs are downloaded only when a direct source URL is later verified.",
      "FHS DiVA officer-programme theses use DiVA record identifiers and direct fulltext URLs exposed in OAI MODS metadata.",
      "FNDU Doria theses use Doria handles and direct bitstream URLs exposed through the Doria OAI-PMH kk metadata format.",
      "FAK Esploro records use public Esploro MMS IDs and PDF filePid delivery URLs exposed by the Esploro research portal.",
      "NDUC NVA records use stable NVA publication IDs and public file identifiers; signed file URLs are resolved only at download time."
    ),
    stringsAsFactors = FALSE
  )
}

mp_available_providers <- function() {
  mp_get_provider_registry()$provider_id
}

mp_read_collection <- function(collection,
                               export_dir = .mp_default_export_dir(),
                               format = c("rds", "csv")) {
  collection <- .mp_match_arg(
    collection,
    c(
      "aul_primo_collection_map", "aul_v1",
      "aul_primo_all", "aul_primo_all_v1",
      "usmcu_v1", "usmcu_student_papers", "usmcu_metadata_superset",
      "usmcu_student_papers_superset", "usmcu_four_school_collections",
      "usmcu_four_school_collections_v1", "usmcu_broader_sources",
      "usmcu_all_sources", "fhs_diva_officer_programmes",
      "fhs_diva_officer_programmes_v1", "fndu_doria_theses",
      "fndu_doria_theses_v1", "fak_esploro", "fak_esploro_v1",
      "nduc_nva", "nduc_nva_v1"
    ),
    "collection"
  )
  format <- match.arg(format)

  if (identical(collection, "aul_primo_collection_map")) {
    return(mp_read_aul_collection_map(export_dir = export_dir, format = format))
  }
  if (identical(collection, "aul_v1")) {
    return(mp_read_aul_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("aul_primo_all", "aul_primo_all_v1")) {
    return(mp_read_primo_v1(
      provider = "aul_primo",
      export_dir = export_dir,
      format = format,
      stem = "aul_primo_all_v1"
    ))
  }
  if (collection %in% c("usmcu_v1", "usmcu_student_papers")) {
    return(mp_read_usmcu_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("usmcu_metadata_superset", "usmcu_student_papers_superset")) {
    return(mp_read_usmcu_metadata_superset(export_dir = export_dir, format = format))
  }
  if (collection %in% c("usmcu_broader_sources", "usmcu_all_sources")) {
    return(mp_read_usmcu_metadata_superset(export_dir = export_dir, format = format))
  }
  if (collection %in% c("usmcu_four_school_collections", "usmcu_four_school_collections_v1")) {
    return(mp_read_usmcu_four_school_collections_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("fhs_diva_officer_programmes", "fhs_diva_officer_programmes_v1")) {
    return(mp_read_fhs_diva_officer_programmes_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("fndu_doria_theses", "fndu_doria_theses_v1")) {
    return(mp_read_fndu_doria_theses_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("fak_esploro", "fak_esploro_v1")) {
    return(mp_read_fak_esploro_v1(export_dir = export_dir, format = format))
  }
  if (collection %in% c("nduc_nva", "nduc_nva_v1")) {
    return(mp_read_nduc_nva_v1(export_dir = export_dir, format = format))
  }

  stop("Unsupported collection: ", collection, call. = FALSE)
}
