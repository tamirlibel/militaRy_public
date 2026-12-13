#' Marine Corps University collections
#'
#' `militaRy` treats Marine Corps University (MCU/USMCU) data as two related
#' surfaces: Primo records with normal Ex Libris delivery services, and
#' source-only inventory records from MCU LibGuides PDFs. Source-only records
#' are valid package metadata records even when no direct PDF URL is known.
#'
#' @section Collection aliases:
#' - `usmcu_v1` and `usmcu_student_papers`: the latest package-normalised MCU
#'   Primo export. These records use `provider_id == "usmcu_primo"` and Alma
#'   MMS identifiers.
#' - `usmcu_four_school_collections` and
#'   `usmcu_four_school_collections_v1`: the audited CSC, SAW, MCWAR, and IRP
#'   Primo collection branches.
#' - `usmcu_broader_sources`, `usmcu_all_sources`,
#'   `usmcu_metadata_superset`, and `usmcu_student_papers_superset`: the
#'   broader MCU metadata layer. This includes the Primo rows plus source-only
#'   LibGuides inventory rows using `provider_id == "usmcu_non_primo"`.
#'
#' @section Identity rules:
#' Primo records use the package-wide Ex Libris identity rule:
#' `mil_usmcu_primo_alma_mms_id_*`. Source-only records use deterministic
#' metadata fingerprints: `mil_usmcu_non_primo_metadata_fingerprint_*`. These
#' IDs are stable package record IDs; they do not require a Primo match.
#'
#' @section PDF and manifest status rules:
#' Metadata inclusion and PDF downloadability are intentionally separate.
#' The important MCU statuses are:
#' - `verified_local_pdf`: a local PDF is present and recorded in the shared
#'   file manifest.
#' - `metadata_only_pdf_claim_no_direct_url`: the source inventory claims or
#'   implies a PDF, but the harvested metadata contains no direct PDF URL,
#'   `content_id`, `ld.php` link, or PDF filename. These rows are complete as
#'   metadata and should not be treated as matching failures.
#' - `metadata_only_no_pdf_note`: the source inventory explicitly notes that no
#'   PDF is available.
#' - `no_digital_service` / `no_verified_pdf_candidate`: Primo or delivery
#'   resolution did not produce a verified downloadable file.
#'
#' @examples
#' \dontrun{
#' usmcu <- mp_read_collection(
#'   "usmcu_broader_sources",
#'   export_dir = "_militaRy_exports/usmcu_student_papers"
#' )
#'
#' table(usmcu$provider_id)
#'
#' source_only <- usmcu[
#'   usmcu$provider_id == "usmcu_non_primo" &
#'     usmcu$delivery_access_status == "inventory_pdf_claim",
#' ]
#'
#' # These rows are valid metadata. Only attempt downloads for records with
#' # verified delivery/PDF URLs or existing local files in the manifests.
#' nrow(source_only)
#' }
#'
#' @keywords internal
#' @name usmcu-collections
#' @aliases mp_audit_usmcu_v1 mp_build_usmcu_non_primo_crosswalk
#' @aliases mp_download_usmcu mp_get_usmcu_student_paper_collection
#' @aliases mp_get_usmcu_student_paper_collections
#' @aliases mp_make_usmcu_non_primo_id mp_prepare_usmcu_pdf_candidates
#' @aliases mp_prepare_usmcu_v1 mp_read_usmcu_four_school_collections_v1
#' @aliases mp_read_usmcu_metadata_superset mp_read_usmcu_v1
#' @aliases mp_resolve_usmcu_delivery
#' @aliases mp_write_usmcu_four_school_collections_v1 mp_write_usmcu_v1
NULL
