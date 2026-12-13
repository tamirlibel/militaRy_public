\name{aul-primo}
\alias{aul-primo}
\alias{mp_aul_collection_tree_url}
\alias{mp_aul_collection_discovery_url}
\alias{mp_aul_collection_branch}
\alias{mp_aul_record_search_url}
\alias{mp_aul_alma_delivery_url}
\alias{mp_aul_thumbnail_delivery_url}
\alias{mp_aul_raw_cache_index}
\alias{mp_configure_aul_cache}
\alias{mp_count_aul_collection_items}
\alias{mp_fetch_aul_collection_tree}
\alias{mp_fetch_aul_collection_items}
\alias{mp_fetch_aul_collection_items_partitioned}
\alias{mp_fetch_aul_pnxs_page}
\alias{mp_fetch_aul_record_detail}
\alias{mp_flatten_aul_record_delivery}
\alias{mp_flatten_aul_delivery_links}
\alias{mp_flatten_aul_pnxs_docs}
\alias{mp_flatten_aul_pnxs_facets}
\alias{mp_flatten_aul_collections}
\alias{mp_inventory_aul_pnxs_fields}
\alias{mp_map_aul_collection_page}
\alias{mp_map_aul_collection_branch_items}
\alias{mp_merge_aul_normalized_metadata}
\alias{mp_normalize_aul_metadata}
\alias{mp_audit_aul_metadata}
\alias{mp_plan_aul_date_partitions}
\alias{mp_plan_aul_title_prefix_partitions}
\alias{mp_aul_pnxs_url}
\alias{mp_parse_aul_collection_discovery_url}
\alias{mp_read_aul_collection_map}
\alias{mp_read_aul_collection_page_map}
\alias{mp_read_aul_branch_item_map}
\alias{mp_probe_aul_delivery}
\alias{mp_sample_aul_records}
\alias{mp_stratify_aul_record_sample}
\alias{mp_aul_record_discovery_url}
\alias{mp_write_aul_collection_map}
\alias{mp_write_aul_collection_page_map}
\alias{mp_write_aul_branch_item_map}
\alias{mp_write_aul_metadata_audit}
\title{Air University Library Primo metadata helpers}
\description{
Functions for mapping Air University Library Primo collections, harvesting PNXS
metadata, preserving raw JSON, resolving record-detail and delivery metadata,
normalizing records, and producing local audits.
}
\usage{
mp_configure_aul_cache(cache_dir, use_cache = TRUE, refresh = FALSE)

mp_fetch_aul_record_detail(record_id = NULL, mms_id = NULL,
  base_url = .mp_aul_default_base_url(), vid = .mp_aul_default_vid(),
  inst = .mp_aul_default_inst(), lang = "en", scope = "browse_search",
  tab = "default_tab", timeout = 120,
  cache_dir = getOption("militaRy.aul_cache_dir"),
  use_cache = getOption("militaRy.aul_use_cache", !is.null(cache_dir)),
  refresh = getOption("militaRy.aul_refresh_cache", FALSE))

mp_normalize_aul_metadata(items, delivery = NULL, deduplicate = TRUE)

mp_audit_aul_metadata(mapping, delivery = NULL, sample_per_type = 2L)

mp_stratify_aul_record_sample(items, n_per_stratum = 1L,
  max_records = 120L, digital_first = TRUE)
}
\arguments{
  \item{cache_dir}{Directory used to preserve exact raw JSON responses.}
  \item{use_cache}{Whether an existing response may be reused.}
  \item{refresh}{Whether matching cached responses should be replaced.}
  \item{record_id}{A Primo record identifier such as an identifier beginning with \code{alma}.}
  \item{mms_id}{An Alma bibliographic MMS identifier.}
  \item{base_url}{Base URL of the AUL Primo service.}
  \item{vid}{Primo view identifier.}
  \item{inst}{Primo institution identifier.}
  \item{lang}{Primo response language.}
  \item{scope}{Primo search scope.}
  \item{tab}{Primo search tab.}
  \item{timeout}{Request timeout in seconds.}
  \item{items}{A data frame of flattened AUL PNXS item rows.}
  \item{delivery}{Optional flattened delivery-detail rows.}
  \item{deduplicate}{Whether repeated PNXS and partition rows are collapsed by record identifier.}
  \item{mapping}{An AUL branch mapping or item data frame.}
  \item{sample_per_type}{Number of audit examples selected per resource type.}
  \item{n_per_stratum}{Number of records selected for each collection, decade, and resource-type stratum.}
  \item{max_records}{Maximum number of records returned by a sampler.}
  \item{digital_first}{Whether records with a Primo digital claim sort first within a stratum.}
}
\details{
Collection harvests use the public Primo PNXS and collection endpoints. Large
result sets are divided by creation-date ranges and, where a single year still
exceeds Primo's result-window limit, title prefixes. Raw caching is opt-in at the
function level and enabled by the included AUL scripts.

The Primo digital flag is retained as a claim, not interpreted as proof of a
downloadable document. Delivery helpers distinguish physical holdings,
electronic services, thumbnail enrichment, Alma Viewer candidates, and observed
access outcomes.
}
\value{
URL builders return character strings. Fetchers return parsed lists or mapping
objects. Flatteners, normalizers, samplers, cache inventories, and probes return
data frames. Writers return lists containing generated artefact paths.
}
\seealso{\code{mp_prepare_aul_v1()}, \code{mp_write_aul_v1()}}
\keyword{internal}
