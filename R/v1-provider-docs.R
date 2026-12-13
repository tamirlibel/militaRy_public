#' V1 provider scope
#'
#' `militaRy` V1 provides a structured, local-first way to automate collection
#' of research output from Professional Military Education (PME) organisations
#' and related military education repositories. It supports local mapping,
#' filtering, manifesting, and downloading, but does not ship downloaded
#' metadata exports, PDFs, caches, SQLite databases, logs, state files, or local
#' manifests.
#'
#' @section Included providers:
#' - `aul_primo`: Air University Library Primo/Alma metadata and delivery
#'   workflows.
#' - `usmcu_primo` and `usmcu_non_primo`: Marine Corps University Primo records
#'   plus source-inventory metadata.
#' - `fhs_diva`: Swedish Defence University DiVA officer-programme theses.
#' - `fndu_doria`: Finnish National Defence University Doria theses.
#' - `fak_esploro`: Royal Danish Defence College Esploro outputs.
#' - `nduc_nva`: Norwegian Defence University College NVA outputs.
#'
#' @section Local-first rule:
#' The package includes provider definitions, collection IDs, query rules, and
#' deterministic ID rules. Users recreate metadata and files on their own
#' machine by calling package functions.
#'
#' @section Shared manifests:
#' Local runs can update:
#' - `militaRy_file_manifest.csv`: one row per verified local file.
#' - `militaRy_record_manifest.csv`: one row per metadata record, including
#'   metadata-only records without public files.
#' - `militaRy_download_overview.csv`: repository-level download coverage.
#'
#' @section Provider quick reference:
#' - AUL uses `aul_v1` artefacts, Alma MMS IDs for records, and Alma file IDs
#'   for files.
#' - USMCU uses `usmcu_v1`, `usmcu_four_school_collections`, and
#'   `usmcu_broader_sources`; Primo rows use Alma MMS IDs, while source-only
#'   rows use metadata fingerprints.
#' - FHS uses `fhs_diva_officer_programmes` and DiVA record identifiers.
#' - FNDU uses `fndu_doria_theses` and Doria handles.
#' - FAK uses `fak_esploro` and Esploro record identifiers.
#' - NDUC uses `nduc_nva` and NVA publication/file identifiers.
#'
#' @usage
#' mp_get_provider_registry()
#' mp_available_providers()
#' mp_read_collection(
#'   collection,
#'   export_dir = .mp_default_export_dir(),
#'   format = c("rds", "csv")
#' )
#' @param collection A supported collection alias.
#' @param export_dir Directory containing mapper-produced local artefacts.
#' @param format Prefer the latest RDS or CSV artefact.
#' @returns `mp_get_provider_registry()` returns one row per provider;
#'   `mp_available_providers()` returns provider IDs; `mp_read_collection()`
#'   returns the selected local metadata object.
#' @examples
#' providers <- militaRy:::mp_get_provider_registry()
#' militaRy:::mp_available_providers()
#'
#' \dontrun{
#' data_root <- path.expand("~/militaRy-data")
#' records <- mp_read_collection(
#'   "nduc_nva",
#'   export_dir = file.path(data_root, "NDUC", "metadata")
#' )
#' }
#'
#' @keywords internal
#' @name v1-provider-scope
#' @aliases mp_get_provider_registry mp_available_providers
#' @aliases mp_available_primo_providers mp_get_primo_provider_registry
#' @aliases mp_get_primo_provider_config mp_read_collection
NULL

#' Air University Library Primo/Alma workflows
#'
#' AUL support maps Air University Library Primo metadata and resolves Alma
#' delivery services for public files. The package stores stable metadata and
#' delivery information locally; signed delivery URLs are refreshed when needed.
#'
#' @usage
#' mp_map_primo_collection_page(
#'   collection_url, provider = NULL, collection_tree = NULL,
#'   collection_map = NULL, fetch_items = TRUE, page_size = 50,
#'   max_pages = Inf, base_url = NULL, vid = NULL, inst = NULL, lang = NULL,
#'   cache_dir = NULL, use_cache = TRUE, refresh = FALSE, timeout = 120,
#'   sleep = 0
#' )
#' mp_map_primo_collection_branch_items(
#'   collection_url = NULL, collection_page_map = NULL, collection_map = NULL,
#'   collection_id = NULL, provider = "aul_primo", item_bearing_only = TRUE,
#'   page_size = 50, max_pages = 1, base_url = NULL, vid = NULL, inst = NULL,
#'   lang = NULL, cache_dir = NULL, use_cache = TRUE, refresh = FALSE,
#'   timeout = 120, sleep = 0, continue_on_error = TRUE, verbose = FALSE
#' )
#' mp_map_primo_all_collection_items(
#'   provider = "aul_primo", collection_tree = NULL, collection_map = NULL,
#'   item_bearing_only = TRUE, page_size = 50, max_pages = Inf,
#'   partitioned = TRUE, max_results_per_partition = 250, year_min = 0,
#'   year_max = as.integer(format(Sys.Date(), "\%Y")), root_collection_id = NULL,
#'   root_collection_title = NULL, base_url = NULL, vid = NULL, inst = NULL,
#'   lang = NULL, cache_dir = NULL, use_cache = TRUE, refresh = FALSE,
#'   timeout = 120, sleep = 0, continue_on_error = TRUE, verbose = FALSE,
#'   progress = interactive(), fetcher = NULL
#' )
#' @param collection_url Public Primo `collectionDiscovery` URL.
#' @param provider Primo provider ID. It can be inferred from a recognised URL
#'   by the page mapper.
#' @param collection_tree,collection_map Optional already fetched collection
#'   hierarchy objects.
#' @param fetch_items Whether to retrieve item metadata as well as the hierarchy.
#' @param page_size,max_pages Requested page size and maximum pages per
#'   collection. Use one page for an initial test.
#' @param base_url,vid,inst,lang Optional overrides for parsed Primo settings.
#' @param cache_dir Directory for raw response caching.
#' @param use_cache,refresh Reuse cached responses or replace them.
#' @param timeout Request timeout in seconds.
#' @param sleep Seconds between requests.
#' @param collection_page_map Optional result from
#'   `mp_map_primo_collection_page()`.
#' @param collection_id Optional collection ID when no URL is supplied.
#' @param item_bearing_only Skip hierarchy nodes without direct items.
#' @param continue_on_error Continue other collections after one request fails.
#' @param verbose Whether to print progress.
#' @param partitioned Divide large result sets into bounded date/title queries.
#' @param max_results_per_partition Maximum expected rows in one query partition.
#' @param year_min,year_max Year bounds used to plan partitions.
#' @param root_collection_id,root_collection_title Optional hierarchy root.
#' @param progress Whether to display a text progress bar.
#' @param fetcher Optional test or custom fetch function.
#' @returns A mapping list containing collection provenance, item metadata,
#'   facets, page records, and request summaries.
#' @section Main functions:
#' - `mp_fetch_aul_collection_tree()` and `mp_flatten_aul_collections()` map the
#'   Primo collection tree.
#' - `mp_map_aul_collection_page()` and `mp_map_aul_collection_branch_items()`
#'   map collection pages and branch item metadata.
#' - `mp_prepare_aul_v1()`, `mp_write_aul_v1()`, and `mp_read_aul_v1()` provide
#'   the stable AUL V1 metadata contract.
#' - `mp_download_aul()` resolves delivery links, builds queues, and downloads
#'   validated public files.
#'
#' @section Identity rule:
#' AUL records use Alma MMS IDs with IDs of the form
#' `mil_aul_primo_alma_mms_id_*`. File rows use Alma file identifiers and retain
#' their parent publication ID so metadata and files remain matchable.
#'
#' @section Download rule:
#' AUL downloadability comes from resolved Alma delivery contracts, not from a
#' generic Primo digital-content flag alone. Restricted/view-only records remain
#' metadata rows unless a real downloadable file URL is resolved.
#'
#' @keywords internal
#' @name aul-primo-provider
#' @aliases mp_count_primo_collection_items mp_fetch_primo_collection_items
#' @aliases mp_fetch_primo_collection_items_partitioned
#' @aliases mp_fetch_primo_collection_tree mp_fetch_primo_pnxs_page
#' @aliases mp_flatten_primo_collections mp_flatten_primo_pnxs_docs
#' @aliases mp_map_primo_all_collection_items
#' @aliases mp_map_primo_collection_branch_items
#' @aliases mp_map_primo_collection_page
#' @aliases mp_parse_primo_collection_discovery_url
#' @aliases mp_primo_collection_branch mp_primo_collection_discovery_url
#' @aliases mp_primo_collection_tree_url mp_primo_pnxs_url
#' @aliases mp_primo_record_discovery_url
#' @aliases mp_prepare_primo_pdf_candidates mp_prepare_primo_v1
#' @aliases mp_read_primo_branch_item_map mp_read_primo_collection_map
#' @aliases mp_read_primo_v1 mp_resolve_primo_delivery
#' @aliases mp_download_primo mp_write_primo_branch_item_map
#' @aliases mp_write_primo_collection_map mp_write_primo_v1
#' @aliases mp_audit_primo_v1 mp_write_primo_v1_audit
NULL

#' Swedish Defence University DiVA officer-programme workflows
#'
#' FHS/DiVA support maps Swedish Defence University officer-programme thesis
#' metadata and direct fulltext file links. It is designed to support both
#' current programme collections and older HSU markers.
#'
#' @usage
#' mp_get_fhs_diva_officer_programmes(include_hsu = TRUE)
#' mp_map_fhs_diva_officer_programmes(
#'   export_dir = .mp_default_export_dir(),
#'   max_pages = Inf, sleep = 0.25, write = TRUE, verbose = TRUE,
#'   fetcher = NULL, from = NULL
#' )
#' @param export_dir Directory for local metadata artefacts.
#' @param max_pages Maximum OAI-PMH pages to process.
#' @param sleep Seconds between repository requests.
#' @param write Whether to write latest CSV and RDS artefacts.
#' @param verbose Whether to print progress.
#' @param fetcher Optional test or custom fetch function.
#' @param from Only fetch records changed on or after this date (OAI-PMH
#'   selective harvesting); `NULL` for a full harvest.
#' @param include_hsu Whether to include the legacy HSU programme definitions.
#' @returns The registry function returns supported programme definitions. The
#'   mapper returns records, programme summaries, and written artefact paths.
#' @section Main functions:
#' - `mp_get_fhs_diva_officer_programmes()` returns the known officer-programme
#'   registry and matching hints.
#' - `mp_map_fhs_diva_officer_programmes()` maps metadata from the DiVA OAI-PMH
#'   interface.
#' - `mp_prepare_fhs_diva_v1()` normalises raw records into the package V1
#'   metadata contract.
#' - `mp_filter_fhs_diva_officer_programmes()` filters mapped rows by programme
#'   scope.
#' - `mp_read_fhs_diva_officer_programmes_v1()` and
#'   `mp_write_fhs_diva_officer_programmes_v1()` read and write local artefacts.
#'
#' @section Identity rule:
#' FHS records use DiVA record identifiers with package IDs of the form
#' `mil_fhs_diva_diva2_*`.
#'
#' @section Download rule:
#' Public direct fulltext URLs become candidates for `mp_build_pdf_queue()` and
#' `mp_download_pdfs()`. Records without direct public fulltext remain metadata
#' rows and should not be guessed into a queue.
#'
#' @examples
#' \dontrun{
#' programmes <- mp_get_fhs_diva_officer_programmes()
#' sample <- mp_map_fhs_diva_officer_programmes(
#'   export_dir = file.path(path.expand("~/militaRy-data"), "FHS", "metadata"),
#'   max_pages = 1
#' )
#' }
#'
#' @keywords internal
#' @name fhs-diva
#' @aliases mp_get_fhs_diva_officer_programmes
#' @aliases mp_map_fhs_diva_officer_programmes
#' @aliases mp_prepare_fhs_diva_v1
#' @aliases mp_filter_fhs_diva_officer_programmes
#' @aliases mp_read_fhs_diva_officer_programmes_v1
#' @aliases mp_write_fhs_diva_officer_programmes_v1
NULL

#' Finnish National Defence University Doria thesis workflows
#'
#' FNDU/Doria support maps public and restricted thesis metadata from Doria
#' OAI-PMH `kk` metadata.
#'
#' @usage
#' mp_get_fndu_doria_collections(include_restricted = TRUE)
#' mp_map_fndu_doria_theses(
#'   export_dir = .mp_default_export_dir(),
#'   collections = "all", max_pages = Inf, sleep = 0.25, write = TRUE,
#'   verbose = TRUE, fetcher = NULL, from = NULL
#' )
#' @param export_dir Directory for local metadata artefacts.
#' @param collections A collection ID, alias, or `"all"`.
#' @param max_pages Maximum OAI pages to process.
#' @param sleep Seconds between repository requests.
#' @param write Whether to write latest CSV and RDS artefacts.
#' @param verbose Whether to print progress.
#' @param fetcher Optional test or custom fetch function.
#' @param from Only fetch records changed on or after this date (OAI-PMH
#'   selective harvesting); `NULL` for a full harvest.
#' @param include_restricted Whether to include the restricted-thesis collection
#'   in the returned collection registry.
#' @returns The registry function returns supported Doria collections. The
#'   mapper returns normalised records, summaries, and written artefact paths.
#' @section Main functions:
#' - `mp_get_fndu_doria_collections()` returns the public and restricted thesis
#'   set definitions.
#' - `mp_map_fndu_doria_theses()` maps local artefacts from Doria OAI-PMH.
#' - `mp_prepare_fndu_doria_v1()` normalises Doria metadata.
#' - `mp_filter_fndu_doria_theses()` selects public, restricted, or combined
#'   thesis scopes.
#' - `mp_read_fndu_doria_theses_v1()` and
#'   `mp_write_fndu_doria_theses_v1()` read and write local artefacts.
#'
#' @section Identity rule:
#' Doria handles become deterministic package IDs, for example
#' `10024/74181` becomes `mil_fndu_doria_handle_10024_74181`.
#'
#' @section Download rule:
#' Public bitstream URLs are downloadable candidates. Restricted-access rows and
#' rows without a public bitstream remain metadata records in the shared record
#' manifest.
#'
#' @examples
#' \dontrun{
#' collections <- mp_get_fndu_doria_collections()
#' sample <- mp_map_fndu_doria_theses(
#'   export_dir = file.path(path.expand("~/militaRy-data"), "FNDU", "metadata"),
#'   collections = "public",
#'   max_pages = 1
#' )
#' }
#'
#' @keywords internal
#' @name fndu-doria
#' @aliases mp_get_fndu_doria_collections mp_map_fndu_doria_theses
#' @aliases mp_prepare_fndu_doria_v1 mp_filter_fndu_doria_theses
#' @aliases mp_read_fndu_doria_theses_v1 mp_write_fndu_doria_theses_v1
NULL

#' Royal Danish Defence College Esploro workflows
#'
#' FAK/Esploro support maps Royal Danish Defence College outputs, including
#' thesis collections and broader college outputs exposed by the public Esploro
#' research portal.
#'
#' @usage
#' mp_get_fak_esploro_collections()
#' mp_map_fak_esploro(
#'   export_dir = .mp_default_export_dir(),
#'   collection = "all", max_records = Inf, sleep = 0.1, write = TRUE,
#'   verbose = TRUE, fetcher = NULL
#' )
#' @param export_dir Directory for local metadata artefacts.
#' @param collection A collection ID, alias, or `"all"`.
#' @param max_records Maximum records to map.
#' @param sleep Seconds between repository requests.
#' @param write Whether to write latest CSV and RDS artefacts.
#' @param verbose Whether to print progress.
#' @param fetcher Optional test or custom fetch function.
#' @returns The registry function returns supported Esploro scopes. The mapper
#'   returns normalised records, summaries, and written artefact paths.
#' @section Main functions:
#' - `mp_get_fak_esploro_collections()` returns supported collection scopes.
#' - `mp_map_fak_esploro()` maps Esploro search and collection outputs.
#' - `mp_filter_fak_esploro()` filters mapped rows by collection.
#' - `mp_read_fak_esploro_v1()` and `mp_write_fak_esploro_v1()` read and write
#'   local artefacts.
#'
#' @section Identity rule:
#' FAK records use public Esploro identifiers with package IDs of the form
#' `mil_fak_esploro_mms_*` where an MMS-like record ID is available.
#'
#' @section Download rule:
#' Esploro delivery URLs, including non-PDF public files, are retained as file
#' candidates when present. No-digital and restricted rows stay in metadata and
#' in the shared record manifest.
#'
#' @examples
#' \dontrun{
#' collections <- mp_get_fak_esploro_collections()
#' sample <- mp_map_fak_esploro(
#'   export_dir = file.path(path.expand("~/militaRy-data"), "FAK", "metadata"),
#'   collection = "master",
#'   max_records = 25
#' )
#' }
#'
#' @keywords internal
#' @name fak-esploro
#' @aliases mp_get_fak_esploro_collections mp_map_fak_esploro
#' @aliases mp_filter_fak_esploro mp_read_fak_esploro_v1
#' @aliases mp_write_fak_esploro_v1
NULL

#' Norwegian Defence University College NVA workflows
#'
#' NDUC/NVA support maps Norwegian Defence University College outputs from the
#' public NVA API and downloads public files through stable NVA filelink
#' endpoints.
#'
#' @usage
#' mp_get_nduc_nva_units()
#' mp_get_nduc_nva_collections()
#' mp_map_nduc_nva(
#'   export_dir = .mp_default_export_dir(),
#'   collection = "all", max_records = Inf, page_size = 100, sleep = 0.05,
#'   write = TRUE, verbose = TRUE, fetcher = NULL
#' )
#' @param export_dir Directory for local metadata artefacts.
#' @param collection A collection ID, alias, or `"all"`.
#' @param max_records Maximum records to map.
#' @param page_size Number of records requested per API page.
#' @param sleep Seconds between repository requests.
#' @param write Whether to write latest CSV and RDS artefacts.
#' @param verbose Whether to print progress.
#' @param fetcher Optional test or custom fetch function.
#' @returns The registry functions return supported units and collection
#'   scopes. The mapper returns normalised records, summaries, and paths.
#' @section Main functions:
#' - `mp_get_nduc_nva_units()` returns known NDUC subunits, including the service
#'   academies.
#' - `mp_get_nduc_nva_collections()` returns supported collection scopes.
#' - `mp_map_nduc_nva()` maps all NDUC outputs or a selected scope.
#' - `mp_filter_nduc_nva()` filters a mapped NDUC data frame by collection,
#'   publication type, or service-academy unit.
#' - `mp_expand_nduc_nva_file_candidates()` expands one metadata row with
#'   multiple public files into one row per file candidate.
#' - `mp_read_nduc_nva_v1()` and `mp_write_nduc_nva_v1()` read and write local
#'   artefacts.
#'
#' @section Collection scopes:
#' The NDUC provider supports `all`, `theses`, `degree_bachelor`,
#' `degree_master`, `degree_phd`, `reports`, `research_reports`,
#' `working_papers`, `basic_reports`, `service_academies`,
#' `air_force_academy`, `naval_academy`, `military_academy`, and
#' `cyber_academy`.
#'
#' @section Identity rule:
#' Publication records use stable NVA publication identifiers with package IDs
#' of the form `mil_nduc_nva_publication_*`. File rows combine the parent
#' publication ID and NVA public file identifier, so downloaded files can be
#' matched back to their metadata row.
#'
#' @section Download rule:
#' NVA signed S3 URLs are temporary and are not stored as permanent metadata.
#' The package stores stable `/publication/{id}/filelink/{file_id}` endpoints
#' and resolves them at download time.
#'
#' @examples
#' \dontrun{
#' records <- mp_map_nduc_nva(
#'   export_dir = file.path(path.expand("~/militaRy-data"), "NDUC", "metadata"),
#'   collection = "service_academies",
#'   max_records = 25
#' )
#' files <- mp_expand_nduc_nva_file_candidates(records$records)
#' queue <- mp_build_pdf_queue(
#'   files,
#'   provider = "nduc_nva",
#'   cache_dir = file.path(path.expand("~/militaRy-data"), "NDUC", "files")
#' )
#' }
#'
#' @keywords internal
#' @name nduc-nva
#' @aliases mp_get_nduc_nva_units mp_get_nduc_nva_collections
#' @aliases mp_map_nduc_nva mp_filter_nduc_nva
#' @aliases mp_expand_nduc_nva_file_candidates
#' @aliases mp_read_nduc_nva_v1 mp_write_nduc_nva_v1
NULL

#' Local manifests and download management
#'
#' `militaRy` separates metadata coverage from file downloadability. A repository
#' record can be complete as metadata even when it has no public file URL, a
#' restricted file, or no digital claim.
#'
#' @section Main functions:
#' - `mp_build_pdf_queue()` creates a resumable local download queue.
#' - `mp_download_pdfs()` downloads queued public files.
#' - `mp_build_file_manifest()` records verified local files and connects them
#'   to metadata IDs.
#' - `mp_update_file_manifest()` updates the shared local file manifest.
#' - `mp_build_record_manifest()` creates record-level status rows, including
#'   metadata-only rows.
#' - `mp_update_record_manifest()` updates the shared local record manifest.
#'
#' @section Status principle:
#' `verified_local_pdf` and `verified_local_file` mean a file exists locally and
#' is represented in the shared file manifest. Statuses such as
#' `no_digital_claim`, `restricted_access_not_downloaded`, and
#' `downloadable_pdf_not_yet_downloaded` are record-level states, not evidence
#' that metadata mapping failed.
#'
#' @section Metadata-only rule:
#' Every repository should keep metadata rows even when no file can honestly be
#' downloaded. Downloaders should only try rows with a concrete public file URL
#' or provider-specific filelink endpoint.
#'
#' @usage
#' mp_build_pdf_queue(data, provider,
#'   cache_dir = file.path(.mp_default_cache_dir(), provider),
#'   include_attempted = FALSE, include_available = FALSE)
#' mp_summarize_pdf_queue(queue)
#' mp_download_pdfs(data, provider,
#'   cache_dir = file.path(.mp_default_cache_dir(), provider), queue = NULL,
#'   batch_size = 25L, sleep = 2, timeout = 120, use_wayback = FALSE,
#'   try_live = TRUE, dry_run = TRUE, log_dir = cache_dir, verbose = TRUE,
#'   downloader = NULL, wayback_lookup = NULL, stop_status = "failed_http_403",
#'   stop_after_status = Inf, checkpoint_every = 1L, allow_non_pdf = FALSE)
#' mp_build_file_manifest(records, pdf_paths, repository = NULL,
#'   collection_label = NULL, collection_id = NULL, inspect_files = TRUE,
#'   updated_at = Sys.time())
#' mp_update_file_manifest(data, path)
#' mp_build_record_manifest(records, file_manifest = NULL, repository = NULL,
#'   collection_label = NULL, collection_id = NULL, metadata_scope = NULL,
#'   status_overrides = NULL, updated_at = Sys.time())
#' mp_update_record_manifest(data, path)
#' @param data A normalised record data frame or manifest, as required by the
#'   selected function.
#' @param provider Provider ID from `mp_available_providers()`.
#' @param cache_dir Directory under which provider files and queue state live.
#' @param include_attempted,include_available Include records already attempted
#'   or already represented by local files.
#' @param queue Optional queue produced by `mp_build_pdf_queue()`.
#' @param batch_size Maximum candidates attempted in this call.
#' @param sleep Seconds between requests.
#' @param timeout Request timeout in seconds.
#' @param use_wayback,try_live Whether to try archived or current URLs.
#' @param dry_run Prepare and report the plan without downloading.
#' @param log_dir Directory for checkpoints and logs.
#' @param verbose Whether to print progress.
#' @param downloader,wayback_lookup Optional test or custom functions.
#' @param stop_status,stop_after_status Stop after repeated selected statuses.
#' @param checkpoint_every Write progress after this many attempts.
#' @param allow_non_pdf Permit verified public files in other formats.
#' @param records Normalised metadata records with package IDs.
#' @param pdf_paths Paths to local files. The historical name accepts supported
#'   non-PDF files too.
#' @param repository Repository label stored in the manifest.
#' @param collection_label,collection_id Optional collection provenance.
#' @param inspect_files Verify that supplied files exist and inspect their size.
#' @param updated_at Manifest update time.
#' @param path CSV manifest path to create or update.
#' @param file_manifest Optional file manifest used to calculate record status.
#' @param metadata_scope Label identifying the metadata collection represented.
#' @param status_overrides Optional explicit record-status overrides.
#' @returns Queue builders and summaries return data frames. Downloading returns
#'   the queue, summary, selected candidates, and attempt log. Manifest builders
#'   and updaters return the resulting manifest data frame.
#' @examples
#' \dontrun{
#' data_root <- path.expand("~/militaRy-data")
#' local_paths <- list.files(
#'   file.path(data_root, "NDUC", "files"),
#'   recursive = TRUE,
#'   full.names = TRUE
#' )
#' files <- mp_build_file_manifest(
#'   records,
#'   pdf_paths = local_paths,
#'   repository = "NDUC"
#' )
#' mp_update_file_manifest(
#'   files,
#'   file.path(data_root, "manifests", "militaRy_file_manifest.csv")
#' )
#'
#' record_manifest <- mp_build_record_manifest(records, files)
#' mp_update_record_manifest(
#'   record_manifest,
#'   file.path(data_root, "manifests", "militaRy_record_manifest.csv")
#' )
#' }
#'
#' @keywords internal
#' @name local-manifests
#' @aliases mp_build_pdf_queue mp_summarize_pdf_queue mp_download_pdfs
#' @aliases mp_build_file_manifest mp_update_file_manifest
#' @aliases mp_build_record_manifest mp_update_record_manifest
NULL
