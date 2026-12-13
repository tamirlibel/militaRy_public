# Local manifests and download management

`militaRy` separates metadata coverage from file downloadability. A
repository record can be complete as metadata even when it has no public
file URL, a restricted file, or no digital claim.

## Usage

``` r
mp_build_pdf_queue(data, provider,
  cache_dir = file.path(.mp_default_cache_dir(), provider),
  include_attempted = FALSE, include_available = FALSE)
mp_summarize_pdf_queue(queue)
mp_download_pdfs(data, provider,
  cache_dir = file.path(.mp_default_cache_dir(), provider), queue = NULL,
  batch_size = 25L, sleep = 2, timeout = 120, use_wayback = FALSE,
  try_live = TRUE, dry_run = TRUE, log_dir = cache_dir, verbose = TRUE,
  downloader = NULL, wayback_lookup = NULL, stop_status = "failed_http_403",
  stop_after_status = Inf, checkpoint_every = 1L, allow_non_pdf = FALSE)
mp_build_file_manifest(records, pdf_paths, repository = NULL,
  collection_label = NULL, collection_id = NULL, inspect_files = TRUE,
  updated_at = Sys.time())
mp_update_file_manifest(data, path)
mp_build_record_manifest(records, file_manifest = NULL, repository = NULL,
  collection_label = NULL, collection_id = NULL, metadata_scope = NULL,
  status_overrides = NULL, updated_at = Sys.time())
mp_update_record_manifest(data, path)
```

## Arguments

- data:

  A normalised record data frame or manifest, as required by the
  selected function.

- provider:

  Provider ID from
  [`mp_available_providers()`](https://tamirlibel.github.io/militaRy_public/reference/v1-provider-scope.md).

- cache_dir:

  Directory under which provider files and queue state live.

- include_attempted, include_available:

  Include records already attempted or already represented by local
  files.

- queue:

  Optional queue produced by `mp_build_pdf_queue()`.

- batch_size:

  Maximum candidates attempted in this call.

- sleep:

  Seconds between requests.

- timeout:

  Request timeout in seconds.

- use_wayback, try_live:

  Whether to try archived or current URLs.

- dry_run:

  Prepare and report the plan without downloading.

- log_dir:

  Directory for checkpoints and logs.

- verbose:

  Whether to print progress.

- downloader, wayback_lookup:

  Optional test or custom functions.

- stop_status, stop_after_status:

  Stop after repeated selected statuses.

- checkpoint_every:

  Write progress after this many attempts.

- allow_non_pdf:

  Permit verified public files in other formats.

- records:

  Normalised metadata records with package IDs.

- pdf_paths:

  Paths to local files. The historical name accepts supported non-PDF
  files too.

- repository:

  Repository label stored in the manifest.

- collection_label, collection_id:

  Optional collection provenance.

- inspect_files:

  Verify that supplied files exist and inspect their size.

- updated_at:

  Manifest update time.

- path:

  CSV manifest path to create or update.

- file_manifest:

  Optional file manifest used to calculate record status.

- metadata_scope:

  Label identifying the metadata collection represented.

- status_overrides:

  Optional explicit record-status overrides.

## Value

Queue builders and summaries return data frames. Downloading returns the
queue, summary, selected candidates, and attempt log. Manifest builders
and updaters return the resulting manifest data frame.

## Main functions

- `mp_build_pdf_queue()` creates a resumable local download queue.

- `mp_download_pdfs()` downloads queued public files.

- `mp_build_file_manifest()` records verified local files and connects
  them to metadata IDs.

- `mp_update_file_manifest()` updates the shared local file manifest.

- `mp_build_record_manifest()` creates record-level status rows,
  including metadata-only rows.

- `mp_update_record_manifest()` updates the shared local record
  manifest.

## Status principle

`verified_local_pdf` and `verified_local_file` mean a file exists
locally and is represented in the shared file manifest. Statuses such as
`no_digital_claim`, `restricted_access_not_downloaded`, and
`downloadable_pdf_not_yet_downloaded` are record-level states, not
evidence that metadata mapping failed.

## Metadata-only rule

Every repository should keep metadata rows even when no file can
honestly be downloaded. Downloaders should only try rows with a concrete
public file URL or provider-specific filelink endpoint.

## Examples

``` r
if (FALSE) { # \dontrun{
data_root <- path.expand("~/militaRy-data")
local_paths <- list.files(
  file.path(data_root, "NDUC", "files"),
  recursive = TRUE,
  full.names = TRUE
)
files <- mp_build_file_manifest(
  records,
  pdf_paths = local_paths,
  repository = "NDUC"
)
mp_update_file_manifest(
  files,
  file.path(data_root, "manifests", "militaRy_file_manifest.csv")
)

record_manifest <- mp_build_record_manifest(records, files)
mp_update_record_manifest(
  record_manifest,
  file.path(data_root, "manifests", "militaRy_record_manifest.csv")
)
} # }
```
