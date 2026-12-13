# Prepare Air University Library PDF candidates

Adapts AUL V1 metadata and optional policy-permitted direct links to the
generic
[`mp_build_pdf_queue()`](https://tamirlibel.github.io/militaRy_public/reference/local-manifests.md)
input contract. Multiple files become independent queue rows, expired
links are excluded, and unresolved Viewer URLs remain excluded unless
explicitly enabled.

## Usage

``` r
mp_prepare_aul_pdf_candidates(records, resolved_links = NULL,
  include_viewer_candidates = FALSE)

mp_download_aul(records = NULL, export_dir = .mp_default_export_dir(),
  mode = c("sample", "full"), sample_size = 25L, resolve_batch = 5L,
  download_batch = 5L,
  resolution_cache_dir = .mp_user_path("cache", "aul_delivery_cache"),
  pdf_cache_dir = .mp_user_path("data", "aul_pdf_cache"),
  output_dir = .mp_user_path("data", "results", "aul_pdf_workflow"),
  timeout = 120, sleep = 1, retry_errors = FALSE, dry_run = TRUE,
  verbose = TRUE, checkpoint_every = 1L, write_resolution_csv = TRUE)
```

## Arguments

- records:

  An AUL V1 metadata data frame.

- resolved_links:

  Optional data frame with `record_id`, `url_fulltext`, and logical
  `verified_pdf` columns.

- include_viewer_candidates:

  Whether unresolved Alma Viewer service URLs should be placed in the
  experimental download queue.

- export_dir:

  Directory containing the latest AUL V1 artefact.

- mode:

  Whether to process a stratified sample or all records.

- sample_size:

  Maximum records in sample mode.

- resolve_batch, download_batch:

  Maximum records resolved and files downloaded in this call.

- resolution_cache_dir, pdf_cache_dir, output_dir:

  Local checkpoint, PDF, and log directories.

- timeout:

  Request timeout in seconds.

- sleep:

  Delay between requests in seconds.

- retry_errors:

  Whether retryable resolution errors are attempted again.

- dry_run:

  Whether the integrated function plans without network or downloads.

- verbose:

  Whether progress is printed.

- checkpoint_every:

  How often the download queue checkpoint is refreshed.

- write_resolution_csv:

  Whether delivery-resolution checkpoints are also written as CSV.

## Value

`mp_prepare_aul_pdf_candidates()` returns a generic candidate data
frame. `mp_download_aul()` returns the records, target, resolution,
candidates, queue, summary, and download result from one package call.

## Details

An AUL digital-delivery claim is not proof of downloadable full text.
Only rows marked `verified_pdf` and, when present, `download_allowed` in
`resolved_links` are treated as eligible direct URLs. Viewer candidates
are labelled `unresolved_alma_viewer`; the shared downloader validates
the PDF signature before retaining any response.

## See also

[`mp_prepare_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md),
[`mp_download_pdfs()`](https://tamirlibel.github.io/militaRy_public/reference/local-manifests.md)
