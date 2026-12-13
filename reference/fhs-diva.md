# Swedish Defence University DiVA officer-programme workflows

FHS/DiVA support maps Swedish Defence University officer-programme
thesis metadata and direct fulltext file links. It is designed to
support both current programme collections and older HSU markers.

## Usage

``` r
mp_get_fhs_diva_officer_programmes(include_hsu = TRUE)
mp_map_fhs_diva_officer_programmes(
  export_dir = .mp_default_export_dir(),
  max_pages = Inf, sleep = 0.25, write = TRUE, verbose = TRUE,
  fetcher = NULL, from = NULL
)
```

## Arguments

- export_dir:

  Directory for local metadata artefacts.

- max_pages:

  Maximum OAI-PMH pages to process.

- sleep:

  Seconds between repository requests.

- write:

  Whether to write latest CSV and RDS artefacts.

- verbose:

  Whether to print progress.

- fetcher:

  Optional test or custom fetch function.

- from:

  Only fetch records changed on or after this date (OAI-PMH selective
  harvesting); `NULL` for a full harvest.

- include_hsu:

  Whether to include the legacy HSU programme definitions.

## Value

The registry function returns supported programme definitions. The
mapper returns records, programme summaries, and written artefact paths.

## Main functions

- `mp_get_fhs_diva_officer_programmes()` returns the known
  officer-programme registry and matching hints.

- `mp_map_fhs_diva_officer_programmes()` maps metadata from the DiVA
  OAI-PMH interface.

- `mp_prepare_fhs_diva_v1()` normalises raw records into the package V1
  metadata contract.

- `mp_filter_fhs_diva_officer_programmes()` filters mapped rows by
  programme scope.

- `mp_read_fhs_diva_officer_programmes_v1()` and
  `mp_write_fhs_diva_officer_programmes_v1()` read and write local
  artefacts.

## Identity rule

FHS records use DiVA record identifiers with package IDs of the form
`mil_fhs_diva_diva2_*`.

## Download rule

Public direct fulltext URLs become candidates for
[`mp_build_pdf_queue()`](https://tamirlibel.github.io/militaRy_public/reference/local-manifests.md)
and
[`mp_download_pdfs()`](https://tamirlibel.github.io/militaRy_public/reference/local-manifests.md).
Records without direct public fulltext remain metadata rows and should
not be guessed into a queue.

## Examples

``` r
if (FALSE) { # \dontrun{
programmes <- mp_get_fhs_diva_officer_programmes()
sample <- mp_map_fhs_diva_officer_programmes(
  export_dir = file.path(path.expand("~/militaRy-data"), "FHS", "metadata"),
  max_pages = 1
)
} # }
```
