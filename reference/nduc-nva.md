# Norwegian Defence University College NVA workflows

NDUC/NVA support maps Norwegian Defence University College outputs from
the public NVA API and downloads public files through stable NVA
filelink endpoints.

## Usage

``` r
mp_get_nduc_nva_units()
mp_get_nduc_nva_collections()
mp_map_nduc_nva(
  export_dir = .mp_default_export_dir(),
  collection = "all", max_records = Inf, page_size = 100, sleep = 0.05,
  write = TRUE, verbose = TRUE, fetcher = NULL
)
```

## Arguments

- export_dir:

  Directory for local metadata artefacts.

- collection:

  A collection ID, alias, or `"all"`.

- max_records:

  Maximum records to map.

- page_size:

  Number of records requested per API page.

- sleep:

  Seconds between repository requests.

- write:

  Whether to write latest CSV and RDS artefacts.

- verbose:

  Whether to print progress.

- fetcher:

  Optional test or custom fetch function.

## Value

The registry functions return supported units and collection scopes. The
mapper returns normalised records, summaries, and paths.

## Main functions

- `mp_get_nduc_nva_units()` returns known NDUC subunits, including the
  service academies.

- `mp_get_nduc_nva_collections()` returns supported collection scopes.

- `mp_map_nduc_nva()` maps all NDUC outputs or a selected scope.

- `mp_filter_nduc_nva()` filters a mapped NDUC data frame by collection,
  publication type, or service-academy unit.

- `mp_expand_nduc_nva_file_candidates()` expands one metadata row with
  multiple public files into one row per file candidate.

- `mp_read_nduc_nva_v1()` and `mp_write_nduc_nva_v1()` read and write
  local artefacts.

## Collection scopes

The NDUC provider supports `all`, `theses`, `degree_bachelor`,
`degree_master`, `degree_phd`, `reports`, `research_reports`,
`working_papers`, `basic_reports`, `service_academies`,
`air_force_academy`, `naval_academy`, `military_academy`, and
`cyber_academy`.

## Identity rule

Publication records use stable NVA publication identifiers with package
IDs of the form `mil_nduc_nva_publication_*`. File rows combine the
parent publication ID and NVA public file identifier, so downloaded
files can be matched back to their metadata row.

## Download rule

NVA signed S3 URLs are temporary and are not stored as permanent
metadata. The package stores stable
`/publication/{id}/filelink/{file_id}` endpoints and resolves them at
download time.

## Examples

``` r
if (FALSE) { # \dontrun{
records <- mp_map_nduc_nva(
  export_dir = file.path(path.expand("~/militaRy-data"), "NDUC", "metadata"),
  collection = "service_academies",
  max_records = 25
)
files <- mp_expand_nduc_nva_file_candidates(records$records)
queue <- mp_build_pdf_queue(
  files,
  provider = "nduc_nva",
  cache_dir = file.path(path.expand("~/militaRy-data"), "NDUC", "files")
)
} # }
```
