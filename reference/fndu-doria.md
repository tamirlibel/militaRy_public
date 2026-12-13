# Finnish National Defence University Doria thesis workflows

FNDU/Doria support maps public and restricted thesis metadata from Doria
OAI-PMH `kk` metadata.

## Usage

``` r
mp_get_fndu_doria_collections(include_restricted = TRUE)
mp_map_fndu_doria_theses(
  export_dir = .mp_default_export_dir(),
  collections = "all", max_pages = Inf, sleep = 0.25, write = TRUE,
  verbose = TRUE, fetcher = NULL, from = NULL
)
```

## Arguments

- export_dir:

  Directory for local metadata artefacts.

- collections:

  A collection ID, alias, or `"all"`.

- max_pages:

  Maximum OAI pages to process.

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

- include_restricted:

  Whether to include the restricted-thesis collection in the returned
  collection registry.

## Value

The registry function returns supported Doria collections. The mapper
returns normalised records, summaries, and written artefact paths.

## Main functions

- `mp_get_fndu_doria_collections()` returns the public and restricted
  thesis set definitions.

- `mp_map_fndu_doria_theses()` maps local artefacts from Doria OAI-PMH.

- `mp_prepare_fndu_doria_v1()` normalises Doria metadata.

- `mp_filter_fndu_doria_theses()` selects public, restricted, or
  combined thesis scopes.

- `mp_read_fndu_doria_theses_v1()` and `mp_write_fndu_doria_theses_v1()`
  read and write local artefacts.

## Identity rule

Doria handles become deterministic package IDs, for example
`10024/74181` becomes `mil_fndu_doria_handle_10024_74181`.

## Download rule

Public bitstream URLs are downloadable candidates. Restricted-access
rows and rows without a public bitstream remain metadata records in the
shared record manifest.

## Examples

``` r
if (FALSE) { # \dontrun{
collections <- mp_get_fndu_doria_collections()
sample <- mp_map_fndu_doria_theses(
  export_dir = file.path(path.expand("~/militaRy-data"), "FNDU", "metadata"),
  collections = "public",
  max_pages = 1
)
} # }
```
