# Royal Danish Defence College Esploro workflows

FAK/Esploro support maps Royal Danish Defence College outputs, including
thesis collections and broader college outputs exposed by the public
Esploro research portal.

## Usage

``` r
mp_get_fak_esploro_collections()
mp_map_fak_esploro(
  export_dir = .mp_default_export_dir(),
  collection = "all", max_records = Inf, sleep = 0.1, write = TRUE,
  verbose = TRUE, fetcher = NULL
)
```

## Arguments

- export_dir:

  Directory for local metadata artefacts.

- collection:

  A collection ID, alias, or `"all"`.

- max_records:

  Maximum records to map.

- sleep:

  Seconds between repository requests.

- write:

  Whether to write latest CSV and RDS artefacts.

- verbose:

  Whether to print progress.

- fetcher:

  Optional test or custom fetch function.

## Value

The registry function returns supported Esploro scopes. The mapper
returns normalised records, summaries, and written artefact paths.

## Main functions

- `mp_get_fak_esploro_collections()` returns supported collection
  scopes.

- `mp_map_fak_esploro()` maps Esploro search and collection outputs.

- `mp_filter_fak_esploro()` filters mapped rows by collection.

- `mp_read_fak_esploro_v1()` and `mp_write_fak_esploro_v1()` read and
  write local artefacts.

## Identity rule

FAK records use public Esploro identifiers with package IDs of the form
`mil_fak_esploro_mms_*` where an MMS-like record ID is available.

## Download rule

Esploro delivery URLs, including non-PDF public files, are retained as
file candidates when present. No-digital and restricted rows stay in
metadata and in the shared record manifest.

## Examples

``` r
if (FALSE) { # \dontrun{
collections <- mp_get_fak_esploro_collections()
sample <- mp_map_fak_esploro(
  export_dir = file.path(path.expand("~/militaRy-data"), "FAK", "metadata"),
  collection = "master",
  max_records = 25
)
} # }
```
