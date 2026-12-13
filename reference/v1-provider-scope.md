# V1 provider scope

`militaRy` V1 provides a structured, local-first way to automate
collection of research output from Professional Military Education (PME)
organisations and related military education repositories. It supports
local mapping, filtering, manifesting, and downloading, but does not
ship downloaded metadata exports, PDFs, caches, SQLite databases, logs,
state files, or local manifests.

## Usage

``` r
mp_get_provider_registry()
mp_available_providers()
mp_read_collection(
  collection,
  export_dir = .mp_default_export_dir(),
  format = c("rds", "csv")
)
```

## Arguments

- collection:

  A supported collection alias.

- export_dir:

  Directory containing mapper-produced local artefacts.

- format:

  Prefer the latest RDS or CSV artefact.

## Value

`mp_get_provider_registry()` returns one row per provider;
`mp_available_providers()` returns provider IDs; `mp_read_collection()`
returns the selected local metadata object.

## Included providers

- `aul_primo`: Air University Library Primo/Alma metadata and delivery
  workflows.

- `usmcu_primo` and `usmcu_non_primo`: Marine Corps University Primo
  records plus source-inventory metadata.

- `fhs_diva`: Swedish Defence University DiVA officer-programme theses.

- `fndu_doria`: Finnish National Defence University Doria theses.

- `fak_esploro`: Royal Danish Defence College Esploro outputs.

- `nduc_nva`: Norwegian Defence University College NVA outputs.

## Local-first rule

The package includes provider definitions, collection IDs, query rules,
and deterministic ID rules. Users recreate metadata and files on their
own machine by calling package functions.

## Shared manifests

Local runs can update:

- `militaRy_file_manifest.csv`: one row per verified local file.

- `militaRy_record_manifest.csv`: one row per metadata record, including
  metadata-only records without public files.

- `militaRy_download_overview.csv`: repository-level download coverage.

## Provider quick reference

- AUL uses `aul_v1` artefacts, Alma MMS IDs for records, and Alma file
  IDs for files.

- USMCU uses `usmcu_v1`, `usmcu_four_school_collections`, and
  `usmcu_broader_sources`; Primo rows use Alma MMS IDs, while
  source-only rows use metadata fingerprints.

- FHS uses `fhs_diva_officer_programmes` and DiVA record identifiers.

- FNDU uses `fndu_doria_theses` and Doria handles.

- FAK uses `fak_esploro` and Esploro record identifiers.

- NDUC uses `nduc_nva` and NVA publication/file identifiers.

## Examples

``` r
providers <- militaRy:::mp_get_provider_registry()
militaRy:::mp_available_providers()
#> [1] "aul_primo"       "usmcu_primo"     "usmcu_non_primo" "fhs_diva"       
#> [5] "fndu_doria"      "fak_esploro"     "nduc_nva"       

if (FALSE) { # \dontrun{
data_root <- path.expand("~/militaRy-data")
records <- mp_read_collection(
  "nduc_nva",
  export_dir = file.path(data_root, "NDUC", "metadata")
)
} # }
```
