# Harvest or refresh the metadata catalogue

Downloads document metadata (titles, authors, abstracts, file links, but
no files) from each provider and stores it in the local catalogue, which
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
then searches. Run it once before searching, and again whenever you want
fresher data.

## Usage

``` r
update_catalogue(
  providers = "all",
  max_records = Inf,
  full = FALSE,
  verbose = interactive()
)
```

## Arguments

- providers:

  Providers to update: `"all"`, or names from
  [`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md)
  (provider IDs, short codes such as `"FHS"`, or organisation names).

- max_records:

  Maximum records per provider. Use a small number to try the package
  quickly; such partial harvests are marked as incomplete.

- full:

  Force a complete re-harvest. By default, providers that support it
  (the OAI-PMH repositories) only fetch records changed since the last
  complete harvest and merge them into the catalogue.

- verbose:

  Print progress messages.

## Value

Invisibly, a data frame with one row per provider: `provider`, `status`
(`"updated"` or `"failed"`), `mode` (`"full"` or `"incremental"`),
`n_documents`, `n_changed`, `seconds` and `message`. A failed provider
keeps its previous catalogue.

## Examples

``` r
# \donttest{
# A temporary catalogue, so the example leaves nothing behind.
old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
update_catalogue("NDUC", max_records = 20)
catalogue_info("NDUC")
#>   provider                         organisation cached          fetched_at
#> 1 nduc_nva Norwegian Defence University College   TRUE 2026-12-13 20:21:31
#>   age_days n_documents complete last_update outdated_schema
#> 1        0          20    FALSE        full           FALSE
#>                                            path
#> 1 /tmp/RtmpqYuSFV/militaRy-example/nduc_nva.rds
options(old)
# }
```
