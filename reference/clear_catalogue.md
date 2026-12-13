# Remove cached catalogue data

Deletes the local metadata catalogue for the chosen providers.
Downloaded files are not touched. The next
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
or
[`update_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/update_catalogue.md)
call harvests the metadata again.

## Usage

``` r
clear_catalogue(providers = "all")
```

## Arguments

- providers:

  Providers to clear: `"all"` or names from
  [`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md).

## Value

Invisibly, the providers whose catalogue was removed.

## Examples

``` r
old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
clear_catalogue("NDUC")
options(old)
```
