# Check the progress of downloads in a folder

Check the progress of downloads in a folder

## Usage

``` r
download_status(dir, quiet = FALSE)
```

## Arguments

- dir:

  Folder used with
  [`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md)
  or
  [`bulk_download()`](https://tamirlibel.github.io/militaRy_public/reference/bulk_download.md).

- quiet:

  Suppress the one-line summary message.

## Value

A tibble with one row per provider: `documents`, `downloaded`, `failed`,
`no_file`, `pending` and `size_mb`.

## Examples

``` r
# \donttest{
# See bulk_download() for a complete example.
corpus <- file.path(tempdir(), "corpus")
if (file.exists(file.path(corpus, "militaRy_manifest.csv"))) download_status(corpus)
#> 4 of 4 documents downloaded (3 MB); 0 failed, 0 pending, 0 without a public file.
#> # A tibble: 1 × 7
#>   provider documents downloaded failed no_file pending size_mb
#>   <chr>        <int>      <int>  <int>   <int>   <int>   <dbl>
#> 1 NDUC             4          4      0       0       0       3
# }
```
