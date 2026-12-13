# List the providers militaRy can search

List the providers militaRy can search

## Usage

``` r
list_providers()
```

## Value

A tibble with one row per provider: its short `provider` code (used in
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
and the download functions), the `organisation`, `country` and
repository `platform`, and, once its catalogue has been harvested, the
document types and years it covers, the number of documents, the share
with an abstract and with a public file, and when the catalogue was
fetched.

## Examples

``` r
list_providers()
#> # A tibble: 6 × 11
#>   provider organisation             country platform doc_types years n_documents
#>   <chr>    <chr>                    <chr>   <chr>    <chr>     <chr>       <int>
#> 1 AUL      Air University           United… Primo    NA        NA             NA
#> 2 USMCU    Marine Corps University  United… Primo    NA        NA             NA
#> 3 FHS      Swedish Defence Univers… Sweden  DiVA     NA        NA             NA
#> 4 FNDU     Finnish National Defenc… Finland Doria    NA        NA             NA
#> 5 FAK      Royal Danish Defence Co… Denmark Esploro  NA        NA             NA
#> 6 NDUC     Norwegian Defence Unive… Norway  NVA      NA        NA             NA
#> # ℹ 4 more variables: with_abstract <dbl>, with_file <dbl>, cached <lgl>,
#> #   fetched_at <dttm>
```
