# Describe the local metadata catalogue

Describe the local metadata catalogue

## Usage

``` r
catalogue_info(providers = "all")
```

## Arguments

- providers:

  Providers to describe: `"all"` or names from
  [`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md).

## Value

A data frame with one row per provider: whether it is cached, when it
was fetched, its age in days, the number of documents, whether the
harvest was complete, whether it needs refreshing because it was made by
an older schema, and the cache file path.

## Examples

``` r
catalogue_info()
#>      provider                         organisation cached fetched_at age_days
#> 1   aul_primo                       Air University  FALSE       <NA>       NA
#> 2 usmcu_primo              Marine Corps University  FALSE       <NA>       NA
#> 3    fhs_diva           Swedish Defence University  FALSE       <NA>       NA
#> 4  fndu_doria  Finnish National Defence University  FALSE       <NA>       NA
#> 5 fak_esploro         Royal Danish Defence College  FALSE       <NA>       NA
#> 6    nduc_nva Norwegian Defence University College  FALSE       <NA>       NA
#>   n_documents complete last_update outdated_schema
#> 1          NA       NA        <NA>              NA
#> 2          NA       NA        <NA>              NA
#> 3          NA       NA        <NA>              NA
#> 4          NA       NA        <NA>              NA
#> 5          NA       NA        <NA>              NA
#> 6          NA       NA        <NA>              NA
#>                                                       path
#> 1   /home/runner/.cache/R/militaRy/catalogue/aul_primo.rds
#> 2 /home/runner/.cache/R/militaRy/catalogue/usmcu_primo.rds
#> 3    /home/runner/.cache/R/militaRy/catalogue/fhs_diva.rds
#> 4  /home/runner/.cache/R/militaRy/catalogue/fndu_doria.rds
#> 5 /home/runner/.cache/R/militaRy/catalogue/fak_esploro.rds
#> 6    /home/runner/.cache/R/militaRy/catalogue/nduc_nva.rds
```
