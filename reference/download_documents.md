# Download specific documents

Downloads the files for a set of documents, typically a filtered result
of
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md).
Files are saved in `dir`, one subfolder per provider, and recorded in
the manifest that
[`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
reads. Documents already downloaded into `dir` are not fetched again.

## Usage

``` r
download_documents(
  x,
  dir,
  wayback = FALSE,
  sleep = 1,
  timeout = 120,
  verbose = interactive()
)
```

## Arguments

- x:

  Document IDs, or a data frame with a `doc_id` column such as the
  result of
  [`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md).

- dir:

  Folder for the downloaded files and the manifest.

- wayback:

  If a file cannot be downloaded from the provider, try an archived copy
  from the Internet Archive's Wayback Machine.

- sleep:

  Seconds to wait between files from the same provider.

- timeout:

  Seconds to wait for a single file.

- verbose:

  Print progress.

## Value

A tibble with one row per document: `doc_id`, `provider`, `title`,
`status` (`"downloaded"`, `"failed"`, `"no_file"` or `"pending"`),
`files` (local paths, separated by `"; "`), `bytes` and `error`.

## Examples

``` r
# \donttest{
old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
update_catalogue("NDUC", max_records = 50)
if (isTRUE(catalogue_info("NDUC")$cached)) {
  hits <- search_documents(providers = "NDUC", has_file = TRUE)
  if (nrow(hits) > 0) {
    got <- download_documents(utils::head(hits, 1), dir = file.path(tempdir(), "corpus"))
    got[, c("status", "files")]
  }
}
#> Searching cached catalogue: NDUC (50 documents, fetched 2026-12-13, today, partial)
#> # A tibble: 1 × 2
#>   status     files                                                              
#>   <chr>      <chr>                                                              
#> 1 downloaded /tmp/RtmpqYuSFV/corpus/nduc_nva/019929a2915e-238cd5b4-1766-495c-ad…
options(old)
# }
```
