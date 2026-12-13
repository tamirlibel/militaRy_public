# Download many documents in resumable batches

Builds a corpus in `dir` over several calls. The first call records
which documents to download in a manifest; each call downloads the next
`batch_size` of them, so an interrupted run simply continues where it
stopped. Use
[`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
to see progress.

## Usage

``` r
bulk_download(
  x = NULL,
  dir,
  batch_size = 100L,
  providers = "all",
  retry_failed = FALSE,
  wayback = FALSE,
  sleep = 1,
  timeout = 120,
  verbose = interactive()
)
```

## Arguments

- x:

  The documents to download: document IDs or a data frame with a
  `doc_id` column (such as a filtered
  [`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
  result). With `NULL`, continue the documents already listed in `dir`'s
  manifest, or, if there is none yet, take every catalogued document
  with a public file from `providers`.

- dir:

  Folder for the downloaded files and the manifest.

- batch_size:

  How many documents to attempt in this call.

- providers:

  Used when `x` is `NULL` and the manifest is new: which providers'
  documents to include.

- retry_failed:

  Also retry documents whose earlier attempts failed.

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

Invisibly, the
[`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
summary after this batch.

## Examples

``` r
# \donttest{
old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
update_catalogue("NDUC", max_records = 50)
if (isTRUE(catalogue_info("NDUC")$cached)) {
  corpus <- file.path(tempdir(), "corpus")
  theses <- search_documents(providers = "NDUC", doc_type = "thesis", has_file = TRUE)
  if (nrow(theses) > 0) {
    bulk_download(utils::head(theses, 4), dir = corpus, batch_size = 2)
    bulk_download(dir = corpus, batch_size = 2)  # continues where it stopped
    download_status(corpus)
  }
}
#> Searching cached catalogue: NDUC (50 documents, fetched 2026-12-13, today, partial)
#> Batch done: 2 attempted. 2 of 4 documents downloaded; 2 still to do. Run bulk_download() again with the same dir to continue.
#> Batch done: 2 attempted. 4 of 4 documents downloaded; 0 still to do.
#> 4 of 4 documents downloaded (3 MB); 0 failed, 0 pending, 0 without a public file.
#> # A tibble: 1 × 7
#>   provider documents downloaded failed no_file pending size_mb
#>   <chr>        <int>      <int>  <int>   <int>   <int>   <dbl>
#> 1 NDUC             4          4      0       0       0       3
options(old)
# }
```
