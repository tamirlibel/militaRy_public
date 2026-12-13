# Building a corpus

For secondary analysis, such as topic models of how PME writing has
changed over time, you usually want many documents rather than a few.
This vignette shows how to choose a set of documents, download them in
resumable batches, and keep the metadata linked to the files.

## Choose the documents

Decide the corpus with
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
and ordinary data-frame tools. For example, every English-language
master’s thesis with a public file since 2000:

``` r

library(militaRy)
library(dplyr)

corpus <- search_documents(
  doc_type = "thesis",
  degree_level = "master",
  language = "en",
  year_range = c(2000, NA),
  has_file = TRUE
)

corpus |> count(organisation)
```

Save the selection with the analysis, so the corpus can be rebuilt
later:

``` r

saveRDS(corpus, "corpus-metadata.rds")
```

## Download in batches

``` r

dir <- "~/pme-corpus"
bulk_download(corpus, dir = dir, batch_size = 200)
#> Batch done: 200 attempted. 196 of 1,842 documents downloaded; 1,642 still to
#> do. Run bulk_download() again with the same dir to continue.
```

The first call writes a manifest, `militaRy_manifest.csv`, into `dir`.
It lists every document in the corpus with its status: `pending`,
`downloaded`, `failed` or `no_file`. Each call then downloads the next
`batch_size` documents. After that, call it with only `dir` to carry on:

``` r

bulk_download(dir = dir)
```

Because progress is kept in the manifest, nothing is lost if R is closed
or the connection drops. Files already in `dir` are never downloaded
twice.

With no corpus and no manifest, `bulk_download(dir = dir)` takes every
catalogued document with a public file, optionally limited with
`providers`.

## Check progress

``` r

download_status(dir)
#> 1,203 of 1,842 documents downloaded (2,914 MB); 12 failed, 627 pending,
#> 0 without a public file.
```

[`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
returns one row per organisation. Documents that failed, for example
because a server was briefly unavailable, are not retried automatically.
Retry them once the rest is done:

``` r

bulk_download(dir = dir, retry_failed = TRUE)
```

## Where the files are

Files are saved in one folder per organisation:

    pme-corpus/
      militaRy_manifest.csv
      fhs_diva/       2049107.pdf ...
      fndu_doria/     10024_195014.pdf ...
      nduc_nva/       ...

File names come from the organisations’ own identifiers. The manifest
links each one back to its `doc_id`, so you can join the texts to the
metadata:

``` r

manifest <- read.csv(file.path(dir, "militaRy_manifest.csv"))
metadata <- readRDS("corpus-metadata.rds")

texts <- manifest |>
  filter(status == "downloaded") |>
  select(doc_id, files) |>
  left_join(metadata, by = "doc_id")
```

A document can have more than one file. `files` then lists them
separated by `"; "`.

## A note on size and time

Theses are often several megabytes each, so a corpus of a few thousand
documents can take several gigabytes and some hours. militaRy waits
between requests to the same server (one second by default; see the
`sleep` argument) so as not to overload the repositories. Running large
downloads overnight, in batches, is kinder to the servers and easier to
supervise.
