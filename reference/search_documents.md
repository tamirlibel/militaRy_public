# Search PME theses and papers across providers

Searches the local metadata catalogue built by
[`update_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/update_catalogue.md).
Every call reports which cached catalogues it used and how old they are.

## Usage

``` r
search_documents(
  query = NULL,
  fields = c("title", "abstract", "subjects"),
  providers = "all",
  doc_type = "all",
  degree_level = "all",
  year_range = c(NA, NA),
  language = NULL,
  has_file = NA,
  refresh = FALSE
)
```

## Arguments

- query:

  Words to look for. All words must appear (in any of `fields`); put a
  phrase in double quotes to match it exactly. Matching ignores case and
  accents. `NULL` returns every document that passes the filters.

- fields:

  Which text to search: any of `"title"`, `"abstract"`, `"subjects"`,
  `"authors"` and `"programme"`.

- providers:

  `"all"`, or provider codes, IDs or organisation names from
  [`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md).

- doc_type:

  `"all"` or one or more of `"thesis"`, `"research_paper"`, `"report"`,
  `"article"`, `"book"`, `"book_chapter"`, `"other"`.

- degree_level:

  `"all"` or one or more of `"bachelor"`, `"master"`, `"doctoral"`,
  `"military_professional"`, `"professional"`. Documents without a known
  level are dropped when a level is given.

- year_range:

  Two years, `c(from, to)`; use `NA` for an open end.

- language:

  Two-letter language codes such as `"en"` or `"sv"`, or `NULL` for all
  languages.

- has_file:

  `TRUE` for documents with a public file, `FALSE` for metadata-only
  records, `NA` for both.

- refresh:

  Update the catalogue before searching.

## Value

A tibble with one row per document. Pass it, or a filtered version of
it, to
[`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md)
or
[`bulk_download()`](https://tamirlibel.github.io/militaRy_public/reference/bulk_download.md).

## Examples

``` r
# \donttest{
old <- options(militaRy.catalogue_dir = file.path(tempdir(), "militaRy-example"))
update_catalogue("NDUC", max_records = 50)
if (isTRUE(catalogue_info("NDUC")$cached)) {
  theses <- search_documents("security", providers = "NDUC", doc_type = "thesis")
  theses[, c("year", "title")]
}
#> Searching cached catalogue: NDUC (50 documents, fetched 2026-12-13, today, partial)
#> # A tibble: 0 × 2
#> # ℹ 2 variables: year <int>, title <chr>
options(old)
# }
```
