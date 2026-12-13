# Searching PME theses

This vignette shows how to find theses and research papers across the
organisations militaRy covers.
[`vignette("building-a-corpus")`](https://tamirlibel.github.io/militaRy_public/articles/building-a-corpus.md)
continues with downloading many documents at once.

## The providers

``` r

library(militaRy)
list_providers()
```

[`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md)
shows each organisation, its country and repository software. Once a
catalogue has been harvested it also shows the document types and years
covered, how many documents there are, and the share that have an
abstract and a public file. Wherever a function asks for `providers`,
you can use the short code (`"FHS"`), the full organisation name
(`"Swedish Defence University"`) or `"all"`.

## Building the catalogue

Searches run on a local catalogue of metadata. Build it once:

``` r

update_catalogue()
```

This downloads metadata only (titles, authors, abstracts, file links),
not documents. A full harvest of every provider takes about an hour,
most of it for the Royal Danish Defence College; the README lists the
times per provider. To try things out first, take a sample of each
provider:

``` r

update_catalogue(max_records = 50)
```

A sample is marked as partial, and every search reminds you of that.
[`catalogue_info()`](https://tamirlibel.github.io/militaRy_public/reference/catalogue_info.md)
shows what is cached, when it was fetched and how old it is:

``` r

catalogue_info()
```

Run
[`update_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/update_catalogue.md)
again whenever you want fresher data. For the Swedish and Finnish
repositories, which support selective harvesting, a refresh only fetches
what changed and takes seconds; `update_catalogue(full = TRUE)` forces a
complete re-harvest.

The catalogue is stored in your user cache folder
(`tools::R_user_dir("militaRy", "cache")`).
[`clear_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/clear_catalogue.md)
removes it.

## Searching

``` r

search_documents("arctic")
#> Searching cached catalogue: AUL (...), USMCU (...), FHS (2,239 documents,
#> fetched 2026-11-15, today), FNDU (3,120 documents, ...), FAK (4,096
#> documents, ...), NDUC (1,528 documents, ...)
#> # A tibble: 186 x 15
```

The first line of output says which catalogues were searched, how many
documents each holds, when it was fetched and whether it is partial.

How queries work:

- All words must appear: `"arctic logistics"` finds documents mentioning
  both.
- Quotes keep a phrase together: `'"mission command"'`.
- Case and accents are ignored: `"forsvar"` finds *Försvar* and
  *forsvar*.
- `fields` chooses where to look. The default is title, abstract and
  subjects; add `"authors"` or `"programme"`, or search titles only with
  `fields = "title"`.
- With no query,
  [`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
  returns everything that passes the filters.

## Filters

Every document has the same columns whichever organisation it comes
from, and the filters work on those:

``` r

search_documents(
  "leadership",
  providers = c("FHS", "FAK"),
  doc_type = "thesis",
  degree_level = "master",
  year_range = c(2015, NA),
  language = c("en", "sv", "da"),
  has_file = TRUE
)
```

- `doc_type`: `thesis`, `research_paper`, `report`, `article`, `book`,
  `book_chapter` or `other`.
- `degree_level`: `bachelor`, `master`, `doctoral`,
  `military_professional` (staff and officer courses that do not award
  an academic degree, such as the Finnish general staff officer course)
  or `professional`. Documents whose level is not known are left out
  when you filter on it.
- `year_range`: `c(from, to)`, with `NA` for an open end.
- `language`: two-letter codes (`"en"`, `"sv"`, `"fi"`, `"da"`, `"nb"`).
- `has_file`: `TRUE` for documents with a public file, `FALSE` for
  metadata-only records such as restricted theses.

[`vignette("providers")`](https://tamirlibel.github.io/militaRy_public/articles/providers.md)
explains how each organisation’s own labels are mapped to these values.

## Working with the results

Results are plain tibbles, so anything that works on a data frame works
on them:

``` r

library(dplyr)

hits <- search_documents("cyber", has_file = TRUE)

hits |>
  count(organisation, doc_type)

hits |>
  filter(year >= 2020, grepl("deterrence", abstract, ignore.case = TRUE)) |>
  select(year, organisation, title, url_landing)
```

`url_landing` opens the record on the organisation’s own website. To get
the files, pass the results, or any subset of them, to
[`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md):

``` r

download_documents(hits[1:3, ], dir = "~/pme-theses")
```
