# militaRy

Data on officer corps, its education and socialisation, have much
importance in civil-military relations, military sociology and strategic
studies due to the central role officer holds within armed forces and
interactions with elected leaders. However, in recent years even
democratic governments have been limiting related information being made
available in public domain and even retracted what was available so far.
Theses written by officers during their studies in professional military
education (PME) organisations have been demonstrated to be a data
source, enabling not only to analyse their content but also to infer
information concerning their authors drawing on metadata (Libel &
Hachey, 2025).

Such data collection could pose non-insignificant effort in terms of
data collection and organisation. The militaRy R package intends to
provide structured solution for searching and downloading of theses and
research papers from six PME organisations in five countries. One search
covers potentially all the involved repositories and the results can be
passed straight to a download function, whether you want a single thesis
or a corpus of thousands.

| Code  | Organisation                         | Country       | Repository |
|-------|--------------------------------------|---------------|------------|
| AUL   | Air University                       | United States | Primo      |
| USMCU | Marine Corps University              | United States | Primo      |
| FHS   | Swedish Defence University           | Sweden        | DiVA       |
| FNDU  | Finnish National Defence University  | Finland       | Doria      |
| FAK   | Royal Danish Defence College         | Denmark       | Esploro    |
| NDUC  | Norwegian Defence University College | Norway        | NVA        |

## Installation

The package is not on CRAN yet. Install it from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("tamirlibel/militaRy_public")
```

militaRy needs R 4.1 or later.

## How it works

militaRy keeps a local catalogue of document metadata (titles, authors,
abstracts, degree levels, file links) for each organisation. You build
it once with
[`update_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/update_catalogue.md),
and every search after that runs on your own machine. Each search says
which catalogues it used and how old they are, so you know when to
refresh. Files are downloaded only when you ask for them.

## Finding documents

``` r

library(militaRy)

list_providers()

update_catalogue()   # first time only; see below for how long it takes

arctic <- search_documents("arctic security", year_range = c(2015, NA))
#> Searching cached catalogue: AUL (...), USMCU (...), FHS (2,239 documents,
#> fetched 2026-11-15, today), FNDU (...), FAK (...), NDUC (...)
```

Results are ordinary tibbles, so they can be filtered further with dplyr
or base R. Every document has the same columns whichever organisation it
comes from: `organisation`, `doc_type` (thesis, research paper, report,
article and so on), `degree_level` (bachelor, master, doctoral, or
`military_professional` for staff and officer courses that do not award
an academic degree), `programme`, `title`, `abstract`, `authors`,
`year`, `language`, `url_landing` and `has_file`.

``` r

masters <- search_documents(
  "leadership",
  degree_level = "master",
  language = c("en", "sv"),
  has_file = TRUE
)
```

Searches ignore case and accents, so `forsvar` also finds *försvar*. Put
phrases in quotes: `search_documents('"mission command"')`.

## Downloading documents

For a handful of documents:

``` r

got <- download_documents(masters[1:5, ], dir = "~/pme-theses")
got[, c("title", "status", "files")]
```

For a corpus,
[`bulk_download()`](https://tamirlibel.github.io/militaRy_public/reference/bulk_download.md)
works in resumable batches. The first call records what to download in a
manifest inside `dir`; each later call carries on from there, so an
interrupted download costs nothing:

``` r

corpus <- search_documents(doc_type = "thesis", has_file = TRUE, year_range = c(2000, NA))
bulk_download(corpus, dir = "~/pme-corpus", batch_size = 200)
bulk_download(dir = "~/pme-corpus")    # next batch
download_status("~/pme-corpus")
```

Files are saved under `dir`, one folder per organisation, and the
manifest (`militaRy_manifest.csv`) links each file to its `doc_id`, so
the metadata from
[`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
can be joined to the texts later.

## How long the first harvest takes

Measured in November 2026 with the package’s default request rate:

| Code       | Documents         | Full harvest          |
|------------|-------------------|-----------------------|
| NDUC       | 1,528             | 30 seconds            |
| FHS        | 2,239             | 2.5 minutes           |
| FNDU       | 3,120             | 4 minutes             |
| FAK        | 4,096             | 35 minutes            |
| AUL, USMCU | tens of thousands | 15 to 30 minutes each |

Later updates of FHS and FNDU fetch only what changed and take seconds.
To try the package quickly, harvest a sample:
`update_catalogue(max_records = 50)`.

## Responsible use

militaRy identifies itself to every server, spaces out its requests, and
uses only public interfaces (OAI-PMH and documented APIs). It never logs
in or gets past access controls, so restricted theses appear in the
catalogue but are not downloaded. You are still responsible for each
repository’s terms of use, licences and citation requirements.
[`vignette("responsible-use")`](https://tamirlibel.github.io/militaRy_public/articles/responsible-use.md)
has the details.

## Documentation

- [`vignette("militaRy")`](https://tamirlibel.github.io/militaRy_public/articles/militaRy.md):
  searching PME theses (start here)
- [`vignette("building-a-corpus")`](https://tamirlibel.github.io/militaRy_public/articles/building-a-corpus.md):
  bulk downloads for text analysis
- [`vignette("providers")`](https://tamirlibel.github.io/militaRy_public/articles/providers.md):
  what each organisation offers and how it is mapped
- [`vignette("responsible-use")`](https://tamirlibel.github.io/militaRy_public/articles/responsible-use.md):
  how the package treats the servers it uses

## Citation

If you use militaRy in research, please cite the package
(`citation("militaRy")`) and the repositories the documents came from.

## Feedback

Report problems or suggest a new organisation on the [issue
tracker](https://github.com/tamirlibel/militaRy_public/issues).
Contributions are welcome; see
[`CONTRIBUTING.md`](https://tamirlibel.github.io/militaRy_public/CONTRIBUTING.md)
and the [code of
conduct](https://tamirlibel.github.io/militaRy_public/CODE_OF_CONDUCT.md).

## References

Libel, T., & Hachey, K. (2025). Tracing institutional change in the
officer corps using textual data from a military school: promise,
pitfalls, and ethical considerations. *Data & Policy*, 7, e50.
<https://doi.org/10.1017/dap.2025.10005>
