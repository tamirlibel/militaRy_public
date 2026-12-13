# militaRy 0.1.0

First release. militaRy finds theses and research papers from Professional
Military Education (PME) organisations across several repositories, and
downloads them, singly or as a corpus.

## Functions

- `list_providers()` describes the six organisations covered.
- `update_catalogue()` harvests their metadata into a local catalogue in the
  user cache folder. Swedish and Finnish repositories are refreshed
  incrementally through OAI-PMH. `catalogue_info()` and `clear_catalogue()`
  inspect and remove it.
- `search_documents()` searches the catalogue across organisations by keyword,
  document type, degree level, year, language and file availability, and
  returns a tibble. Every search reports which catalogues it used and how old
  they are.
- `download_documents()` downloads chosen documents; `bulk_download()` builds a
  corpus in resumable batches; `download_status()` reports progress from the
  manifest kept in the download folder.
- All providers share one document schema (`doc_id`, `organisation`,
  `doc_type`, `degree_level`, `programme`, `title`, `abstract`, `authors`,
  `year`, `language`, `url_landing`, `has_file` and more).

## Design

- All requests use httr2 with an honest User-Agent, per-host rate limiting and
  retries for rate-limit and server errors.
- `update_catalogue()`, `download_documents()` and `bulk_download()` first check
  that httr2 and jsonlite load. If the R installation is broken (for example,
  an httr2 that needs a newer rlang than the one installed), they stop with
  one error that names the package to update, instead of reporting the same
  failure for every provider.
- Air University and Marine Corps University harvests are limited to their
  research collections.
- Finnish restricted theses are kept in the catalogue but marked as having no
  public file.
- If a file cannot be downloaded from the provider, an archived copy from the
  Internet Archive's Wayback Machine can be tried with `wayback = TRUE`. This
  is off by default.
- Default folders are under `tools::R_user_dir()`, never the working
  directory.
- Tests replay recorded responses from every provider, so they run offline.
- Vignettes: *Searching PME theses*, *Building a corpus*, *Providers and
  coverage* and *Responsible use*.
