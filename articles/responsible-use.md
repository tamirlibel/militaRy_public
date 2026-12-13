# Responsible use

The organisations whose repositories militaRy uses run them for their
own students and staff. This vignette describes how the package behaves
towards those servers and what remains your responsibility as a user.

## What the package does

- **It says who it is.** Every request carries a User-Agent naming the
  package, its version and its home page. You can add a contact address,
  so that a repository administrator can reach you if your downloads
  cause a problem:

  ``` r

  options(militaRy.contact = "you@your-university.edu")
  ```

- **It is slow on purpose.** Requests to the same server are limited to
  two per second, and the download functions wait a further second
  between files by default (`sleep`).

- **It backs off.** If a server answers that it is overloaded or
  rate-limited (HTTP 429 or 5xx), militaRy waits with increasing pauses
  and tries at most three times before recording a failure.

- **It uses public interfaces only.** Metadata comes from OAI-PMH
  endpoints, documented APIs and the public endpoints behind the
  repositories’ own search pages. militaRy never logs in, never pretends
  to be a web browser and never gets past access controls or anti-bot
  checks.

- **It respects restrictions.** Restricted documents, such as the
  Finnish National Defence University’s restricted theses, are listed in
  the catalogue with `has_file = FALSE` and are not downloaded.

- **It downloads once.** The catalogue is harvested once and reused,
  refreshes of the OAI-PMH repositories fetch only what changed, and
  files already in your download folder are never fetched again.

## The Wayback Machine

If a file cannot be downloaded from the organisation,
[`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md)
and
[`bulk_download()`](https://tamirlibel.github.io/militaRy_public/reference/bulk_download.md)
can try an archived copy from the Internet Archive’s Wayback Machine.
This is off by default; turn it on with `wayback = TRUE`. An archived
copy may differ from the current version, so cite the organisation’s
record (`url_landing`) rather than the archive.

## What is your responsibility

- **Terms of use.** Each repository has its own terms. Most allow
  downloading for research, but not all allow redistribution. Check them
  before you share a corpus.
- **Copyright.** Theses and papers remain the work of their authors.
  Being publicly downloadable does not make a document free to
  republish.
- **Citation.** Cite the documents you use and the repositories that
  host them, as well as militaRy (`citation("militaRy")`).
- **Scale.** Large downloads are best run in batches, at quiet times,
  with the default pauses. If a repository asks you to slow down or
  stop, do so.

## Where things are stored

| What | Where | How to remove it |
|----|----|----|
| Metadata catalogue | `tools::R_user_dir("militaRy", "cache")` | [`clear_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/clear_catalogue.md) |
| Downloaded files, the manifest, download logs and checkpoints | the `dir` you choose | delete the folder |

militaRy writes nothing else to your computer, apart from temporary
files that R removes at the end of the session.
