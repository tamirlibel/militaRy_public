# militaRy: search and download Professional Military Education research

militaRy searches the theses and research papers of Professional
Military Education (PME) organisations in several countries, and
downloads the ones you choose, from a single document to a whole corpus.

## Searching

- [`list_providers()`](https://tamirlibel.github.io/militaRy_public/reference/list_providers.md)
  shows the organisations covered.

- [`update_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/update_catalogue.md)
  harvests their metadata into a local catalogue.

- [`search_documents()`](https://tamirlibel.github.io/militaRy_public/reference/search_documents.md)
  searches it and returns a tibble.

- [`catalogue_info()`](https://tamirlibel.github.io/militaRy_public/reference/catalogue_info.md)
  and
  [`clear_catalogue()`](https://tamirlibel.github.io/militaRy_public/reference/clear_catalogue.md)
  inspect and reset the catalogue.

## Downloading

- [`download_documents()`](https://tamirlibel.github.io/militaRy_public/reference/download_documents.md)
  fetches specific documents.

- [`bulk_download()`](https://tamirlibel.github.io/militaRy_public/reference/bulk_download.md)
  builds a corpus in resumable batches.

- [`download_status()`](https://tamirlibel.github.io/militaRy_public/reference/download_status.md)
  reports progress.

## Responsible use

militaRy identifies itself to every server, spaces out its requests,
retries politely, and only uses public interfaces such as OAI-PMH and
documented APIs. It never logs in or gets past access controls. Set
`options(militaRy.contact = "you@example.org")` to add a contact address
to its requests.

## See also

Useful links:

- <https://github.com/tamirlibel/militaRy_public>

- <https://tamirlibel.github.io/militaRy_public/>

- Report bugs at <https://github.com/tamirlibel/militaRy_public/issues>

## Author

**Maintainer**: Tamir Libel <tamirlibel2@gmail.com>

Authors:

- Tamir Libel <tamirlibel2@gmail.com>
