#' militaRy: search and download Professional Military Education research
#'
#' militaRy searches the theses and research papers of Professional Military
#' Education (PME) organisations in several countries, and downloads the ones
#' you choose, from a single document to a whole corpus.
#'
#' @section Searching:
#' - [list_providers()] shows the organisations covered.
#' - [update_catalogue()] harvests their metadata into a local catalogue.
#' - [search_documents()] searches it and returns a tibble.
#' - [catalogue_info()] and [clear_catalogue()] inspect and reset the catalogue.
#'
#' @section Downloading:
#' - [download_documents()] fetches specific documents.
#' - [bulk_download()] builds a corpus in resumable batches.
#' - [download_status()] reports progress.
#'
#' @section Responsible use:
#' militaRy identifies itself to every server, spaces out its requests,
#' retries politely, and only uses public interfaces such as OAI-PMH and
#' documented APIs. It never logs in or gets past access controls. Set
#' `options(militaRy.contact = "you@example.org")` to add a contact address to
#' its requests.
#'
#' @keywords internal
"_PACKAGE"
