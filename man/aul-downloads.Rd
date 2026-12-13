\name{mp_prepare_aul_pdf_candidates}
\alias{mp_prepare_aul_pdf_candidates}
\alias{mp_download_aul}
\title{Prepare Air University Library PDF candidates}
\description{
Adapts AUL V1 metadata and optional policy-permitted direct links to the generic
\code{mp_build_pdf_queue()} input contract. Multiple files become independent
queue rows, expired links are excluded, and unresolved Viewer URLs remain
excluded unless explicitly enabled.
}
\usage{
mp_prepare_aul_pdf_candidates(records, resolved_links = NULL,
  include_viewer_candidates = FALSE)

mp_download_aul(records = NULL, export_dir = .mp_default_export_dir(),
  mode = c("sample", "full"), sample_size = 25L, resolve_batch = 5L,
  download_batch = 5L,
  resolution_cache_dir = .mp_user_path("cache", "aul_delivery_cache"),
  pdf_cache_dir = .mp_user_path("data", "aul_pdf_cache"),
  output_dir = .mp_user_path("data", "results", "aul_pdf_workflow"),
  timeout = 120, sleep = 1, retry_errors = FALSE, dry_run = TRUE,
  verbose = TRUE, checkpoint_every = 1L, write_resolution_csv = TRUE)
}
\arguments{
  \item{records}{An AUL V1 metadata data frame.}
  \item{resolved_links}{Optional data frame with \code{record_id},
  \code{url_fulltext}, and logical \code{verified_pdf} columns.}
  \item{include_viewer_candidates}{Whether unresolved Alma Viewer service URLs
  should be placed in the experimental download queue.}
  \item{export_dir}{Directory containing the latest AUL V1 artefact.}
  \item{mode}{Whether to process a stratified sample or all records.}
  \item{sample_size}{Maximum records in sample mode.}
  \item{resolve_batch, download_batch}{Maximum records resolved and files downloaded in this call.}
  \item{resolution_cache_dir, pdf_cache_dir, output_dir}{Local checkpoint, PDF, and log directories.}
  \item{timeout}{Request timeout in seconds.}
  \item{sleep}{Delay between requests in seconds.}
  \item{retry_errors}{Whether retryable resolution errors are attempted again.}
  \item{dry_run}{Whether the integrated function plans without network or downloads.}
  \item{verbose}{Whether progress is printed.}
  \item{checkpoint_every}{How often the download queue checkpoint is refreshed.}
  \item{write_resolution_csv}{Whether delivery-resolution checkpoints are also written as CSV.}
}
\value{
\code{mp_prepare_aul_pdf_candidates()} returns a generic candidate data frame.
\code{mp_download_aul()} returns the records, target, resolution, candidates,
queue, summary, and download result from one package call.
}
\details{
An AUL digital-delivery claim is not proof of downloadable full text. Only rows
marked \code{verified_pdf} and, when present, \code{download_allowed} in
\code{resolved_links} are treated as eligible direct URLs. Viewer candidates are
labelled \code{unresolved_alma_viewer}; the shared downloader validates the PDF
signature before retaining any response.
}
\seealso{\code{mp_prepare_aul_v1()}, \code{mp_download_pdfs()}}
\keyword{internal}
