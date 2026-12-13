\name{aul-delivery-resolver}
\alias{aul-delivery-resolver}
\alias{mp_parse_aul_delivery_response}
\alias{mp_extract_aul_har_links}
\alias{mp_resolve_aul_delivery}
\title{Resolve Air University Library delivery services}
\description{
Local-first helpers for inspecting browser HAR captures, parsing Alma delivery
responses, and resolving Primo e-delivery records to policy-aware file rows.
}
\usage{
mp_parse_aul_delivery_response(body, content_type = NA_character_,
  response_url = NA_character_, record_id = NA_character_, http_status = 200L)

mp_extract_aul_har_links(path)

mp_resolve_aul_delivery(records,
  cache_dir = .mp_user_path("cache", "aul_delivery_cache"),
  batch_size = 25L, timeout = 30, sleep = 1, dry_run = TRUE,
  resume = TRUE, retry_errors = FALSE, verbose = TRUE, fetcher = NULL)
}
\arguments{
  \item{body}{Raw or character response body.}
  \item{content_type}{Response media type.}
  \item{response_url}{Final response URL.}
  \item{record_id}{AUL Primo record identifier.}
  \item{http_status}{HTTP response status.}
  \item{path}{Path to a browser-exported HAR file.}
  \item{records}{AUL metadata records containing \code{record_id}; normalized
  AUL V1 records also provide the preferred Primo base URL.}
  \item{cache_dir}{Local response and checkpoint directory.}
  \item{batch_size}{Maximum unresolved records attempted in this run.}
  \item{timeout}{Per-request timeout in seconds.}
  \item{sleep}{Delay between records in seconds.}
  \item{dry_run}{Whether to plan without making network requests.}
  \item{resume}{Whether to skip records already in the local checkpoint.}
  \item{retry_errors}{Whether prior request errors should be retried.}
  \item{verbose}{Whether progress is printed.}
  \item{fetcher}{Optional request function used for testing or custom transport.}
}
\value{
The parser returns one resolution row. The HAR helper returns candidate request
rows. The resolver returns planned, selected, result, checkpoint, and path
components.
}
\details{
The resolver uses Primo's public e-delivery endpoint to discover digital
representation identifiers, then requests compact representation metadata. It
preserves every file row, caches responses, checkpoints after every record, and
refreshes expiring signed URLs when needed. Files marked view-only or denied by
the service are retained as metadata but never enter the download queue. The
final downloader independently checks the PDF file signature.

An explicit attachment \code{downloadUrl} with file-level access approval is
eligible even when broader embedded-viewer flags are restrictive. This matches
the site's manual Download action; those viewer flags remain in the checkpoint
for auditing.
}
\seealso{\code{mp_prepare_aul_pdf_candidates()}, \code{mp_download_pdfs()}}
\keyword{internal}
