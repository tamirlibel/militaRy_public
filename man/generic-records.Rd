\name{generic-records}
\alias{mp_filter_records}
\alias{mp_summarize_collection}
\alias{mp_prepare_public_metadata}
\alias{mp_write_public_metadata}
\title{Filter, summarize, and export provider records}
\description{
Provider-generic operations over normalised provider records (AUL, USMCU,
FHS, FNDU, FAK and NDUC).
}
\usage{
mp_filter_records(data, provider = NULL, years = NULL,
  resource_types = NULL, collection_ids = NULL, delivery_status = NULL,
  digital_only = FALSE, source_codes = NULL, org_ids = NULL,
  confidence_tiers = NULL, pdf_status = NULL, pdf_coverage = NULL,
  core_only = FALSE, custom_filter = NULL)

mp_summarize_collection(data)

mp_prepare_public_metadata(data, include_abstract = TRUE,
  include_local_paths = FALSE)

mp_write_public_metadata(data, path, include_abstract = TRUE,
  include_local_paths = FALSE)
}
\arguments{
  \item{data}{A normalized provider record data frame.}
  \item{provider}{Provider identifiers to retain.}
  \item{years}{Publication or creation years to retain.}
  \item{resource_types}{Normalized resource or document types to retain.}
  \item{collection_ids}{AUL collection identifiers to retain.}
  \item{delivery_status}{AUL delivery classifications to retain.}
  \item{digital_only}{Whether records must carry a digital-content claim.}
  \item{source_codes, org_ids, confidence_tiers, pdf_status, pdf_coverage,
  core_only}{Curation and PDF-status filters applied when requested.}
  \item{custom_filter}{Function returning one logical value per row.}
  \item{include_abstract}{Whether abstracts are retained in public output.}
  \item{include_local_paths}{Whether local PDF paths are retained.}
  \item{path}{CSV or RDS output path.}
}
\value{
Filtering and public preparation return data frames. Summarization returns a
long metric table. The writer invisibly returns the public data frame.
}
\details{
Generic filters select the first standardized column available, such as
\code{year} or \code{creation_year}, and \code{resource_type} or
\code{doc_type}. Provider-specific fields are required only when their
corresponding filter is requested.
}
\keyword{internal}
