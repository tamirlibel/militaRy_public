\name{mp_make_id}
\alias{mp_make_id}
\alias{mp_add_ids}
\title{Create deterministic package-wide identifiers}
\description{
Creates stable identifiers using the package hierarchy: provider-native record
ID, OAI identifier, canonical URL hash, then metadata fingerprint hash.
}
\usage{
mp_make_id(provider_id, provider_record_id = NULL, oai_id = NULL,
  canonical_url = NULL, title = NULL, authors = NULL, year = NULL,
  institution = NULL, provider_id_type = NULL)

mp_add_ids(data, provider_id, provider_record_id_col = NULL,
  oai_id_col = NULL, canonical_url_col = NULL, title_col = NULL,
  authors_col = NULL, year_col = NULL, institution_col = NULL,
  provider_id_type = NULL)
}
\arguments{
  \item{provider_id}{Provider identifier such as \code{fhs_diva} or \code{aul_primo}.}
  \item{provider_record_id}{Optional provider-native stable identifier.}
  \item{oai_id}{Optional OAI identifier.}
  \item{canonical_url}{Optional canonical item URL.}
  \item{title, authors, year, institution}{Metadata fingerprint fields used as a final fallback.}
  \item{provider_id_type}{Optional explicit identifier type.}
  \item{data}{A data frame.}
  \item{provider_record_id_col, oai_id_col, canonical_url_col, title_col,
  authors_col, year_col, institution_col}{Column names supplying identity fields.}
}
\value{
\code{mp_make_id()} returns deterministic character IDs.
\code{mp_add_ids()} prepends the four package identity columns to \code{data}.
}
\details{
IDs have the form
\code{mil_<provider_id>_<provider_id_type>_<normalized_or_hashed_id>}.
}
\keyword{internal}
