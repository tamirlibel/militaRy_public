\name{aul-v1}
\alias{aul-v1}
\alias{mp_prepare_aul_v1}
\alias{mp_write_aul_v1}
\alias{mp_read_aul_v1}
\title{Prepare, write, and read the AUL V1 metadata contract}
\description{
Creates a stable, versioned, one-row-per-record public metadata dataset from an
Air University Library branch mapping or normalized AUL data frame.
}
\usage{
mp_prepare_aul_v1(mapping, delivery = NULL,
  dataset_id = "aul_air_university_research")

mp_write_aul_v1(mapping, delivery = NULL,
  export_dir = .mp_default_export_dir(), timestamp = format(Sys.time(), "\%Y\%m\%d_\%H\%M\%S"),
  write_latest = TRUE, dataset_id = "aul_air_university_research")

mp_read_aul_v1(export_dir = .mp_default_export_dir(), format = c("rds", "csv"))
}
\arguments{
  \item{mapping}{An AUL branch mapping, flattened item table, or normalized metadata table.}
  \item{delivery}{Optional flattened record-delivery metadata.}
  \item{dataset_id}{Stable identifier assigned to the curated dataset.}
  \item{export_dir}{Directory containing generated AUL artefacts.}
  \item{timestamp}{Timestamp suffix used for versioned artefacts.}
  \item{write_latest}{Whether stable \code{latest} copies should be written.}
  \item{format}{Artefact format to read.}
}
\value{
\code{mp_prepare_aul_v1()} and \code{mp_read_aul_v1()} return data frames.
\code{mp_write_aul_v1()} returns the prepared records, summary, and output paths.
}
\details{
The contract records schema and dataset identifiers, normalized bibliographic
metadata, collection provenance, digital-delivery classifications, public record
URLs, and the number of harvested source rows collapsed into each record. The
four package identity columns are assigned by \code{mp_add_ids()} using the Alma
MMS ID and the \code{alma_mms_id} type.
}
\keyword{internal}
