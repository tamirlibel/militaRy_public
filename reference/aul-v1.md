# Prepare, write, and read the AUL V1 metadata contract

Creates a stable, versioned, one-row-per-record public metadata dataset
from an Air University Library branch mapping or normalized AUL data
frame.

## Usage

``` r
mp_prepare_aul_v1(mapping, delivery = NULL,
  dataset_id = "aul_air_university_research")

mp_write_aul_v1(mapping, delivery = NULL,
  export_dir = .mp_default_export_dir(), timestamp = format(Sys.time(), "%Y%m%d_%H%M%S"),
  write_latest = TRUE, dataset_id = "aul_air_university_research")

mp_read_aul_v1(export_dir = .mp_default_export_dir(), format = c("rds", "csv"))
```

## Arguments

- mapping:

  An AUL branch mapping, flattened item table, or normalized metadata
  table.

- delivery:

  Optional flattened record-delivery metadata.

- dataset_id:

  Stable identifier assigned to the curated dataset.

- export_dir:

  Directory containing generated AUL artefacts.

- timestamp:

  Timestamp suffix used for versioned artefacts.

- write_latest:

  Whether stable `latest` copies should be written.

- format:

  Artefact format to read.

## Value

`mp_prepare_aul_v1()` and `mp_read_aul_v1()` return data frames.
`mp_write_aul_v1()` returns the prepared records, summary, and output
paths.

## Details

The contract records schema and dataset identifiers, normalized
bibliographic metadata, collection provenance, digital-delivery
classifications, public record URLs, and the number of harvested source
rows collapsed into each record. The four package identity columns are
assigned by
[`mp_add_ids()`](https://tamirlibel.github.io/militaRy_public/reference/ids.md)
using the Alma MMS ID and the `alma_mms_id` type.
