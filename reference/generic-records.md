# Filter, summarize, and export provider records

Provider-generic operations over normalised provider records (AUL,
USMCU, FHS, FNDU, FAK and NDUC).

## Usage

``` r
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
```

## Arguments

- data:

  A normalized provider record data frame.

- provider:

  Provider identifiers to retain.

- years:

  Publication or creation years to retain.

- resource_types:

  Normalized resource or document types to retain.

- collection_ids:

  AUL collection identifiers to retain.

- delivery_status:

  AUL delivery classifications to retain.

- digital_only:

  Whether records must carry a digital-content claim.

- source_codes, org_ids, confidence_tiers, pdf_status, pdf_coverage,
  core_only:

  Curation and PDF-status filters applied when requested.

- custom_filter:

  Function returning one logical value per row.

- include_abstract:

  Whether abstracts are retained in public output.

- include_local_paths:

  Whether local PDF paths are retained.

- path:

  CSV or RDS output path.

## Value

Filtering and public preparation return data frames. Summarization
returns a long metric table. The writer invisibly returns the public
data frame.

## Details

Generic filters select the first standardized column available, such as
`year` or `creation_year`, and `resource_type` or `doc_type`.
Provider-specific fields are required only when their corresponding
filter is requested.
