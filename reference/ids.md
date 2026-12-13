# Create deterministic package-wide identifiers

Creates stable identifiers using the package hierarchy: provider-native
record ID, OAI identifier, canonical URL hash, then metadata fingerprint
hash.

## Usage

``` r
mp_make_id(provider_id, provider_record_id = NULL, oai_id = NULL,
  canonical_url = NULL, title = NULL, authors = NULL, year = NULL,
  institution = NULL, provider_id_type = NULL)

mp_add_ids(data, provider_id, provider_record_id_col = NULL,
  oai_id_col = NULL, canonical_url_col = NULL, title_col = NULL,
  authors_col = NULL, year_col = NULL, institution_col = NULL,
  provider_id_type = NULL)
```

## Arguments

- provider_id:

  Provider identifier such as `fhs_diva` or `aul_primo`.

- provider_record_id:

  Optional provider-native stable identifier.

- oai_id:

  Optional OAI identifier.

- canonical_url:

  Optional canonical item URL.

- title, authors, year, institution:

  Metadata fingerprint fields used as a final fallback.

- provider_id_type:

  Optional explicit identifier type.

- data:

  A data frame.

- provider_record_id_col, oai_id_col, canonical_url_col, title_col,
  authors_col, year_col, institution_col:

  Column names supplying identity fields.

## Value

`mp_make_id()` returns deterministic character IDs. `mp_add_ids()`
prepends the four package identity columns to `data`.

## Details

IDs have the form
`mil_<provider_id>_<provider_id_type>_<normalized_or_hashed_id>`.
