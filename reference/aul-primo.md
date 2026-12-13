# Air University Library Primo metadata helpers

Functions for mapping Air University Library Primo collections,
harvesting PNXS metadata, preserving raw JSON, resolving record-detail
and delivery metadata, normalizing records, and producing local audits.

## Usage

``` r
mp_configure_aul_cache(cache_dir, use_cache = TRUE, refresh = FALSE)

mp_fetch_aul_record_detail(record_id = NULL, mms_id = NULL,
  base_url = .mp_aul_default_base_url(), vid = .mp_aul_default_vid(),
  inst = .mp_aul_default_inst(), lang = "en", scope = "browse_search",
  tab = "default_tab", timeout = 120,
  cache_dir = getOption("militaRy.aul_cache_dir"),
  use_cache = getOption("militaRy.aul_use_cache", !is.null(cache_dir)),
  refresh = getOption("militaRy.aul_refresh_cache", FALSE))

mp_normalize_aul_metadata(items, delivery = NULL, deduplicate = TRUE)

mp_audit_aul_metadata(mapping, delivery = NULL, sample_per_type = 2L)

mp_stratify_aul_record_sample(items, n_per_stratum = 1L,
  max_records = 120L, digital_first = TRUE)
```

## Arguments

- cache_dir:

  Directory used to preserve exact raw JSON responses.

- use_cache:

  Whether an existing response may be reused.

- refresh:

  Whether matching cached responses should be replaced.

- record_id:

  A Primo record identifier such as an identifier beginning with `alma`.

- mms_id:

  An Alma bibliographic MMS identifier.

- base_url:

  Base URL of the AUL Primo service.

- vid:

  Primo view identifier.

- inst:

  Primo institution identifier.

- lang:

  Primo response language.

- scope:

  Primo search scope.

- tab:

  Primo search tab.

- timeout:

  Request timeout in seconds.

- items:

  A data frame of flattened AUL PNXS item rows.

- delivery:

  Optional flattened delivery-detail rows.

- deduplicate:

  Whether repeated PNXS and partition rows are collapsed by record
  identifier.

- mapping:

  An AUL branch mapping or item data frame.

- sample_per_type:

  Number of audit examples selected per resource type.

- n_per_stratum:

  Number of records selected for each collection, decade, and
  resource-type stratum.

- max_records:

  Maximum number of records returned by a sampler.

- digital_first:

  Whether records with a Primo digital claim sort first within a
  stratum.

## Details

Collection harvests use the public Primo PNXS and collection endpoints.
Large result sets are divided by creation-date ranges and, where a
single year still exceeds Primo's result-window limit, title prefixes.
Raw caching is opt-in at the function level and enabled by the included
AUL scripts.

The Primo digital flag is retained as a claim, not interpreted as proof
of a downloadable document. Delivery helpers distinguish physical
holdings, electronic services, thumbnail enrichment, Alma Viewer
candidates, and observed access outcomes.

## Value

URL builders return character strings. Fetchers return parsed lists or
mapping objects. Flatteners, normalizers, samplers, cache inventories,
and probes return data frames. Writers return lists containing generated
artefact paths.

## See also

[`mp_prepare_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md),
[`mp_write_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md)
