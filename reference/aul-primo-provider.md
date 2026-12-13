# Air University Library Primo/Alma workflows

AUL support maps Air University Library Primo metadata and resolves Alma
delivery services for public files. The package stores stable metadata
and delivery information locally; signed delivery URLs are refreshed
when needed.

## Usage

``` r
mp_map_primo_collection_page(
  collection_url, provider = NULL, collection_tree = NULL,
  collection_map = NULL, fetch_items = TRUE, page_size = 50,
  max_pages = Inf, base_url = NULL, vid = NULL, inst = NULL, lang = NULL,
  cache_dir = NULL, use_cache = TRUE, refresh = FALSE, timeout = 120,
  sleep = 0
)
mp_map_primo_collection_branch_items(
  collection_url = NULL, collection_page_map = NULL, collection_map = NULL,
  collection_id = NULL, provider = "aul_primo", item_bearing_only = TRUE,
  page_size = 50, max_pages = 1, base_url = NULL, vid = NULL, inst = NULL,
  lang = NULL, cache_dir = NULL, use_cache = TRUE, refresh = FALSE,
  timeout = 120, sleep = 0, continue_on_error = TRUE, verbose = FALSE
)
mp_map_primo_all_collection_items(
  provider = "aul_primo", collection_tree = NULL, collection_map = NULL,
  item_bearing_only = TRUE, page_size = 50, max_pages = Inf,
  partitioned = TRUE, max_results_per_partition = 250, year_min = 0,
  year_max = as.integer(format(Sys.Date(), "%Y")), root_collection_id = NULL,
  root_collection_title = NULL, base_url = NULL, vid = NULL, inst = NULL,
  lang = NULL, cache_dir = NULL, use_cache = TRUE, refresh = FALSE,
  timeout = 120, sleep = 0, continue_on_error = TRUE, verbose = FALSE,
  progress = interactive(), fetcher = NULL
)
```

## Arguments

- collection_url:

  Public Primo `collectionDiscovery` URL.

- provider:

  Primo provider ID. It can be inferred from a recognised URL by the
  page mapper.

- collection_tree, collection_map:

  Optional already fetched collection hierarchy objects.

- fetch_items:

  Whether to retrieve item metadata as well as the hierarchy.

- page_size, max_pages:

  Requested page size and maximum pages per collection. Use one page for
  an initial test.

- base_url, vid, inst, lang:

  Optional overrides for parsed Primo settings.

- cache_dir:

  Directory for raw response caching.

- use_cache, refresh:

  Reuse cached responses or replace them.

- timeout:

  Request timeout in seconds.

- sleep:

  Seconds between requests.

- collection_page_map:

  Optional result from `mp_map_primo_collection_page()`.

- collection_id:

  Optional collection ID when no URL is supplied.

- item_bearing_only:

  Skip hierarchy nodes without direct items.

- continue_on_error:

  Continue other collections after one request fails.

- verbose:

  Whether to print progress.

- partitioned:

  Divide large result sets into bounded date/title queries.

- max_results_per_partition:

  Maximum expected rows in one query partition.

- year_min, year_max:

  Year bounds used to plan partitions.

- root_collection_id, root_collection_title:

  Optional hierarchy root.

- progress:

  Whether to display a text progress bar.

- fetcher:

  Optional test or custom fetch function.

## Value

A mapping list containing collection provenance, item metadata, facets,
page records, and request summaries.

## Main functions

- [`mp_fetch_aul_collection_tree()`](https://tamirlibel.github.io/militaRy_public/reference/aul-primo.md)
  and
  [`mp_flatten_aul_collections()`](https://tamirlibel.github.io/militaRy_public/reference/aul-primo.md)
  map the Primo collection tree.

- [`mp_map_aul_collection_page()`](https://tamirlibel.github.io/militaRy_public/reference/aul-primo.md)
  and
  [`mp_map_aul_collection_branch_items()`](https://tamirlibel.github.io/militaRy_public/reference/aul-primo.md)
  map collection pages and branch item metadata.

- [`mp_prepare_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md),
  [`mp_write_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md),
  and
  [`mp_read_aul_v1()`](https://tamirlibel.github.io/militaRy_public/reference/aul-v1.md)
  provide the stable AUL V1 metadata contract.

- [`mp_download_aul()`](https://tamirlibel.github.io/militaRy_public/reference/aul-downloads.md)
  resolves delivery links, builds queues, and downloads validated public
  files.

## Identity rule

AUL records use Alma MMS IDs with IDs of the form
`mil_aul_primo_alma_mms_id_*`. File rows use Alma file identifiers and
retain their parent publication ID so metadata and files remain
matchable.

## Download rule

AUL downloadability comes from resolved Alma delivery contracts, not
from a generic Primo digital-content flag alone. Restricted/view-only
records remain metadata rows unless a real downloadable file URL is
resolved.
