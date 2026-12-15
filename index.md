## Motivation

The Central Bank of Brazil (BCB) offers access to its SGS system
(sistema gerenciador de series temporais) through an official OData v4
API ([portal](https://www3.bcb.gov.br/sgspub/), [API
docs](https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html)).

Package `GetBCBData` offers an R interface to the API with:

- Caching via `memoise`, optional TTL (`cache_max_age`), and cache
  inspection/cleanup helpers
  ([`gbcbd_cache_info()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_cache_info.md),
  [`gbcbd_clear_cache()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_clear_cache.md));
- Catalog search with status, frequency, and recency filters
  ([`gbcbd_search_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_search_series.md)),
  metadata lookup
  ([`gbcbd_get_metadata()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_metadata.md)),
  and a curated list of popular macro series
  ([`gbcbd_common_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_common_series.md));
- Quick retrieval of the latest *N* observations (`last_n`) and direct
  piping of search/catalog tibbles into
  [`gbcbd_get_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_series.md);
- Optional parallel downloading with `future`/`furrr`
  (`do_parallel = TRUE`);
- Resilient HTTP retries and internal error handling when individual
  series fail.

## Installation

``` r

# CRAN (official release)
install.packages('GetBCBData')

# GitHub (dev version)
devtools::install_github('msperlin/GetBCBData')
```

## Quick examples

``` r

library(GetBCBData)
library(ggplot2)

# Fetch Selic target rate (id = 432)
my_id <- c('Selic' = 432)
df_bcb <- gbcbd_get_series(my_id, cache_path = tempdir())

# Or fetch just the latest 12 observations for curated inflation series
df_infl <- gbcbd_get_series(gbcbd_common_series('inflation'), last_n = 12)

# Search the catalog with filters
df_search <- gbcbd_search_series('selic', status = 'active', frequency = 'daily')

# Inspect metadata without downloading observations
gbcbd_get_metadata(c(432, 433, 1))
```
