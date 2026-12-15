# Imports time series data from BCB-SGS System (Banco Central do Brasil, sistema de series temporais)

Using BCB's official OData API
(\<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html\>), this
function downloads data for a specific set of ids and dates (or the
latest `last_n` observations). The main advantage is the use of caching
and optional parallel computing for fast operations. You can search for
available series using
[`gbcbd_search_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_search_series.md),
browse popular series with
[`gbcbd_common_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_common_series.md),
or inspect metadata with
[`gbcbd_get_metadata`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_metadata.md).

## Usage

``` r
gbcbd_get_series(
  id,
  first_date = Sys.Date() - 5 * 365,
  last_date = Sys.Date(),
  last_n = NULL,
  format_data = "long",
  be_quiet = FALSE,
  use_memoise = TRUE,
  cache_path = gbcbd_get_default_cache_folder(),
  cache_max_age = gbcbd_get_default_cache_max_age(),
  do_parallel = FALSE,
  first.date = NULL,
  last.date = NULL,
  format.data = NULL,
  be.quiet = NULL,
  use.memoise = NULL,
  cache.path = NULL,
  do.parallel = NULL
)
```

## Arguments

- id:

  Id of time series. Accepts either a numeric/character vector (the
  names set the series names in the output, e.g. `c('SELIC' = 11)`) or a
  `data.frame` containing an `id` column (and optional `series_name`
  column), such as the output of
  [`gbcbd_search_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_search_series.md)
  or
  [`gbcbd_common_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_common_series.md).

- first_date:

  First date of time series (ignored when `last_n` is provided).

- last_date:

  Last date of time series (ignored when `last_n` is provided).

- last_n:

  Optional positive integer. When provided, fetches the latest `last_n`
  observations for each series (ordered chronologically) without needing
  to specify `first_date`/`last_date`.

- format_data:

  The format of the datasets - `'long'` (default, series stacked by
  rows) or `'wide'` (series as separate columns).

- be_quiet:

  Logical. Should functions output messages to screen? - FALSE (default)
  or TRUE

- use_memoise:

  Logical. Sets the use of caching system - TRUE (default) or FALSE

- cache_path:

  Path to save cache files. Defaults to
  `getOption('GetBCBData.cache_path')` or a temporary directory.

- cache_max_age:

  Maximum age of cached entries in seconds. Defaults to
  `getOption('GetBCBData.cache_max_age', Inf)`.

- do_parallel:

  Logical for parallel data importation - FALSE (default). Requires the
  suggested packages `future`, `furrr`, and `parallelly`.

- first.date:

  Deprecated. Use `first_date` instead.

- last.date:

  Deprecated. Use `last_date` instead.

- format.data:

  Deprecated. Use `format_data` instead.

- be.quiet:

  Deprecated. Use `be_quiet` instead.

- use.memoise:

  Deprecated. Use `use_memoise` instead.

- cache.path:

  Deprecated. Use `cache_path` instead.

- do.parallel:

  Deprecated. Use `do_parallel` instead.

## Value

A tibble with the requested datasets

## Examples

``` r

if (FALSE) { # \dontrun{
my_id <- c('Selic Rate' = 432)
df <- gbcbd_get_series(my_id, cache_path = tempdir())

# Fetch only the latest 10 observations
df_latest <- gbcbd_get_series(my_id, last_n = 10)

# Pipe directly from gbcbd_common_series() or gbcbd_search_series()
df_infl <- gbcbd_get_series(gbcbd_common_series('inflation'), last_n = 12)
} # }
```
