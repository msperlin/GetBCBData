# Searches BCB-SGS series by text and metadata filters

Searches the BCB-SGS catalog (sistema gerenciador de series temporais)
using the official BCB-SGS OData API
(\<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html\>). Results
can be filtered by name text, status (active/inactive), frequency, and
date of latest observation. The returned tibble can be passed directly
to
[`gbcbd_get_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_series.md).

## Usage

``` r
gbcbd_search_series(
  search_text = NULL,
  max_results = 100,
  status = "all",
  frequency = NULL,
  updated_since = NULL,
  be_quiet = FALSE,
  use_memoise = TRUE,
  cache_path = gbcbd_get_default_cache_folder(),
  cache_max_age = gbcbd_get_default_cache_max_age()
)
```

## Arguments

- search_text:

  A single string with the text to search for (e.g. `'selic'`), or
  `NULL` to filter only by `frequency`, `updated_since`, or `status`.

- max_results:

  Maximum number of series to return. Use `Inf` for no limit.

- status:

  Filter by series status: `'all'` (default), `'active'`, or
  `'inactive'`.

- frequency:

  Optional frequency filter. Accepts English or Portuguese names
  (case-insensitive): `'daily'` (`'Diaria'`), `'weekly'` (`'Semanal'`),
  `'monthly'` (`'Mensal'`), `'quarterly'` (`'Trimestral'`), `'annual'`
  (`'Anual'`), or `'decennial'` (`'Decenal'`).

- updated_since:

  Optional `Date` or `'YYYY-MM-DD'` string. Returns only series with
  `last_date >= updated_since`.

- be_quiet:

  Logical. Should functions output messages to screen? - FALSE (default)
  or TRUE

- use_memoise:

  Logical. Sets the use of caching system - TRUE (default) or FALSE

- cache_path:

  Path to save cache files - defaults to
  `getOption('GetBCBData.cache_path')` or a temporary directory.

- cache_max_age:

  Maximum age of cached entries in seconds. Defaults to
  `getOption('GetBCBData.cache_max_age', Inf)`.

## Value

A tibble with the columns `id`, `series_name`, `status`, `frequency` and
`last_date`. Returns zero rows when nothing matches.

## Examples

``` r

if (FALSE) { # \dontrun{
df_search <- gbcbd_search_series('selic', status = 'active', frequency = 'daily')
print(df_search)

# pass search results directly to gbcbd_get_series()
df_series <- gbcbd_get_series(df_search[1, ], last_n = 10)
} # }
```
