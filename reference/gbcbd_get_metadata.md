# Fetches metadata for BCB-SGS series by ID

Queries the BCB-SGS OData `/Series` endpoint
(\<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html\>) to
retrieve metadata (series name, status, frequency, and date of latest
observation) for one or more series IDs without downloading time-series
values.

## Usage

``` r
gbcbd_get_metadata(
  id,
  be_quiet = FALSE,
  use_memoise = TRUE,
  cache_path = gbcbd_get_default_cache_folder(),
  cache_max_age = gbcbd_get_default_cache_max_age()
)
```

## Arguments

- id:

  Vector of BCB-SGS series IDs (e.g. `c(432, 433)`) or a data.frame
  containing an `id` column.

- be_quiet:

  Logical. Should status messages be suppressed? Defaults to `FALSE`.

- use_memoise:

  Logical. Should responses be cached using `memoise`? Defaults to
  `TRUE`.

- cache_path:

  Path to save cache files. Defaults to
  `getOption('GetBCBData.cache_path')` or a temporary directory.

- cache_max_age:

  Maximum age of cached entries in seconds. Defaults to
  `getOption('GetBCBData.cache_max_age', Inf)`.

## Value

A tibble with columns `id`, `series_name`, `status`, `frequency`, and
`last_date`, ordered to match the requested `id`s. IDs not found in the
catalog are omitted (with a warning unless `be_quiet = TRUE`).

## Examples

``` r
if (FALSE) { # \dontrun{
gbcbd_get_metadata(c(432, 433, 1))
} # }
```
