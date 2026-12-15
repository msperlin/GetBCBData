## Version 0.9.7  (2026-12-15)

- added `gbcbd_get_metadata()` to fetch BCB-SGS series metadata by ID without downloading observations
- added `gbcbd_common_series()` with a curated catalog of 23 popular Brazilian macroeconomic and financial series
- added `status`, `frequency`, and `updated_since` filters to `gbcbd_search_series()`, and made `search_text` optional when other filters are supplied
- added `last_n` argument to `gbcbd_get_series()` to fetch the latest N observations ordered chronologically
- `gbcbd_get_series()` and `gbcbd_get_metadata()` now accept a data frame with an `id` column (e.g., output from `gbcbd_search_series()` or `gbcbd_common_series()`)
- added duplicate and blank series-name guards in `gbcbd_get_series()` (especially for wide format)
- added cache management helpers `gbcbd_cache_info()` and `gbcbd_clear_cache()`, `cache_max_age` TTL support, and `GetBCBData.cache_path` / `GetBCBData.cache_max_age` / `GetBCBData.timeout` options
- unified HTTP fetching with exponential backoff retries and configurable timeouts across all OData endpoints
- moved `future`, `furrr`, and `parallelly` from `Imports` to `Suggests` for a lighter default install
- added offline mocked unit tests, a pre-computed vignette, and a `pkgdown` site configuration

## Version 0.9.6  (2026-12-15)

- migrated gbcbd_get_series() and gbcbd_search_series() to the new BCB-SGS
  OData v4 API (<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>,
  Comunicado BCB 46.468)
- replaced 10-year date chunking with OData $skip pagination
- updated gbcbd_search_series() output columns to match OData /Series
  (id, series_name, status, frequency, last_date)
- dropped unused 'xml2' dependency from DESCRIPTION

## Version 0.9.5  (2026-10-05)

- removed the package vignette, which relied on a live call to the BCB API and
  caused intermittent CRAN check errors ('from' must be a finite number) when
  the service was unreachable while re-building vignettes
- dropped 'VignetteBuilder' from DESCRIPTION accordingly

## Version 0.9.4  (2026-09-20)

- added new function gbcbd_search_series() to search the BCB-SGS catalog by text
- added 'xml2' dependency to parse the BCB-SGS search results
- the search supports caching (use_memoise/cache_path) and pagination (max_results)

## Version 0.9.3  (2026-09-20)

- renamed function arguments and internal variables to snake_case
- old dot-case argument names (first.date, format.data, etc.) still work as deprecated aliases, with a warning
- renamed output columns to snake_case: ref_date, id_num and series_name (breaking change)
- updated documentation, README and vignette

## Version 0.9.2  (2026-09-20)

- fixed wide format output when a requested series fails (columns are now consistent with successful calls)
- fixed duplicated/zero-length period when the queried date span is a multiple of the sequential interval
- made the sequential-fetching threshold consistent with the documented 10-year API limit
- cleaned up query_api retry loop and suppressed HTTP warnings before retrying
- be.quiet is now respected in the per-series helper; fetch failures are reported instead of a misleading success message
- strengthened argument validation (id, dates and logical arguments)
- removed unused 'utils' dependency
- test suite cleanup (removed duplicated tests, added regression tests)

## Version 0.9.1  (2026-02-02)

- now using parallelly::availableCores() (fixes #12)
- now using  future::nbrOfWorkers()
- other code improvements
 
## Version 0.9.0  (2025-04-22)

- added new sequential method for querying with diff_year < 10 years (this fixes #11)


## Version 0.8.0  (2025-03-07)

- Fixed bcb url to https
- fixed  example of main function gbcbd_get_series()
- added time difference control for any request with diff year > 10 (the api blocks such requests..)

## Version 0.7.0  (2022-06-07)

- Fixed cran notes by removing some of unnecessary packages.

## Version 0.6  (2021-03-15)

- Fixed issue with memoise package

## Version 0.5  (2019-04-15)

- First release
