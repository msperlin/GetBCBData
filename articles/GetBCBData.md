# Getting Started with GetBCBData

`GetBCBData` provides an R interface to the Central Bank of Brazil’s
(BCB) official SGS OData v4 API
(<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>).

> **Note**: This vignette is pre-computed so it builds reliably offline
> and on CRAN. To regenerate it locally with fresh data, run
> `knitr::knit("vignettes/GetBCBData.Rmd.orig", output = "vignettes/GetBCBData.Rmd")`.

## 1. Curated popular series

If you want common Brazilian macroeconomic indicators without memorizing
SGS codes, start with
[`gbcbd_common_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_common_series.md):

``` r

library(GetBCBData)

gbcbd_common_series("inflation")
#> # A tibble: 5 × 5
#>      id series_name    category  frequency description                          
#>   <int> <chr>          <chr>     <chr>     <chr>                                
#> 1   433 IPCA Monthly   inflation monthly   Broad National Consumer Price Index …
#> 2 13522 IPCA 12m       inflation monthly   Broad National Consumer Price Index …
#> 3   189 IGP-M Monthly  inflation monthly   General Market Price Index - IGP-M m…
#> 4   190 IGP-DI Monthly inflation monthly   General Price Index - Internal Avail…
#> 5   192 INCC Monthly   inflation monthly   National Construction Cost Index - I…
```

## 2. Searching the BCB-SGS catalog

Use
[`gbcbd_search_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_search_series.md)
to search by text and filter by status, frequency, or recency:

``` r

df_search <- gbcbd_search_series(
  "selic",
  status = "active",
  frequency = "daily",
  max_results = 5,
  be_quiet = TRUE
)
#> Loading required namespace: digest
df_search
#> # A tibble: 3 × 5
#>      id series_name                                  status frequency last_date 
#>   <int> <chr>                                        <chr>  <chr>     <date>    
#> 1    11 Taxa de juros - Selic                        Ativa  Diária    2026-12-14
#> 2   432 Taxa de juros - Meta Selic definida pelo Co… Ativa  Diária    2027-01-27
#> 3  1178 Taxa de juros - Selic anualizada base 252    Ativa  Diária    2026-12-14
```

## 3. Inspecting series metadata

To check whether specific series IDs are active and when they were last
updated without downloading observations, use
[`gbcbd_get_metadata()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_metadata.md):

``` r

gbcbd_get_metadata(c(432, 433, 1), be_quiet = TRUE)
#> # A tibble: 3 × 5
#>      id series_name                                  status frequency last_date 
#>   <int> <chr>                                        <chr>  <chr>     <date>    
#> 1   432 Taxa de juros - Meta Selic definida pelo Co… Ativa  Diária    2027-01-27
#> 2   433 Índice nacional de preços ao consumidor-amp… Ativa  Mensal    2026-11-01
#> 3     1 Taxa de câmbio - Livre - Dólar americano (v… Ativa  Diária    2026-12-14
```

## 4. Downloading time series

Fetch a date range or just the latest `last_n` observations. You can
pass either a named vector of IDs or a data frame returned by
[`gbcbd_common_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_common_series.md)
/
[`gbcbd_search_series()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_search_series.md):

``` r

df_latest <- gbcbd_get_series(
  gbcbd_common_series("exchange_rate"),
  last_n = 5,
  format_data = "wide",
  be_quiet = TRUE
)
df_latest
#> # A tibble: 5 × 3
#>   ref_date   `USD/BRL Sell (PTAX)` `USD/BRL Buy (PTAX)`
#>   <date>                     <dbl>                <dbl>
#> 1 2026-12-08                  5.77                 5.77
#> 2 2026-12-09                  5.69                 5.68
#> 3 2026-12-10                  5.73                 5.73
#> 4 2026-12-11                  5.74                 5.74
#> 5 2026-12-14                  5.77                 5.77
```

## 5. Caching and parallel downloads

By default, responses are cached in a session temporary directory. You
can inspect or clear the cache with
[`gbcbd_cache_info()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_cache_info.md)
and
[`gbcbd_clear_cache()`](https://msperlin.github.io/GetBCBData/reference/gbcbd_clear_cache.md):

``` r

gbcbd_cache_info()
#> # A tibble: 1 × 7
#>   cache_path               exists n_files size_bytes size_mb oldest_file        
#>   <chr>                    <lgl>    <int>      <dbl>   <dbl> <dttm>             
#> 1 /tmp/RtmpyfYXyh/gbcbd_c… TRUE         4       2803  0.0027 2026-12-15 13:47:49
#> # ℹ 1 more variable: newest_file <dttm>
```

For persistent cross-session caching with automatic expiration, set
package options in your `.Rprofile` or script:

``` r

options(
  GetBCBData.cache_path = tools::R_user_dir("GetBCBData", "cache"),
  GetBCBData.cache_max_age = 24 * 3600 # 24 hours
)
```

For large batches of series, install the optional packages `future`,
`furrr`, and `parallelly`, configure a plan, and pass
`do_parallel = TRUE`:

``` r

future::plan(future::multisession, workers = 2)
df_batch <- gbcbd_get_series(gbcbd_common_series("interest_rates"),
                             last_n = 30,
                             do_parallel = TRUE)
```
