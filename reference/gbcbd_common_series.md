# Curated catalog of popular BCB-SGS macroeconomic and financial series

Returns a tibble of widely used Brazilian macroeconomic and financial
time series from the Central Bank of Brazil (BCB-SGS), organized by
category. The returned tibble contains `id` and `series_name` columns,
so it can be passed directly to
[`gbcbd_get_series`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_series.md)
or
[`gbcbd_get_metadata`](https://msperlin.github.io/GetBCBData/reference/gbcbd_get_metadata.md).

## Usage

``` r
gbcbd_common_series(category = NULL)
```

## Arguments

- category:

  Optional character vector of categories to filter by
  (case-insensitive). Available categories: `'interest_rates'`,
  `'inflation'`, `'exchange_rate'`, `'activity'`, `'fiscal'`,
  `'external'`, and `'labor'`. Use `NULL` (default) to return all
  series.

## Value

A tibble with columns `id` (integer), `series_name` (character),
`category` (character), `frequency` (character), and `description`
(character).

## Examples

``` r
gbcbd_common_series()
#> # A tibble: 23 × 5
#>       id series_name      category       frequency description                  
#>    <int> <chr>            <chr>          <chr>     <chr>                        
#>  1   432 Selic Target     interest_rates daily     Selic target interest rate d…
#>  2    11 Selic Daily      interest_rates daily     Effective Selic daily intere…
#>  3  4390 Selic Monthly    interest_rates monthly   Selic interest rate accumula…
#>  4  4189 Selic Annualized interest_rates monthly   Selic interest rate accumula…
#>  5    12 CDI Daily        interest_rates daily     CDI interbank deposit daily …
#>  6  4391 CDI Monthly      interest_rates monthly   CDI interbank deposit rate a…
#>  7   433 IPCA Monthly     inflation      monthly   Broad National Consumer Pric…
#>  8 13522 IPCA 12m         inflation      monthly   Broad National Consumer Pric…
#>  9   189 IGP-M Monthly    inflation      monthly   General Market Price Index -…
#> 10   190 IGP-DI Monthly   inflation      monthly   General Price Index - Intern…
#> # ℹ 13 more rows
gbcbd_common_series('inflation')
#> # A tibble: 5 × 5
#>      id series_name    category  frequency description                          
#>   <int> <chr>          <chr>     <chr>     <chr>                                
#> 1   433 IPCA Monthly   inflation monthly   Broad National Consumer Price Index …
#> 2 13522 IPCA 12m       inflation monthly   Broad National Consumer Price Index …
#> 3   189 IGP-M Monthly  inflation monthly   General Market Price Index - IGP-M m…
#> 4   190 IGP-DI Monthly inflation monthly   General Price Index - Internal Avail…
#> 5   192 INCC Monthly   inflation monthly   National Construction Cost Index - I…

if (FALSE) { # \dontrun{
# Fetch the latest 12 observations for all curated inflation series
gbcbd_get_series(gbcbd_common_series('inflation'), last_n = 12)
} # }
```
