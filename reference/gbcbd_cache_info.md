# Inspects the GetBCBData cache directory

Reports the path, file count, total size, and modification timestamps of
cached responses stored by `GetBCBData`.

## Usage

``` r
gbcbd_cache_info(cache_path = gbcbd_get_default_cache_folder())
```

## Arguments

- cache_path:

  Path to the cache folder. Defaults to
  `getOption('GetBCBData.cache_path')` or a temporary directory.

## Value

A one-row tibble with columns `cache_path`, `exists`, `n_files`,
`size_bytes`, `size_mb`, `oldest_file`, and `newest_file`.

## Details

To use a persistent cross-session cache, set
`options(GetBCBData.cache_path = tools::R_user_dir('GetBCBData', 'cache'))`.

## Examples

``` r
gbcbd_cache_info()
#> # A tibble: 1 × 7
#>   cache_path               exists n_files size_bytes size_mb oldest_file
#>   <chr>                    <lgl>    <int>      <dbl>   <dbl> <dttm>     
#> 1 /tmp/Rtmp4rT78s/gbcbd_c… FALSE        0          0       0 NA         
#> # ℹ 1 more variable: newest_file <dttm>
```
