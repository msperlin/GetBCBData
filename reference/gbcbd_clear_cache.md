# Clears the GetBCBData cache directory

Deletes cached files from `cache_path` and resets internal memoised
function handles.

## Usage

``` r
gbcbd_clear_cache(
  cache_path = gbcbd_get_default_cache_folder(),
  be_quiet = FALSE
)
```

## Arguments

- cache_path:

  Path to the cache folder. Defaults to
  `getOption('GetBCBData.cache_path')` or a temporary directory.

- be_quiet:

  Logical. Should status messages be suppressed? Defaults to `FALSE`.

## Value

Invisibly returns the number of removed cache files (integer).

## Examples

``` r
gbcbd_clear_cache(cache_path = file.path(tempdir(), 'gbcbd_example_cache'))
#> ℹ Cache directory '/tmp/Rtmp4rT78s/gbcbd_example_cache' was already empty.
```
