# Check if a FANC root id is up to date

Check if a FANC root id is up to date

## Usage

``` r
fanc_islatest(x, timestamp = NULL, ...)
```

## Arguments

- x:

  FlyWire rootids in any format understandable to
  [`ngl_segments`](https://rdrr.io/pkg/fafbseg/man/ngl_segments.html)
  including as `integer64`

- timestamp:

  (optional) argument to set an endpoint - edits after this time will be
  ignored (see details).

- ...:

  Additional arguments passed to `flywire_islatest`

## See also

Other fanc-ids:
[`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md),
[`fanc_ids()`](https://flyconnectome.github.io/fancr/reference/fanc_ids.md),
[`fanc_latestid()`](https://flyconnectome.github.io/fancr/reference/fanc_latestid.md),
[`fanc_leaves()`](https://flyconnectome.github.io/fancr/reference/fanc_leaves.md),
[`fanc_rootid()`](https://flyconnectome.github.io/fancr/reference/fanc_rootid.md),
[`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)

## Examples

``` r
fanc_islatest("648518346473954669")
#> [1] FALSE
```
