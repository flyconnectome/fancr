# Return a vector of FANC root ids from diverse inputs

Return a vector of FANC root ids from diverse inputs

## Usage

``` r
fanc_ids(x, integer64 = NA)
```

## Arguments

- x:

  A data.frame, URL or vector of ids

- integer64:

  Whether to return ids as
  [`bit64::integer64`](https://bit64.r-lib.org/reference/bit64-package.html)
  or character vectors. Default value of NA leaves the ids unmodified.

## Value

A vector of ids

## See also

Other fanc-ids:
[`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md),
[`fanc_islatest()`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md),
[`fanc_latestid()`](https://flyconnectome.github.io/fancr/reference/fanc_latestid.md),
[`fanc_leaves()`](https://flyconnectome.github.io/fancr/reference/fanc_leaves.md),
[`fanc_rootid()`](https://flyconnectome.github.io/fancr/reference/fanc_rootid.md),
[`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)

## Examples

``` r
fanc_ids(data.frame(rootid="648518346474360770"))
#> [1] "648518346474360770"
```
