# Find the root identifier of a FANC neuron

Find the root identifier of a FANC neuron

## Usage

``` r
fanc_rootid(x, integer64 = FALSE, ...)
```

## Arguments

- x:

  One or more FlyWire segment ids

- integer64:

  Whether to return ids as integer64 type (more compact but a little
  fragile) rather than character (default `FALSE`).

- ...:

  Additional arguments passed to
  [`pbapply::pbsapply`](https://peter.solymos.org/pbapply/reference/pbapply.html)
  and eventually to Python `cv$CloudVolume` object.

## Value

A vector of root ids (by default character)

## See also

`flywire_rootid`

Other fanc-ids:
[`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md),
[`fanc_ids()`](https://flyconnectome.github.io/fancr/reference/fanc_ids.md),
[`fanc_islatest()`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md),
[`fanc_latestid()`](https://flyconnectome.github.io/fancr/reference/fanc_latestid.md),
[`fanc_leaves()`](https://flyconnectome.github.io/fancr/reference/fanc_leaves.md),
[`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)

## Examples

``` r
# \donttest{
fanc_rootid("73186243730767724")
#> [1] "648518346499897667"
# }
```
