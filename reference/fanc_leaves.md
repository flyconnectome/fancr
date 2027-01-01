# Find the supervoxel identifiers of a FANC neuron

Find the supervoxel identifiers of a FANC neuron

## Usage

``` r
fanc_leaves(x, integer64 = TRUE, ...)
```

## Arguments

- x:

  One or more FlyWire segment ids

- integer64:

  Whether to return ids as integer64 type (the default, more compact but
  a little fragile) rather than character (when `FALSE`).

- ...:

  additional arguments passed to `flywire_leaves`

## Value

A vector of supervoxel ids

## See also

`flywire_leaves`

Other fanc-ids:
[`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md),
[`fanc_ids()`](https://flyconnectome.github.io/fancr/reference/fanc_ids.md),
[`fanc_islatest()`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md),
[`fanc_latestid()`](https://flyconnectome.github.io/fancr/reference/fanc_latestid.md),
[`fanc_rootid()`](https://flyconnectome.github.io/fancr/reference/fanc_rootid.md),
[`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)

## Examples

``` r
if (FALSE) { # \dontrun{
svids=fanc_leaves("648518346482929060")
head(svids)
} # }
```
