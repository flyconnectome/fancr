# Find the latest id for a FANC root id

Find the latest id for a FANC root id

## Usage

``` r
fanc_latestid(
  rootid,
  timestamp = NULL,
  version = NULL,
  sample = 1000L,
  cloudvolume.url = NULL,
  Verbose = FALSE,
  ...
)
```

## Arguments

- rootid:

  One ore more FlyWire rootids defining a segment (in any form
  interpretable by
  [`ngl_segments`](https://rdrr.io/pkg/fafbseg/man/ngl_segments.html))

- timestamp:

  An optional timestamp as a string or POSIXct, interpreted as UTC when
  no timezone is specified.

- version:

  An optional CAVE materialisation version number. See details and
  examples.

- sample:

  An absolute or fractional number of supervoxel ids to map to rootids
  or `FALSE` (see details).

- cloudvolume.url:

  URL for CloudVolume to fetch segmentation image data. The default
  value of NULL chooses the flywire production segmentation dataset.

- Verbose:

  When set to `TRUE` prints information about what fraction of

- ...:

  Additional arguments passed to `flywire_latestid`

## See also

[`fanc_islatest`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md)

Other fanc-ids:
[`fanc_cellid_from_segid()`](https://flyconnectome.github.io/fancr/reference/fanc_cellid_from_segid.md),
[`fanc_ids()`](https://flyconnectome.github.io/fancr/reference/fanc_ids.md),
[`fanc_islatest()`](https://flyconnectome.github.io/fancr/reference/fanc_islatest.md),
[`fanc_leaves()`](https://flyconnectome.github.io/fancr/reference/fanc_leaves.md),
[`fanc_rootid()`](https://flyconnectome.github.io/fancr/reference/fanc_rootid.md),
[`fanc_xyz2id()`](https://flyconnectome.github.io/fancr/reference/fanc_xyz2id.md)

## Examples

``` r
if (FALSE) { # \dontrun{
fanc_latestid("648518346473954669")
# the latest materialisation version
fanc_latestid("648518346486614449", version='latest')
# up to the second
fanc_latestid("648518346486614449", timestamp='now')
} # }
```
