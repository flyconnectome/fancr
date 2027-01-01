# Return a sample Neuroglancer scene URL for FANC dataset

Return a sample Neuroglancer scene URL for FANC dataset

## Usage

``` r
fanc_scene(ids = NULL, open = FALSE)
```

## Arguments

- ids:

  A set of root ids to include in the scene. Can also be a data.frame.

- open:

  Whether to open the URL in your browser (see
  [`browseURL`](https://rdrr.io/r/utils/browseURL.html))

## Value

A character vector containing a single Neuroglancer URL (invisibly when
`open=TRUE`).

## Details

See [FANC
slack](https://fanc-reconstruction.slack.com/archives/C01RZP5JH9C/p1616522511001900)
for details.

## Examples

``` r
if (FALSE) { # \dontrun{
browseURL(fanc_scene())
fanc_scene(open=T)
fanc_scene("648518346498254576", open=T)
} # }
```
