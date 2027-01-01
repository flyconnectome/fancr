# Simplified tissue surface of BANC

This is unsymmetrical and not normalized version of the mesh. It is
calibrated in nm. See `data-raw/BANC.R` for details of how it was
generated.

## Usage

``` r
BANC.surf
```

## Format

An object of class `hxsurf` (inherits from `list`) of length 4.

## Examples

``` r
if (FALSE) { # \dontrun{
# Depends on nat
library(nat)
wire3d(BANC.surf, col='grey')
} # }
```
