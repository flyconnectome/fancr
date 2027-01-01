# BANC

``` r

library(fancr)
library(dplyr)
```

## Introduction

The BANC is a female brain and nerve cord dataset imaged by Wei Lee’s
lab (Minsu Kim and Jasper Phelps). See its
[wiki](https://github.com/jasper-tms/the-BANC-fly-connectome/wiki).
Since the BANC infrastructure is most similar to FANC (the female adult
nerve cord), we have decided to use the *fancr* package to provide some
basic functionality to interact with the BANC dataset.

### with_banc and choose_banc

Like the underlying fafbseg package, fancr has a concept of an active
segmentation.

You can now use `choose_banc` to set the active segmentation to BANC,
which should target most `fanc_` functions to use the BANC. Of course if
you want to use a different dataset (fanc, flywire) you need to remember
to switch back.

A potentially less intrusive approach uses
[`with_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
to temporarily switch the default segmentation to the BANC, run your
code, and then switch back again. Just wrap `flywire_.*` or `fanc_.*`
functions with this to target them at the BANC.

``` r

# supervoxel id to root id
with_banc(fafbseg::flywire_rootid('76071705504180616'))
#> [1] "720575941419638044"
```

is this id up to date?

``` r

with_banc(fafbseg::flywire_islatest('720575941472355131'))
#> [1] FALSE
```

Find up to date root id

``` r

with_banc(fafbseg::flywire_latestid('720575941472355131'))
#> [1] "720575941419638044"
```

### CAVE tables

``` r

cell_info=banc_cave_query('cell_info')
cell_info %>%
  filter(tag2=='anterior-posterior projection pattern') %>%
  count(tag)
#> # A tibble: 2 × 2
#>   tag            n
#>   <chr>      <int>
#> 1 ascending   2180
#> 2 descending  1277
```

Or we can just request a specific tag type

``` r

nc=banc_cave_query('cell_info', 
                   filter_in_dict = list(tag2='anterior-posterior projection pattern'))
nrow(nc)
#> [1] 3457
```

### L2 skeletons and dotprops

BANC is already set up with an L2 cache which can be used to get rapid
neuron skeletons.

``` r

n=with_banc(fanc_read_l2skel("720575941552483585"))
#> Default dataset set to "brain_and_nerve_cord".
plot(n)
```

![](BANC_files/figure-html/unnamed-chunk-7-1.png)

Similarly we can make “dotprops” objects suitable for NBLAST.

``` r

ids <- with_banc(flywire_rootid(c("76070056370827492", "76142074315307608", "76142074315367069")))
dps=with_banc(read_l2dp(ids))
#> Default dataset set to "brain_and_nerve_cord".
plot(dps)
```

![](BANC_files/figure-html/unnamed-chunk-8-1.png)

``` r

library(nat.nblast)
aba=nblast_allbyall(dps)
hc=nhclust(scoremat = aba)
#> The "ward" method has been renamed to "ward.D"; note new "ward.D2"
plot(hc)
```

![](BANC_files/figure-html/unnamed-chunk-9-1.png)

## Using multiple datasets

If you use
[`choose_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
to set BANC as the default dataset, then don’t forget to use
[`choose_fanc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
or
[`fafbseg::choose_segmentation()`](https://rdrr.io/pkg/fafbseg/man/choose_segmentation.html)
to switch to a different active segmentation.

If you expect to switch between multiple datasets in a session, we
recommend avoiding the
[`choose_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)
function since this will cause all `fanc_.*` functions to target BANC.
Instead you can use
[`with_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md)

``` r

with_banc(fanc_rootid(c("76070056370827492", "76142074315307608", "76142074315367069")))
```

This does mean a bit more typing but it will probably avoid problems.

Note that you do opti to use
[`choose_banc()`](https://flyconnectome.github.io/fancr/reference/choose_fanc.md),
then you can use `with_fanc` to ensure that any fanc function indeed
targets FANC.

``` r

choose_banc()
# a banc supervoxel id
fanc_rootid("76070056370827492")
#> [1] "720575941469156694"
# a fanc supervoxel id
with_fanc(fanc_rootid("73186243730767724"))
#> [1] "648518346499897667"
```
