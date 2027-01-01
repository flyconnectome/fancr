# Read one or more FANC neuron meshes

Read one or more FANC neuron meshes

## Usage

``` r
read_fanc_meshes(ids, savedir = NULL, format = c("ply", "obj"), ...)
```

## Arguments

- ids:

  One or more root ids

- savedir:

  An optional location to save downloaded meshes. This acts as a simple
  but effective cache since flywire neurons change id whenever they are
  edited.

- format:

  whether to save meshes in Wavefront obj or Stanford poly format. obj
  is the default but ply is a simpler and more compact format.

- ...:

  Additional arguments passed to
  [`fafbseg::read_cloudvolume_meshes`](https://rdrr.io/pkg/fafbseg/man/read_cloudvolume_meshes.html)

## Value

A [`neuronlist`](https://rdrr.io/pkg/nat/man/neuronlist.html) containing
one or more `mesh3d` objects. See
`nat::`[`read.neurons`](https://rdrr.io/pkg/nat/man/read.neurons.html)
for details.

## See also

[`fafbseg::read_cloudvolume_meshes`](https://rdrr.io/pkg/fafbseg/man/read_cloudvolume_meshes.html)

## Examples

``` r
# \donttest{
read_fanc_meshes("648518346482929060")
#>   downloading meshes
#>   parsing downloaded meshes
#> 'neuronlist' containing 1 'mesh3d' object and 'data.frame' with 0 vars [8.7 MB]
# }
```
