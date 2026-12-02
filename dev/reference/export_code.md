# Utilities for code export

A script holds each block expression assigned to its block id. Since
every block expression holds the ids of the blocks upstream of it (see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)),
`export_code()` needs no board: it assigns each block expression to its
block id, in the order its caller gives, which puts every block after
those it reads where the caller passes them in topological order, as
[`topo_sort()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/topo_sort.md)
gives it.

## Usage

``` r
export_code(x)
```

## Arguments

- x:

  Block expressions, a list named by block id

## Value

A list of calls, each assigning a block expression to its block id,
named by block id.

## Examples

``` r
export_code(
  list(
    a = quote(datasets::BOD),
    b = quote(utils::head(a, n = 3L))
  )
)
#> $a
#> a <- datasets::BOD
#> 
#> $b
#> b <- utils::head(a, n = 3L)
#> 
```
