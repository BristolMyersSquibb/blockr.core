# Fixed block

The fixed block applies a fixed transformation, R code that refers to
its data input as `data`, given as a string, such as
`"utils::head(data, 3)"`. The block class `fixed_block` defines it, and
its constructor `new_fixed_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
fixed_block

new_fixed_block(expr, block_name = NULL, locked = NA)
```

## Arguments

- expr:

  R code as a string

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `fixed_block` is an object of class `block_class`, and
its constructor `new_fixed_block()` returns a block of that class.

## Details

Mainly useful for testing and examples, this block applies a fixed
transformation to its data input. No UI elements are exposed and the
transformation consequently cannot be parametrized.

## Block class

The block's state arg `expr` holds the code as a string, which `expr`
parses with [`base::str2lang()`](https://rdrr.io/r/base/parse.html), so
that the constructor fails on a string that does not parse and on
anything but a string. The code writes the data input bare, so the block
expression calls a function of `data` with the upstream block's ID, as
`(function(data) utils::head(data, 3))(data = a)` (see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)).
Its module draws nothing, and its results show as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_fixed_block("utils::head(data, 3)")
#> <fixed_block<block>>
#> Name: "Fixed"
#> Data inputs: "data"
#> Block state:
#>  $ expr: chr "utils::head(data, 3)"

evaluate_block(fixed_block, list(expr = "utils::head(data, 3)"),
               list(data = "a"), list(a = datasets::iris))
#> <block_evaluation> ok
#> Block expression: (function(data) utils::head(data, 3))(data = a)
#> Summary: <data.frame> [3 × 5]
```
