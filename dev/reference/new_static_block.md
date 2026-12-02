# Static block

The static block evaluates one R expression, given as a string, such as
`"datasets::iris"`, for its result. The block class `static_block`
defines it, and its constructor `new_static_block()` makes a block of
the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
static_block

new_static_block(expression, block_name = NULL, locked = NA)
```

## Arguments

- expression:

  An R expression as a string

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `static_block` is an object of class `block_class`, and
its constructor `new_static_block()` returns a block of that class.

## Details

Mainly useful for testing and examples, this block returns what an R
expression evaluates to, such as a dataset. It holds the expression and
not the data, so its code reproduces the data wherever the expression
can be evaluated.

## Block class

The block has no data inputs. Its state arg `expression` holds the
expression as a string, which `expr` parses with
[`base::str2lang()`](https://rdrr.io/r/base/parse.html). So the
constructor fails on a string that does not parse, and on anything but a
string, such as a data frame. The block's module draws nothing, and its
results show as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_static_block("datasets::iris")
#> <static_block<block>>
#> Name: "Static"
#> No data inputs
#> Block state:
#>  $ expression: chr "datasets::iris"

evaluate_block(static_block, list(expression = "utils::head(datasets::BOD)"))
#> <block_evaluation> ok
#> Block expression: utils::head(datasets::BOD)
#> Summary: <data.frame> [6 × 2]

try(new_static_block(datasets::iris))
#> Error in blockr_abort("The static block takes an R expression as a string, such as ",  : 
#>   The static block takes an R expression as a string, such as "datasets::iris".
```
