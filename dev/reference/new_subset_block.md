# Subset block

The subset block keeps the rows and columns of a data frame that two R
expressions select, as
[`base::subset()`](https://rdrr.io/r/base/subset.html) does. The block
class `subset_block` defines it, and its constructor
`new_subset_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
subset_block

new_subset_block(subset = "", select = "", block_name = NULL, locked = NA)
```

## Arguments

- subset, select:

  Expressions (passed as strings)

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `subset_block` is an object of class `block_class`, and
its constructor `new_subset_block()` returns a block of that class.

## Details

This block allows to perform row and column subsetting on `data.frame`
objects via [`base::subset()`](https://rdrr.io/r/base/subset.html).
Using non-standard evaluation, strings passed as `subset`/`select`
arguments or entered via the UI are parsed into R expressions.

## Block class

The block's data input `data` is checked to be a data frame. Each of its
state args is a string that holds one R expression, which the block
parses with [`base::str2lang()`](https://rdrr.io/r/base/parse.html) and
puts in its block expression as code, or an empty string, which leaves
that argument of [`base::subset()`](https://rdrr.io/r/base/subset.html)
out. A string that does not parse makes the block fail. Its results show
as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_subset_block(subset = "Sepal.Width > 4")
#> <subset_block<block>>
#> Name: "Subset"
#> Data inputs: "data"
#> Block state:
#>  $ subset: chr "Sepal.Width > 4"
#>  $ select: chr ""

evaluate_block(subset_block, list(subset = "Sepal.Width > 4"),
               list(data = "a"), list(a = datasets::iris))
#> <block_evaluation> ok
#> Block expression: subset(a, Sepal.Width > 4)
#> Summary: <data.frame> [3 × 5]
```
