# Merge block

The merge block joins two data frames on a set of columns, as
[`base::merge()`](https://rdrr.io/r/base/merge.html) does. The block
class `merge_block` defines it, and its constructor `new_merge_block()`
makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
merge_block

new_merge_block(
  by,
  all_x = FALSE,
  all_y = FALSE,
  block_name = NULL,
  locked = NA
)
```

## Arguments

- by:

  Column(s) to join on

- all_x, all_y:

  Join type, see [`base::merge()`](https://rdrr.io/r/base/merge.html)

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `merge_block` is an object of class `block_class`, and
its constructor `new_merge_block()` returns a block of that class.

## Details

Joining together two `data.frame`s, based on a set of index columns,
using [`base::merge()`](https://rdrr.io/r/base/merge.html) is available
as `merge_block`. Depending on values passed as `all_x`/`all_y` the
result will correspond to an "inner", "outer", "left" or "right" join.
See [`base::merge()`](https://rdrr.io/r/base/merge.html) for details.
This block class serves as an example for a transform block that takes
exactly two data inputs `x` and `y` to produce a single `data.frame` as
output.

## Block class

The block's data inputs `x` and `y` are checked to be data frames. Its
state arg `by` has no default, so a new block leaves it unset and is
`invalid` until something sets it, as it is when `by` names no column.
Its UI asks R for the columns its inputs share through the request
`shared`, and its results show as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_merge_block(by = "Time")
#> <merge_block<block>>
#> Name: "Merge"
#> Data inputs: "x" and "y"
#> Block state:
#>  $ by   : chr "Time"
#>  $ all_x: logi FALSE
#>  $ all_y: logi FALSE

evaluate_block(merge_block, list(by = "Time"), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> ok
#> Block expression: merge(a, b, by = "Time", all.x = FALSE, all.y = FALSE)
#> Summary: <data.frame> [6 × 3]

run_block_request(merge_block, "shared",
                  list(x = datasets::BOD, y = datasets::BOD))
#> [1] "Time"   "demand"
```
