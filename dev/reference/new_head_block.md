# Head block

The head block keeps the first or last `n` rows of a data frame, as
[`utils::head()`](https://rdrr.io/r/utils/head.html) and
[`utils::tail()`](https://rdrr.io/r/utils/head.html) do. The block class
`head_block` defines it, and its constructor `new_head_block()` makes a
block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
head_block

new_head_block(
  n = 6L,
  direction = c("head", "tail"),
  block_name = NULL,
  locked = NA
)
```

## Arguments

- n:

  Number of rows

- direction:

  Either "head" or "tail"

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `head_block` is an object of class `block_class`, and
its constructor `new_head_block()` returns a block of that class.

## Details

Row-subsetting the first or last `n` rows of a `data.frame` (as provided
by [`utils::head()`](https://rdrr.io/r/utils/head.html) and
[`utils::tail()`](https://rdrr.io/r/utils/head.html)) is implemented as
`head_block`. This is an example of a block that takes a single
`data.frame` as input and produces a single `data.frame` as output.

## Block class

The block's data input `data` is checked to be a data frame. Its UI asks
R for the number of rows of that input through the request `n_max`,
which is the maximum of its numeric input, and its results show as a
table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_head_block(n = 10L, direction = "tail")
#> <head_block<block>>
#> Name: "Head"
#> Data inputs: "data"
#> Block state:
#>  $ n        : int 10
#>  $ direction: chr "tail"

evaluate_block(head_block, list(n = 3L), list(data = "a"),
               list(a = datasets::iris))
#> <block_evaluation> ok
#> Block expression: utils::head(a, n = 3L)
#> Summary: <data.frame> [3 × 5]

run_block_request(head_block, "n_max", list(data = datasets::iris))
#> [1] 150
```
