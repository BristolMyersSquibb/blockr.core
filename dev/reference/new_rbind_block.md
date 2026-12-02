# Row-bind block

The row-bind block stacks the rows of any number of data frames, as
[`base::rbind()`](https://rdrr.io/r/base/cbind.html) does. The block
class `rbind_block` defines it, and its constructor `new_rbind_block()`
makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
rbind_block

new_rbind_block(block_name = NULL, locked = NA)
```

## Arguments

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `rbind_block` is an object of class `block_class`, and
its constructor `new_rbind_block()` returns a block of that class.

## Details

Row-wise concatenation of an arbitrary number of `data.frame`s, as
performed by [`base::rbind()`](https://rdrr.io/r/base/cbind.html) is
available as an `rbind_block`. This mainly serves as an example for a
variadic block, which takes its data inputs as `...`.

## Block class

The block is variadic, so it runs once it has one link, and its block
expression binds the upstream blocks in link order, each named by its
link's input, such as `rbind(a, b2 = b)`. It has no state, and its
results show as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_rbind_block()
#> <rbind_block<block>>
#> Name: "Rbind"
#> Indefinite arity
#> Stateless block

evaluate_block(rbind_block, list(), list(... = list("a", "b")),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> ok
#> Block expression: rbind(a, b)
#> Summary: <data.frame> [12 × 2]
```
