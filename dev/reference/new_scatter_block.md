# Scatter block

The scatter block draws a scatter plot of two columns of a data frame
with [`graphics::plot()`](https://rdrr.io/r/graphics/plot.default.html).
The block class `scatter_block` defines it, and its constructor
`new_scatter_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
scatter_block

new_scatter_block(x, y, block_name = NULL, locked = NA)
```

## Arguments

- x, y:

  Columns to place on respective axes

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `scatter_block` is an object of class `block_class`, and
its constructor `new_scatter_block()` returns a block of that class.

## Details

Mainly for demonstration purposes, this block draws a scatter plot using
[`graphics::plot()`](https://rdrr.io/r/graphics/plot.default.html). In
its current simplistic implementation, apart from axis labels (fixed to
the corresponding column names), no further plotting options are
available and for any "production" application, a more sophisticated
(set of) block(s) for data visualization will most likely be required.

## Block class

The block's data input `data` is checked to be a data frame. Its state
args `x` and `y` have no defaults, so a new block leaves them unset and
is `invalid` until something sets both. Its UI asks R for the input's
columns through the request `columns`. The block's
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method runs the block expression with
[`capture_plot()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md),
so that its result is the plot it draws, which shows through
[`plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md).

## Examples

``` r
new_scatter_block(x = "Time", y = "demand")
#> <scatter_block<block>>
#> Name: "Scatter"
#> Data inputs: "data"
#> Block state:
#>  $ x: chr "Time"
#>  $ y: chr "demand"

res <- evaluate_block(scatter_block, list(x = "Time", y = "demand"),
                      list(data = "a"), list(a = datasets::BOD))
res
#> <block_evaluation> ok
#> Block expression: plot(a[, "Time", drop = TRUE], a[, "demand", drop = TRUE], xlab = "Time", ylab = "demand")
#> Summary: <captured_plot>

plot_output(res$result, info = list(width = 320, height = 240))
#> <plot_output>
#> Properties: "width" and "height"
#> Body: image/png, 5.9 kB
```
