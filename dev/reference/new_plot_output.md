# Plot outputs

A plot output shows a plot as a PNG image. The image travels as the
output's binary body, and the output gives the size the plot was drawn
at, in CSS pixels. The constructor `new_plot_output()` makes one. The
output family `plot_output()` makes one from a result, by the result's
class, which a block class names in its `output` property (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
It draws the plot at the size that `info` gives, at its pixel ratio.
Where the thematic package is installed, it draws with the colors and
the font that `info` gives, so that the plot follows the page's theme. A
change of theme then draws the plot again, without evaluating the block
again.

## Usage

``` r
new_plot_output(body, width, height, ..., class = character())

plot_output(result, options = list(), info = list(), params = list(), ...)

# S3 method for class 'ggplot'
plot_output(result, options = list(), info = list(), params = list(), ...)

# S3 method for class 'captured_plot'
plot_output(result, options = list(), info = list(), params = list(), ...)

capture_plot(expr, env)
```

## Arguments

- body:

  The plot's PNG, as a reply body made by
  [`new_reply_body()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)

- width, height:

  The size the plot was drawn at, in CSS pixels

- ...:

  For `new_plot_output()`, further properties, which a subclass adds,
  and otherwise passed on to methods

- class:

  The classes of a subclass, which come before `plot_output`

- result:

  The result to make an output from

- options:

  The values of the board options, by package and then by board option
  ID, as `list(blockr.core = list(n_rows = 5L))`

- info:

  What the client measured for the output's element: its `width` and
  `height` in CSS pixels, its `pixel_ratio`, its colors `bg`, `fg` and
  `accent`, and its `font`

- params:

  The output's parameters

- expr:

  The block expression

- env:

  The environment that the block expression runs in, where each upstream
  block's result is bound to its id

## Value

Both `new_plot_output()` and `plot_output()` return an object of class
`plot_output`, while `capture_plot()` returns one of class
`captured_plot`.

## Details

Core's methods draw two kinds of results. A ggplot is printed again. A
base plot is different: it is drawn while the block expression runs, and
the expression returns nothing to print. So a block class whose
expression draws a base plot captures the plot, with a
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method that calls `capture_plot()`:

    block_eval.scatter_block <- function(x, expr, env, ...) {
      capture_plot(expr, env)
    }

The function `capture_plot()` runs the block expression on an off-screen
device. It returns a plot object of class `captured_plot`, which becomes
the block's result. The object holds a recording of the plot and a
function that runs the expression again. The block expression itself
stays a plain call, such as `plot(a$x, a$y)`, so that an exported script
draws the plot. When a plot is drawn with the colors of its recording,
the family replays the recording at the new size. When the colors
change, it runs the expression again, since a recording keeps the colors
it was drawn with. It then keeps the new recording for the next size. It
also runs the expression again where a replay fails, such as at a size
too small for the plot's margins, so that the error is the one that
drawing the plot gives.

## Examples

``` r
png <- tempfile(fileext = ".png")
grDevices::png(png)
plot(1:10)
invisible(grDevices::dev.off())

new_plot_output(new_reply_body(png, "image/png"), 480, 480)
#> <plot_output>
#> Properties: "width" and "height"
#> Body: image/png, 7.9 kB

plt <- capture_plot(quote(plot(a$x, a$y)),
                    list2env(list(a = data.frame(x = 1:3, y = 3:1))))
plt


out <- plot_output(plt, info = list(width = 320, height = 240))
out
#> <plot_output>
#> Properties: "width" and "height"
#> Body: image/png, 5.1 kB
```
