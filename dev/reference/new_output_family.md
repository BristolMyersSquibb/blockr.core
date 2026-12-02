# Output families

An output family makes the outputs of a block class from its results, of
whatever data model: a function with a class of its own, which gets a
result into the shape of an output class, as
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
makes table outputs from data frames and from any other table that a
package gives it a method for. A block class names the family of its
outputs in its `output` property (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)),
and R calls the family on a block's result to make an output.

## Usage

``` r
new_output_family(fun, class, options = NULL, renderer = NULL, families = NULL)
```

## Arguments

- fun:

  The function that makes an output from the result, with the board
  option values, the `info` and the parameters that the output was asked
  with, as `options`, `info` and `params`, the board option values by
  package and then by ID

- class:

  The family's class, such as `"table_output"`, which no other family
  has

- options:

  The constructors of the board options that `fun` itself reads, or that
  the renderers of its outputs read, a function such as
  `new_n_rows_option` or a list of them

- renderer:

  The renderer of the outputs of class `class` that `fun` makes, made by
  [`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)

- families:

  The families that `fun` hands its results to, a family or a list of
  them, or `TRUE` for every family that the available packages list

## Value

The function `fun`, of class `class`, `output_family` and `function`.

## Details

A family holds what R needs of it before any output exists: the
constructors of the board options of its outputs, as a request that
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
makes holds those that the request reads, and the renderer that draws
its outputs (see
[`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)).
Those board options are the ones that the family reads and the ones that
the renderers of its outputs read, since no renderer names any of its
own. R names both in the entry of each block class that names the
family, in the block registry, so that the client loads the renderer and
puts the board options on the board before it asks for a block's first
output, and sends their values with every output request. Every renderer
of the family's outputs reads their values through its host, whichever
renderer a deployment draws them with. A deployment draws a family's
outputs with another renderer by naming it in the blockr option
`renderers` under the family's class, such as `table_output` (see
[`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)
and
[`blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)).
R reads what a family holds from the family as its package defines it
now: the one bound under the name of its class where its function was
defined. So a block class of a package that was built against an older
version of the family's package reads the family's current board options
and renderer.

The function `new_output_family()` makes a family of a function, by
giving it the class `class`, followed by `output_family` and `function`,
and what it holds. A family that makes outputs of an output class of its
own takes that class's name as its class, as `table_output` does, gives
their renderer in `renderer`, and is bound under that name. A family
that hands its results to other families, as one that shows a model as a
table of its coefficients hands its table to `table_output`, names them
in `families`. It then reads their board options too, beside any that it
names in `options`, and each of its outputs is drawn by the renderer of
the family whose class the output has. A family may do both, and an
output of a class that neither the family nor a family that it names
draws is an error. A family that is a generic stays one, since S3
registers its methods and dispatches on the result as it does for any
generic.

A family that takes results of any class, as a code block's family does,
is open. An open family gives `families = TRUE`, and hands its results
to every family that the available packages list in the `families` of
their `._BLOCKR_MODULES_` (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
S3 lets any package add a method to an open family, such as
`code_output.sf()`, which hands a result to that package's `map_output`.
That package then lists `map_output`. R reads the families that the
packages list as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
builds the app, as it reads their board options. The entry of a block
class whose family is open names the board options and the renderer of
every listed family. So each output request of such a block carries the
board options of every listed family, and the client loads every listed
renderer before the block's first output.

## Examples

``` r
class(table_output)
#> [1] "table_output"  "output_family" "function"     

# A family that shows a linear model as a table of its coefficients, drawn
# as table_output draws its tables
coef_output <- new_output_family(
  function(result, ...) {
    table_output(as.data.frame(stats::coef(summary(result))), ...)
  },
  "coef_output",
  families = table_output
)

fit <- stats::lm(Sepal.Length ~ Sepal.Width, datasets::iris)
coef_output(fit, options = list(blockr.core = list(n_rows = 5L)))$total
#> [1] 2

# An open family, which hands a data frame to table_output and any other
# result to text_output, both of which core lists
any_output <- new_output_family(
  function(result, ...) {
    if (is.data.frame(result)) {
      return(table_output(result, ...))
    }
    text_output(result, ...)
  },
  "any_output",
  families = TRUE
)

class(any_output(month.name[1:3]))
#> [1] "text_output"  "block_output"
```
