# Interpolation

Interpolation turns what a block class's `expr` returns into the block
expression, which R evaluates and an exported script holds. The generic
`interpolate()` dispatches on the class of what `expr` returns, `x`,
given the upstream block ids by data input, `inputs`, as
`list(data = "a")`, with a variadic block's under `...` in link order,
each named by its link's input, which is empty for a positional link, as
`list(... = list("a", b2 = "b"))`.

## Usage

``` r
interpolate(x, inputs)

# Default S3 method
interpolate(x, inputs)

# S3 method for class 'character'
interpolate(x, inputs)

# S3 method for class '`function`'
interpolate(x, inputs)

# S3 method for class 'bquoted_expr'
interpolate(x, inputs)
```

## Arguments

- x:

  What a block class's `expr` returns

- inputs:

  Upstream block ids by data input

## Value

A block expression, a call.

## Details

Four kinds of value are interpolated by core's methods:

- A call or a name, built with any tool, such as
  [`base::bquote()`](https://rdrr.io/r/base/bquote.html) or
  [`base::call()`](https://rdrr.io/r/base/call.html), which writes the
  data inputs bare.

- A string, which R parses into such a call.

- A function whose formals are the data inputs, written bare in its
  body, where
  [`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  stands for a value of the block state, which
  [`base::bquote()`](https://rdrr.io/r/base/bquote.html) fills in from
  the function's environment, the frame `expr` ran in.

- An object of class `bquoted_expr`, as
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  returns it, which writes the data inputs as placeholders, such as
  `.(data)`.

For a call, a string or a function, the block expression calls a
function of the block's data inputs with the upstream ids, so that a
head block downstream of block `a` gets
`(function(data) utils::head(data, n = 10L))(data = a)`, and a variadic
block's `...` is a formal of that function, which the call binds to the
ids in link order. A block without data inputs has nothing to bind, so
its block expression is the call or name as it is, such as
[`datasets::iris`](https://rdrr.io/r/datasets/iris.html). For a
`bquoted_expr`, the upstream ids take the place of its placeholders, and
`...` as an argument of a call stands for a variadic block's inputs, but
for the `...` of a function the expression defines, so that
`bbquote(utils::head(.(data), n = 10L))` gives `utils::head(a, n = 10L)`
and `bbquote(rbind(...))` gives `rbind(a, b2 = b)`. A placeholder is a
call to `.` whose only argument is the name of a data input, given
without an argument name, so any other call to `.` stays as it is.

A package adds a class of its own that inherits from `blockr_expr`, with
an `interpolate()` method, such as one that fills in a template, without
changing core.

## Examples

``` r
inputs <- list(data = "a")

interpolate(quote(utils::head(data, n = 10L)), inputs)
#> (function(data) utils::head(data, n = 10L))(data = a)
interpolate("utils::head(data, n = 10L)", inputs)
#> (function(data) utils::head(data, n = 10L))(data = a)
interpolate("datasets::iris", list())
#> datasets::iris

n <- 10L
interpolate(function(data) utils::head(data, n = .(n)), inputs)
#> (function(data) utils::head(data, n = 10L))(data = a)

interpolate(bbquote(utils::head(.(data), n = .(n))), inputs)
#> utils::head(a, n = 10L)

interpolate(bbquote(rbind(...)), list(... = list("a", b2 = "b")))
#> rbind(a, b2 = b)
```
