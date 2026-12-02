# Quoting utilities

A block class's `expr` writes the data inputs of the block expression as
placeholders, `.(data)`, and its state args as values, `.(n)`, with
`bbquote()`, which returns an object of class `bquoted_expr`, and
interpolation then puts the upstream block ids in place of the
placeholders (see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)).
The `bbquote()` function fills in only the values named in `where`, by
default the frame it is called from, which for a class's `expr` is the
frame holding its state args, and leaves `.(data)` for interpolation,
while [`base::bquote()`](https://rdrr.io/r/base/bquote.html) would try
to fill in `.(data)` as well and fail, or put in a function such as
[`utils::data()`](https://rdrr.io/r/utils/data.html). A placeholder
keeps an input apart from a column of the same name where a function
evaluates an argument in the data, so that
`bbquote(subset(.(data), threshold > .(threshold)))` keeps a column
called `threshold`.

## Usage

``` r
bbquote(expr, where = parent.frame(), splice = FALSE)

.(x)

..(x)
```

## Arguments

- expr:

  A [language object](https://rdrr.io/r/base/is.language.html).

- where:

  An environment.

- splice:

  Logical; if `TRUE` splicing is enabled.

- x:

  Object

## Value

A `bquoted_expr`, a call of class `c("bquoted_expr", "blockr_expr")`,
where [`base::bquote()`](https://rdrr.io/r/base/bquote.html) returns a
call. A result that is not a call, such as a name, is returned as is.
Functions `.()` and `..()` throw errors when invoked and only exist to
mask check notes "no visible global function definition" for their use.

## Details

    n <- 10L
    bbquote(utils::head(.(data), n = .(n)))
    #> <bquoted_expr>
    #> utils::head(.(data), n = 10L)

This also works with `..()` and splicing.

Both `.()` and `..()` take a single name, given without an argument
name. The `bbquote()` function throws an error for any other call to
either, such as `.(n + 1L)` or data.table's `.(total = sum(value))`. A
class that writes data.table code returns a call or a string instead,
where nothing fills in `.()` (see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)).

## Examples

``` r
bbquote(utils::head(.(data), n = .(n)), list(n = 10L))
#> <bquoted_expr>
#> utils::head(.(data), n = 10L)
bbquote(c(.(a), ..(bc)), list(a = "a"))
#> <bquoted_expr>
#> c("a", ..(bc))
bbquote(c(.(a), ..(bc)), list(a = "a", bc = c("b", "c")), splice = TRUE)
#> <bquoted_expr>
#> c("a", "b", "c")
```
