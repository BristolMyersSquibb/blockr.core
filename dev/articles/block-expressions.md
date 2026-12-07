# 3. Block expressions

``` r

library(blockr.core)
```

A block class’s `expr` builds the code that a block runs, its **block
expression**. R evaluates the block expression, and an exported script
holds it, assigned to the block’s ID. This vignette shows what `expr`
may return and how interpolation turns it into the block expression. The
[Create a block
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)
vignette covers the rest of a block class.

Each case below evaluates a block `b` whose data input is linked to a
block `a`. It shows the line that a script holds for `b`, through this
helper:

``` r

in_script <- function(res) {
  export_code(list(b = res$expr))$b
}
```

## What `expr` returns

The `expr` of a class is a function whose formals are the class’s
**state args**. Its body checks them and returns what interpolation
makes the block expression from. R calls `expr` with the block’s state
and passes what it returns to the generic
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md),
together with the IDs of the upstream blocks. What `expr` returns is one
of four:

- A call, built with any tool, such as
  [`base::bquote()`](https://rdrr.io/r/base/bquote.html),
  [`rlang::expr()`](https://rlang.r-lib.org/reference/expr.html) or
  [`base::call()`](https://rdrr.io/r/base/call.html), which writes the
  data inputs bare.
- A string, built such as with
  [`base::sprintf()`](https://rdrr.io/r/base/sprintf.html) or
  [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html),
  which R parses into such a call.
- A function whose formals are the data inputs, written bare in its
  body, where
  [`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  stands for a value of the block state.
- An object of a class that inherits from `blockr_expr`, which writes
  the data inputs as **placeholders**, such as what
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  returns.

The head block keeps the first `n` rows of its input. Written as a call,
its block expression calls a function of the data inputs with the
upstream IDs:

``` r

head_call <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) bquote(utils::head(data, n = .(n))),
  ui = js_module("js/head-block.js")
)

res <- evaluate_block(head_call, list(n = 10L), list(data = "a"),
                      list(a = datasets::iris))
res
#> <block_evaluation> ok
#> Block expression: (function(data) utils::head(data, n = 10L))(data = a)
#> Summary: <data.frame> [10 × 5]

in_script(res)
#> b <- (function(data) utils::head(data, n = 10L))(data = a)
```

A string and a function give the same block expression:

``` r

head_string <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) sprintf("utils::head(data, n = %dL)", n),
  ui = js_module("js/head-block.js")
)

head_function <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) function(data) utils::head(data, n = .(n)),
  ui = js_module("js/head-block.js")
)

in_script(
  evaluate_block(head_string, list(n = 10L), list(data = "a"),
                 list(a = datasets::iris))
)
#> b <- (function(data) utils::head(data, n = 10L))(data = a)

in_script(
  evaluate_block(head_function, list(n = 10L), list(data = "a"),
                 list(a = datasets::iris))
)
#> b <- (function(data) utils::head(data, n = 10L))(data = a)
```

In the body of the function,
[`base::bquote()`](https://rdrr.io/r/base/bquote.html) fills in each
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
from the frame that `expr` ran in, which holds the state args.

Written with
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
the data input is a placeholder, `.(data)`, and interpolation puts the
upstream ID in its place. The block expression is then the idiomatic R
that a person would write:

``` r

head_block <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) bbquote(utils::head(.(data), n = .(n))),
  ui = js_module("js/head-block.js")
)

in_script(
  evaluate_block(head_block, list(n = 10L), list(data = "a"),
                 list(a = datasets::iris))
)
#> b <- utils::head(a, n = 10L)
```

That is the default, which core’s own classes use. Whatever `expr`
returns, R runs the block expression that the script holds, with each
upstream block’s result bound to its ID. So the code that a script
exports is the code that ran.

A block without data inputs, such as one that reads a dataset, has
nothing to bind. Its block expression is the call as `expr` returns it:

``` r

res <- evaluate_block(dataset_block, list(dataset = "BOD"))
in_script(res)
#> b <- datasets::BOD
```

## What `inputs` is

The data inputs of a class are the results of the blocks upstream of it,
which links bind. A class gives them in its `inputs`, in one of three
forms:

- A character vector names them: `"data"`, `c("x", "y")` for a merge, or
  `"..."` for a variadic block, which takes any number of inputs.
- A list from [`base::alist()`](https://rdrr.io/r/base/list.html) gives
  them as formals: `alist(x = , y = )`.
- A function gives them as its formals and checks them in its body.

A class without data inputs, such as a block that reads a file, leaves
`inputs` out. No input has a default, so every input has to be linked
before a block runs.

A function given as `inputs` signals an error where the inputs do not
fit and returns `NULL` otherwise. A failed check makes the block’s
status `error`, recorded in the phase `inputs`:

``` r

res <- evaluate_block(merge_block, list(by = "Time"), list(x = "a", y = "b"),
                      list(a = datasets::BOD, b = letters))
res
#> <block_evaluation> error
#> Conditions:
#>   error in inputs: The merge block joins two data frames.
```

## Placeholders with `bbquote()`

In the code given to
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
around the name of a data input is a placeholder, and
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
around the name of a state arg stands for the arg’s value. The
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
function fills in the values it finds in the frame that `expr` ran in
and leaves the placeholders for interpolation.

A placeholder keeps an input apart from a column of the same name. Some
functions evaluate an argument in the data, as
[`base::subset()`](https://rdrr.io/r/base/subset.html) does, where a
bare name can be either. A subset by the column `threshold`, compared
with the state arg `threshold`, keeps the column:

``` r

over_block <- new_block_class(
  "over_block",
  inputs = "data",
  expr = function(threshold = 2) {
    bbquote(subset(.(data), threshold > .(threshold)))
  },
  ui = js_module("js/over-block.js")
)

res <- evaluate_block(over_block, list(threshold = 4), list(data = "a"),
                      list(a = data.frame(threshold = c(1, 5, 10))))

in_script(res)
#> b <- subset(a, threshold > 4)
res$result
#>   threshold
#> 2         5
#> 3        10
```

Unlike
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
[`base::bquote()`](https://rdrr.io/r/base/bquote.html) keeps no
placeholder, since it fills in every
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
it finds. It looks the name of a data input up in the frame that `expr`
ran in and in the environments around it. For `.(data)`, it finds the
function [`utils::data()`](https://rdrr.io/r/utils/data.html) and puts
it in the call, which
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
refuses:

``` r

new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) bquote(utils::head(.(data), n = .(n))),
  ui = js_module("js/head-block.js")
)
#> Error in `blockr_abort()`:
#> ! What `expr()` returns may not hold a function, as base `bquote()` puts in for an input's `.(data)`, which `bbquote()` keeps instead.
```

For an input that is named like nothing on the search path, such as `x`,
[`base::bquote()`](https://rdrr.io/r/base/bquote.html) fails with
`object 'x' not found`.

In
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
takes a single name. The
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
function throws an error for any other
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
such as `.(n + 1L)`. A value that the block expression needs is worked
out in the body of `expr` first, and then filled in by its name:

``` r

more_block <- new_block_class(
  "more_block",
  inputs = "data",
  expr = function(n = 6L) {
    m <- n + 1L
    bbquote(utils::head(.(data), n = .(m)))
  },
  ui = js_module("js/more-block.js")
)

in_script(
  evaluate_block(more_block, list(n = 2L), list(data = "a"),
                 list(a = datasets::iris))
)
#> b <- utils::head(a, n = 3L)
```

With `splice = TRUE`,
[`..()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
splices the elements of a list into the call as arguments. This block
keeps the columns that its state names:

``` r

select_block <- new_block_class(
  "select_block",
  inputs = "data",
  expr = function(columns = "Time") {
    cols <- lapply(columns, as.name)
    bbquote(subset(.(data), select = c(..(cols))), splice = TRUE)
  },
  ui = js_module("js/select-block.js")
)

in_script(
  evaluate_block(select_block, list(columns = c("Time", "demand")),
                 list(data = "a"), list(a = datasets::BOD))
)
#> b <- subset(a, select = c(Time, demand))
```

Core’s subset block splices its arguments in the same way. It parses
them with [`base::str2lang()`](https://rdrr.io/r/base/parse.html) from
the strings that a user types. So a board can run any R code, and the
deployment limits what the R process may do.

## Variadic blocks

A variadic block names its inputs `"..."`, and a board links any number
of blocks to it. In the code given to
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
`...` as an argument of a call stands for those inputs, in link order.
An input whose link has a name, such as `b2`, keeps that name:

``` r

res <- evaluate_block(rbind_block, list(), list(... = list("a", b2 = "b")),
                      list(a = datasets::BOD, b = datasets::BOD))
in_script(res)
#> b <- rbind(a, b2 = b)
```

A call, a string or a function that `expr` returns has `...` as a formal
of the function that the block expression calls:

``` r

rbind_call <- new_block_class(
  "rbind_block",
  inputs = "...",
  expr = function() quote(rbind(...)),
  ui = js_module("js/rbind-block.js")
)

res <- evaluate_block(rbind_call, list(), list(... = list("a", b2 = "b")),
                      list(a = datasets::BOD, b = datasets::BOD))
in_script(res)
#> b <- (function(...) rbind(...))(a, b2 = b)
```

Inside a function that the block expression defines, `...` is the
function’s own, and interpolation leaves it alone.

## A class of a package’s own

A package can write its block expressions in a form of its own, without
changing core. It adds a class that inherits from `blockr_expr`, and an
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
method for that class, which puts the upstream IDs in place of its
placeholders. This class holds a template, in which `{data}` stands for
the data input:

``` r

new_template_expr <- function(template) {
  structure(template, class = c("template_expr", "blockr_expr"))
}

interpolate.template_expr <- function(x, inputs) {
  str2lang(glue::glue_data(inputs, unclass(x)))
}
```

A class’s `expr` fills in its state args with
[`glue::glue()`](https://glue.tidyverse.org/reference/glue.html), which
writes `{data}` as `{data}`, and leaves the placeholder for
interpolation:

``` r

head_template <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) {
    new_template_expr(glue::glue("utils::head({{data}}, n = {deparse(n)})"))
  },
  ui = js_module("js/head-block.js")
)

in_script(
  evaluate_block(head_template, list(n = 10L), list(data = "a"),
                 list(a = datasets::iris))
)
#> b <- utils::head(a, n = 10L)
```

In a package, the method is registered on core’s generic with the
roxygen tag `@exportS3Method blockr.core::interpolate`. The packages
generics and ellmer export an
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
of their own, so attaching either after blockr.core masks core’s.

## Unset args

A state arg without a default starts unset, and it stays out of the
block’s state until something sets it. The merge block’s `by` has no
default, since a user has to pick the columns to join by:

``` r

new_merge_block()
#> <merge_block<block>>
#> Name: "Merge"
#> Data inputs: "x" and "y"
#> Block state:
#>  $ all_x: logi FALSE
#>  $ all_y: logi FALSE
```

A body that uses an unset arg makes R run nothing and report the status
`invalid`. R reports R’s error as the block’s reason rather than as a
condition. The same holds where
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
fills in an unset arg, such as `.(by)`, and where
[`base::bquote()`](https://rdrr.io/r/base/bquote.html) does so in the
body of a function that `expr` returns. R’s error, such as
`argument "by" is missing, with no default`, does not tell a user what
to do. So the merge block tests its `by` with
[`base::missing()`](https://rdrr.io/r/base/missing.html), and signals
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
with a message that does. It reads `invalid` until a user picks its
columns:

``` r

evaluate_block(merge_block, list(), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> invalid
#> Reason: Choose at least one column to join by.
```

A body that can do without an unset arg tests it with
[`base::missing()`](https://rdrr.io/r/base/missing.html) too. This merge
joins by the columns its inputs share until a user picks some:

``` r

shared_merge <- new_block_class(
  "shared_merge_block",
  inputs = c("x", "y"),
  expr = function(by) {
    if (missing(by)) {
      return(bbquote(merge(.(x), .(y))))
    }
    bbquote(merge(.(x), .(y), by = .(by)))
  },
  ui = js_module("js/merge-block.js")
)

in_script(
  evaluate_block(shared_merge, list(), list(x = "a", y = "b"),
                 list(a = datasets::BOD, b = datasets::BOD))
)
#> b <- merge(a, b)
```

A state that is set but cannot run signals
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
with a message, which R reports with the status `invalid`, as the
block’s reason. The merge block signals it for a selection that a user
emptied, which reaches R as an empty list:

``` r

evaluate_block(merge_block, list(by = list()), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> invalid
#> Reason: Choose at least one column to join by.
```

## A state arg written bare

A state arg is written `.(n)`, so that
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
fills in its value. Written bare, as `n`, it stays a name in the block
expression. A bare name looks like a column of the data, so nothing
catches it before the block runs. Where no function evaluates the
argument in the data, the first evaluation fails:

``` r

bare_block <- new_block_class(
  "bare_block",
  inputs = "data",
  expr = function(n = 6L) bbquote(utils::head(.(data), n = n)),
  ui = js_module("js/bare-block.js")
)

evaluate_block(bare_block, list(n = 10L), list(data = "a"),
               list(a = datasets::iris))
#> <block_evaluation> error
#> Block expression: utils::head(a, n = n)
#> Conditions:
#>   error in block_eval: object 'n' not found
```

Where a function evaluates the argument in the data, a column of that
name takes the arg’s place, and the block runs on the wrong value. This
block keeps the rows where `x` exceeds the column `threshold`, whatever
the state arg `threshold` holds:

``` r

bare_subset <- new_block_class(
  "bare_subset_block",
  inputs = "data",
  expr = function(threshold = 1) bbquote(subset(.(data), x > threshold)),
  ui = js_module("js/bare-subset-block.js")
)

res <- evaluate_block(bare_subset, list(threshold = 1), list(data = "a"),
                      list(a = data.frame(x = 1:3, threshold = 2)))

in_script(res)
#> b <- subset(a, x > threshold)
res$result
#>   x threshold
#> 3 3         2
```

## The `.()` of data.table

In data.table,
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
stands for [`base::list()`](https://rdrr.io/r/base/list.html), as in
`dt[, .(total = sum(value)), by = id]`. In the code given to
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
is the syntax of
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
itself. So
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
reads data.table’s
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
as its own:

- Around the name of a state arg, such as `.(id)` with a state arg `id`,
  it fills in the arg’s value.
- Around the name of a data input, such as `.(x)` with an input `x`, it
  is a placeholder, which interpolation replaces with an upstream ID.
- Around anything else, such as `.(total = sum(value))`, `.(n = .N)` or
  `.(id, value)`, it throws an error.

A function that `expr` returns does no better, since
[`base::bquote()`](https://rdrr.io/r/base/bquote.html) fills in every
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
in its body. In a call or a string, nothing fills in
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
so data.table’s stays as it is. A class that builds data.table code
therefore returns a call or a string, and puts in the values of its
state args with a tool that leaves
[`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
alone, such as
[`base::substitute()`](https://rdrr.io/r/base/substitute.html). Here
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
makes the block expression from what `expr` returns, without running it:

``` r

total_block <- new_block_class(
  "total_block",
  inputs = "data",
  expr = function(by = "id") {
    substitute(data[, .(total = sum(value)), by = by_col], list(by_col = by))
  },
  ui = js_module("js/total-block.js")
)

interpolate(total_block$expr(by = "id"), list(data = "a"))
#> (function(data) data[, .(total = sum(value)), by = "id"])(data = a)
```

A string works the same way:

``` r

interpolate("data[, .(total = sum(value)), by = id]", list(data = "a"))
#> (function(data) data[, .(total = sum(value)), by = id])(data = a)
```
