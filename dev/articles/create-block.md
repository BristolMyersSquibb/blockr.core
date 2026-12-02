# 2. Create a block class

``` r

library(blockr.core)
```

A **block** is one step of a board, such as keeping the first rows of a
table. Every block is an instance of a **block class**, which a package
defines once. This guide shows how a package writes a block class, on
the examples of core’s built-in blocks.

A block class has two halves. Its R side is plain functions, which build
the code that a block runs and answer what its UI asks of R. Its UI is a
module that runs in the browser, where the client holds the state of
every block. The two halves meet only in JSON. The guide covers the R
side first, then the UI module, and then how a package registers and
tests a class. Its last section ports a block from `new_block()`. The
[Block
expressions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/block-expressions.md)
vignette covers in detail how a class builds the code that a block runs.

## The block class

A block class is one value, made by
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md).
It holds everything that is the same for every block of the class. The
head block, which keeps the first or last `n` rows of a data frame, is
defined in core as follows:

``` r

head_block <- new_block_class(
  "head_block",
  inputs = function(data) {
    if (!is.data.frame(data)) {
      blockr_abort(
        "The head block takes a data frame, not an object of class ",
        "{class(data)[1L]}.",
        class = "head_block_inputs_invalid"
      )
    }
  },
  expr = function(n = 6L, direction = c("head", "tail")) {
    direction <- match.arg(direction)
    fn <- if (direction == "tail") quote(utils::tail) else quote(utils::head)
    bbquote(.(fn)(.(data), n = .(n)))
  },
  ui = js_module("js/head-block.js"),
  requests = list(n_max = function(data) nrow(data)),
  output = table_output
)
```

Each argument of
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
has one job:

- The argument `id` gives the class’s id, from which its registry ID
  comes (see “Registration” below), and which leads the class vector of
  every block of the class, for S3 dispatch alone.
- The argument `inputs` gives the **data inputs**, the results of the
  blocks upstream, which links bind. Given as a function, its formals
  name the inputs and its body checks them.
- The argument `expr` builds the block’s R code. Its formals are the
  **state args**, whose values a user sets through the block’s UI, and
  its body checks them. It returns what interpolation makes the **block
  expression** from, the code that R evaluates for the block.
- The argument `ui` names the module that draws the block’s UI in the
  browser, by its path in the package’s `inst/`.
- The argument `requests` holds the functions that the UI calls for what
  it needs from R. The head block’s UI asks for the number of rows of
  its input through `n_max`, which caps its number input.
- The argument `output` names the **output family** of the block’s
  outputs, through which its results show, here as a table.
- The argument `version`, which the head block leaves at 1, gives the
  version of the shape of the class’s state.

A class keeps these as its properties, such as `head_block$expr`. The
function
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
checks a class once, as it makes it, so that no block of the class is
checked again. It refuses a request whose function takes an argument
that is neither an input nor a state arg and has no default. It calls
`expr` without args and refuses a class whose `expr` returns something
that interpolation cannot use.

The constructor that app scripts call is a function that
[`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
makes from the class:

``` r

new_head_block <- block_constructor(head_block)
```

The constructor has the formals of `expr`, a `block_name` and a
`locked`. The argument `locked` is the block’s lock, which fixes the
block’s state where the app turns the board lock on: `TRUE` locks the
block, `FALSE` leaves it open to readers, and `NA`, the default, follows
the board lock (see
[`?"locked-board"`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md)).
So a class has no state arg of either name, and
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
refuses one. The constructor calls `expr` with its args, so that the
checks in `expr`, such as
[`match.arg()`](https://rdrr.io/r/base/match.arg.html), run as the
constructor runs. The block keeps the state that the checks left in the
frame where `expr` ran:

``` r

new_head_block(n = 10L)
#> <head_block<block>>
#> Name: "Head"
#> Data inputs: "data"
#> Block state:
#>  $ n        : int 10
#>  $ direction: chr "head"
```

The constructor takes no `...`, so a misspelled state arg fails:

``` r

new_head_block(m = 10L)
#> Error in `new_head_block()`:
#> ! unused argument (m = 10)
```

A block refers to its class, which every block of the class shares, and
copies nothing of it. A package exports both the class and the
constructor, as core exports `head_block` and
[`new_head_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_head_block.md).
App scripts call the constructor. Another package can build a class of
its own from the properties of the class, such as a head block whose
results show as printed text:

``` r

head_text_block <- new_block_class(
  "head_text_block",
  inputs = head_block$inputs,
  expr = head_block$expr,
  ui = head_block$ui,
  output = text_output
)
```

## The block state

A block’s state is its values of the state args. The client holds the
state of every block as plain JSON, as the block’s UI wrote it. So the
UI owns the shape of the state. Its module ships the shape as a JSON
Schema in a file beside it, such as `head-block.schema.json` beside
`head-block.js`:

``` json
{
  "$schema": "http://json-schema.org/draft-07/schema#",
  "type": "object",
  "properties": {
    "n": {
      "type": "integer",
      "description": "Number of rows to keep.",
      "minimum": 0
    },
    "direction": {
      "type": "string",
      "enum": ["head", "tail"],
      "description": "Row end to keep, either head (first) or tail (last)."
    }
  },
  "required": ["n", "direction"],
  "additionalProperties": false
}
```

R reads the schema when the package registers the class, and the
schema’s properties have to be the class’s state args. When an app
script builds a board, R writes the state of each block by the schema.
So a vector of length one stays an array where the schema has one. R
also sends the schema to the client, which refuses an edit of a block’s
state that the schema refuses.

The class’s author writes `expr` against what R makes of that JSON. R
decodes the state that the client sends into plain values:

| JSON                   | R                                            |
|------------------------|----------------------------------------------|
| `"a"` and `["a"]`      | `"a"`                                        |
| `10` and `[10]`        | `10L`                                        |
| `2.5`                  | `2.5`                                        |
| `["a", "b"]`           | `c("a", "b")`                                |
| `[]`                   | [`list()`](https://rdrr.io/r/base/list.html) |
| `[1, "a"]`             | `list(1L, "a")`                              |
| `{"k": 1}`             | `list(k = 1L)`                               |
| `[{"x": 1}, {"x": 2}]` | `list(list(x = 1L), list(x = 2L))`           |

R turns no array into a data frame or a matrix, and nothing it decodes
becomes code. A selection that a user emptied arrives as an empty array,
which R decodes as an empty list. So the merge block tests its `by` with
[`length()`](https://rdrr.io/r/base/length.html), which works for an
empty list and an empty character vector alike:

``` r

evaluate_block(merge_block, list(by = list()), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> invalid
#> Reason: Choose at least one column to join by.
```

A state arg that a user has to pick has no default. It starts unset, as
the merge block’s `by` does, and it stays out of the block’s state until
a user sets it. The block reads `invalid` until then:

``` r

new_merge_block()
#> <merge_block<block>>
#> Name: "Merge"
#> Data inputs: "x" and "y"
#> Block state:
#>  $ all_x: logi FALSE
#>  $ all_y: logi FALSE

evaluate_block(merge_block, list(), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> invalid
#> Reason: Choose at least one column to join by.
```

The schema also describes each state arg to models and tools, such as an
assistant that builds blocks, in the `description` of the arg’s
property. A package writes that description as a comment on the type of
the state, from which its build writes the schema (see “The UI module”
below).

A class gives the version of its state’s shape in `version`, a whole
number from 1. A package raises it whenever it changes that shape, such
as by renaming a state arg. A saved board records with each block the
version of its state. As the client opens a board saved at an older
version, it migrates the state in JS, with the migration that the
class’s UI module exports as `migrate`, a function of the state and the
version that the board records, which the client imports before it opens
the board. The client refuses a board that holds a state that the
class’s schema refuses once migrated. So a package that changes the
shape exports a migration as well, or the boards saved before no longer
open. No migration runs in R, since the UI owns the shape.

## The block expression

R calls a class’s `expr` with a block’s state, and interpolation turns
what it returns into the block expression. Core’s classes write it with
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md).
In the code given to
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md),
`.(data)` is a **placeholder** for the data input, which interpolation
replaces with the ID of the upstream block, and `.(n)` stands for the
value of the state arg `n`:

``` r

res <- evaluate_block(head_block, list(n = 3L, direction = "tail"),
                      list(data = "a"), list(a = datasets::iris))
res
#> <block_evaluation> ok
#> Block expression: utils::tail(a, n = 3L)
#> Summary: <data.frame> [3 × 5]

export_code(list(b = res$expr))
#> $b
#> b <- utils::tail(a, n = 3L)
```

An exported script assigns the block expression to the block’s ID, as
[`export_code()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/export_code.md)
does here. R runs the same expression, with the result of block `a`
bound to `a`. So the code that a script exports is the code that ran.

The function `expr` never sees the data of an input. A class whose block
expression depends on the data says so in the expression, as
`utils::head(.(data), n = min(10L, nrow(.(data))))` caps `n` at the rows
it gets. Or its UI asks R for what a user picks from through a request,
such as the columns of the input, and the user’s pick goes into the
state.

The body of `expr` signals
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
with a message for a state that cannot run, such as a selection that a
user emptied. R then runs nothing and reports the block as `invalid`,
with the message as the block’s reason, which says what the user has to
do. The reason is part of the block’s status, as a ready block’s summary
is, so R records it as no condition. The merge block’s message is
“Choose at least one column to join by.” The merge block gives that
message for an unset `by` too, since R’s own error for an unset arg does
not say what to do. So its body tests `by` with
[`missing()`](https://rdrr.io/r/base/missing.html) before it uses it. A
body that can do without an unset arg tests it with
[`missing()`](https://rdrr.io/r/base/missing.html) too.

A block may parse a string into code, as the subset block does with what
a user types. So a board can run any R code, and the deployment limits
what the R process may do.

The [Block
expressions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/block-expressions.md)
vignette covers everything `expr` may return, placeholders, variadic
blocks and the pitfalls.

## Requests

A **request** is a function that a class’s UI calls for what it needs
from R, such as the head block’s `n_max`. Its answer never enters the
block’s state. R binds each of the function’s arguments by name:

- An input, to the result of the upstream block linked to it.
- A variadic block’s `...`, to its inputs in link order.
- A state arg, to the value that the request carries. The UI passes a
  value or the client fills it in from the block’s state, and an unset
  arg stays missing.
- Any other argument, to a **parameter** that the UI passes. A parameter
  has to have a default.

The function
[`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
runs a request as R does, without Shiny:

``` r

run_block_request(head_block, "n_max", list(data = datasets::iris))
#> [1] 150
```

A request is bounded by its author. There is no generic request for the
values of a column, since one column can hold millions of values. A
class that lists values for a user to pick from writes a request of its
own, which returns a bounded number of them. This class filters a data
frame by the values of one column. Its request `values` returns at most
`limit` values that start with what a user typed:

``` r

filter_block <- new_block_class(
  "filter_block",
  inputs = "data",
  expr = function(column, values = character()) {
    bbquote(.(data)[.(data)[[.(column)]] %in% .(values), , drop = FALSE])
  },
  ui = js_module("js/filter-block.js"),
  requests = list(
    columns = function(data) names(data),
    values = function(data, column, query = "", limit = 100L) {
      vals <- unique(as.character(data[[column]]))
      utils::head(vals[startsWith(vals, query)], limit)
    }
  ),
  output = table_output
)

run_block_request(filter_block, "values", list(data = datasets::iris),
                  args = list(column = "Species", query = "v"))
#> [1] "versicolor" "virginica"
```

The state arg `column` comes from the block’s state, while the
parameters `query` and `limit` come from the UI. A parameter holds only
what the UI shows, such as the text typed into a search box, and never
what the block computes. The function `expr` never sees a parameter, so
no parameter changes a block’s expression or its state.

The client keeps each answer by the class, the request’s name, its state
args, parameters and board option values, and the revisions of the
inputs it read. So a dropdown that a user opens again shows its values
without asking R. After a change upstream, the module asks R again. A
request names only the inputs and state args that its answer depends on,
since the client keeps the answer by them. How many requests a class has
is up to its author. Values that change together go in one request. A
value that changes for other reasons gets a request of its own, as the
filter block’s `columns` does beside its `values`, which change with
each search.

R writes an answer with every vector as an array, a vector of length one
included. So a module reads a single value as `answer[0]`.

A request made by
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
can be one of two other kinds:

- With `volatile = TRUE`, the client keeps no answer and asks R every
  time. That suits a cheap lookup outside the board, such as a directory
  listing, and nothing expensive. Core’s file browser lists a directory
  through the volatile request `list_dir`.
- With `action = TRUE`, the request acts rather than reads, such as an
  upload. R runs it once per call, it may write, and the client keeps no
  answer.

Core’s upload block keeps the file that a user picks through the action
`upload`:

``` r

upload_block$requests$upload
#> <block_request> action
#> Arguments: "file" (file)
```

A request takes a file that the module sends only where
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
names the argument for it, in `file`. The upload names its argument
`file`, but the argument may have any name. R passes the file in that
argument, as a list of the path where R wrote the bytes, and the file’s
name, MIME type and size, as Shiny’s `fileInput()` gives them. The
client sends no file with a request that names no such argument. The
action keeps the file where its package decides and returns its path.
The module then submits that path into the block’s state, as
`file_path`.

A request reads a **board option**, an option that a user changes while
the app runs, only where
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
names it by its constructor, in `options`. A board option is named by
the package that lists it and its ID within that package, as `n_rows` of
blockr.core. So two packages may each list a board option of one ID. The
client then sends the board option’s value with each request, and keeps
the answers by it. A class names the board options that its UI module
reads itself in the `options` of
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
by their constructors as well.

## Outputs

A block’s result can be any R object. An **output** is what the client
shows of it. The **output family** that a class names in `output` makes
the output from the result, whatever its data model. Core has three
output families:

- The family
  [`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
  shows a table one page at a time, with as many rows to a page as the
  board option `n_rows` gives.
- The family
  [`plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  shows a plot as an image, drawn at the size of the element that shows
  it.
- The family
  [`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md)
  shows any result as [`print()`](https://rdrr.io/r/base/print.html)
  shows it. R shows the results of a class that leaves `output` out
  through this family.

A family gets the values of the board options in `options`, by package
and then by ID, as `options$blockr.core$n_rows`. A family is a generic
that dispatches on the class of the result. So a package that knows
another class of table adds a
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
method that returns a table output, rather than a block class. Every
block whose class names `table_output` then shows such a result as a
table. A method for lazy tables, which pages them in their database, has
this shape, with illustrative helpers:

``` r

table_output.tbl_lazy <- function(result, options = list(), info = list(),
                                  params = list(), ...) {
  number <- if (is.null(params$page)) 1L else params$page
  size <- options$blockr.core$n_rows
  page <- fetch_page(result, number, size)
  new_table_output(
    columns = data.frame(name = colnames(page), class = column_classes(page)),
    rows = page,
    total = NA,
    page = number,
    page_size = size
  )
}
```

The plot family draws a ggplot by printing it. A base plot is different:
it is drawn while the block expression runs, which returns nothing to
print. So a class whose block expression draws a base plot captures the
plot with a
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method, as core’s scatter block does (see “Evaluation” below):

``` r

block_eval.scatter_block <- function(x, expr, env, ...) {
  capture_plot(expr, env)
}
```

A **renderer** is the module that draws an output in the browser. The
package that defines an output family gives its renderer, and a
deployment picks another, such as a richer table, through the blockr
option `renderers`, which R reads before the family’s own. So a block
class never names how its output looks. A package that needs an output
class of its own makes one with
[`new_block_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md),
gives its JSON Schema and requests through its methods of
[`output_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
and
[`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md),
and makes its family with
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md).
The family holds the constructors of the board options of its outputs,
as a request holds those that it reads, and the renderer of its outputs.
Those board options are the ones that the family reads and the ones that
its renderers read, since a renderer names none of its own:

``` r

table_output <- new_output_family(
  function(result, options = list(), info = list(), params = list(), ...) {
    UseMethod("table_output")
  },
  "table_output",
  options = new_n_rows_option,
  renderer = new_renderer("table_output", js_module("js/basic-table.js"))
)
```

1.  R names the board options of the block class’s output family, and
    the renderer of its outputs, in the class’s entry of the block
    registry.
2.  The client puts those board options on the board, and loads the
    renderer.
3.  The client asks R for the block’s first output, with the values of
    those board options.
4.  The renderer reads the values that the output was asked with through
    its host, each by its package and its ID, as
    `host.option(host.id("blockr.core", "n_rows"))`, which throws for
    any other ID.

A family that hands its results to other families names them in
`families`, and then reads their board options too, and each of its
outputs is drawn by the renderer of the family whose class the output
has. A family that shows a model as a table of its coefficients hands
its table to `table_output`:

``` r

coef_output <- new_output_family(
  function(result, ...) {
    table_output(as.data.frame(stats::coef(summary(result))), ...)
  },
  "coef_output",
  families = table_output
)
```

A family that takes results of any class, as a code block’s family does,
is open. It gives `families = TRUE`, and hands its results to every
family that the available packages list in the `families` of their
`._BLOCKR_MODULES_`. A package that adds a method to an open family
lists the family that the method hands its results to. For a method
`code_output.sf()` that hands a map to the package’s own `map_output`,
the package lists `map_output`. The entry of a block class whose family
is open names the board options and the renderer of every listed family.
Each output request of such a block then carries the board options of
every listed family, and the client loads every listed renderer before
the block’s first output.

R reads what a family holds from the family as its package defines it
now, the one bound under the name of its class, so a block class built
against an older version of the family’s package draws with the family’s
current renderer and board options.

## Evaluation

R evaluates a block from its class, its state and the results of the
blocks upstream, and it builds no block to do so. The function
[`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
runs these steps as R does:

1.  R looks the class up by its registry ID.
2.  R runs the checks of a function given as `inputs` with the upstream
    results.
3.  R calls `expr` with the block’s state.
4.  Interpolation turns what `expr` returns into the block expression.
5.  The generic
    [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
    runs the block expression, with each upstream block’s result bound
    to its ID.
6.  The generic
    [`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
    describes the result in a few words, which the block’s header shows.

The status is `ok` where the block ran. It is `invalid` where `expr`
used an unset arg, or where `expr` or a
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method signaled
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md).
It is `waiting` where either signaled
[`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
for a state that can run once something else happens. It is `error`
where a check of the inputs or anything else failed. R records each
condition with the phase that raised it, and keeps the message that made
the block `invalid` or `waiting` as its reason.

A class has no say in when its blocks are evaluated: the client
evaluates what its frontend shows and what packages ask for. A class
whose block expression may run only when its UI asks, such as a write
block in manual mode, has a
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method. The method decides whether and how the block expression runs,
never what it computes. This write block writes only where its state
holds `auto_write` or its UI passes the parameter `save`. Otherwise it
signals
[`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
since its state can run, but only once a user asks:

``` r

write_block <- new_block_class(
  "write_block",
  inputs = "data",
  expr = function(path = "data.csv", auto_write = FALSE) {
    bbquote(utils::write.csv(.(data), .(path), row.names = FALSE))
  },
  ui = js_module("js/write-block.js")
)

block_eval.write_block <- function(x, expr, env, save = FALSE, ...) {
  if (!isTRUE(x$auto_write) && !save) {
    blockr_waiting("Save to write the file.")
  }
  NextMethod()
}

path <- tempfile(fileext = ".csv")

res <- evaluate_block(write_block, list(path = path), list(data = "a"),
                      list(a = datasets::BOD))
res$status
#> [1] "waiting"
res$reason
#> [1] "Save to write the file."
file.exists(path)
#> [1] FALSE

res <- evaluate_block(write_block, list(path = path), list(data = "a"),
                      list(a = datasets::BOD), save = TRUE)
res$status
#> [1] "ok"
file.exists(path)
#> [1] TRUE
```

The write block’s save button asks for a **one-time evaluation** with
the parameter, `host.evaluate({ save: true })`, which R passes on to
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md).
The client sends it for a block that R says waits, and the block reads
`ready` once R has written the file. An exported script holds the write,
so running it writes the file.

R keeps the result of each block and binds it as an input of every block
downstream. So nothing that a class runs may change its inputs in place.
Copy-on-modify covers most R objects, but not a data.table changed by
reference, an environment or an R6 object. A data.table block that adds
a column copies its input first:

``` r

bbquote(data.table::copy(.(data))[, total := cumsum(value)])
```

R evaluates a block again whenever a new R session starts with the
board, since a result lives only in the session that computed it. So a
block that draws random numbers keeps a seed in its state, to give the
same result each time:

``` r

sample_block <- new_block_class(
  "sample_block",
  inputs = "data",
  expr = function(n = 5L, seed = 1L) {
    bbquote({
      set.seed(.(seed))
      .(data)[sample(nrow(.(data)), .(n)), , drop = FALSE]
    })
  },
  ui = js_module("js/sample-block.js"),
  output = table_output
)

res <- evaluate_block(sample_block, list(n = 3L, seed = 42L), list(data = "a"),
                      list(a = datasets::iris))
res$result
#>    Sepal.Length Sepal.Width Petal.Length Petal.Width    Species
#> 49          5.3         3.7          1.5         0.2     setosa
#> 65          5.6         2.9          3.6         1.3 versicolor
#> 74          6.1         2.8          4.7         1.2 versicolor
```

Its UI draws a new sample by submitting a new seed when a user asks for
one.

## The UI module

A class’s UI is an ES module that its package ships in `inst/`. Core
loads it the first time it shows a block of the class, and mounts it
with a **host**, through which the module reads and edits its block and
reaches the rest of the board. The module exports the major of core’s JS
API that it was built against, and a default with a `render()` function:

``` ts
import type { BlockModule } from "@blockr/core";

type State = { n: number; direction: "head" | "tail" };

export const api = 1;

const head: BlockModule<State> = {
  render({ el, host, signal }) {
    const draw = (): void => {
      el.textContent = `${host.state().direction} ${host.state().n}`;
    };
    draw();
    return host.on("state", draw);
  },
};

export default head;
```

Core calls `render()` whenever it mounts the module, with the element to
draw in, the host and a signal. The function may be async, and it may
return its cleanup, which core runs as it unmounts the module and aborts
the signal. The host gives the module everything it may use:

| Host | Gives |
|----|----|
| `block`, `class` | the block’s ID and its class’s registry ID |
| `state()` | the block’s state |
| `context()` | the block’s name, status, linked inputs and `option(id)`, which gives the value of a board option that the class reads |
| `on("state", fn)`, `on("context", fn)` | a subscription to changes of either, which returns the function that ends it |
| `submit(change, opts)` | one edit of the state, which leaves unset a state arg that `change` gives as `undefined`, and rejects with what refused it, which core also shows the user unless `opts.notifier` takes it |
| `request(name, args, opts)` | a request of the class, with state args and parameters in `args`, whose reply’s conditions core shows the user unless `opts.notifier` takes them |
| `evaluate(params)` | a one-time evaluation of the block with parameters, which its [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md) method reads |
| `module(id)` | a module that another package offers, by its ID |
| `core` | the `CoreApi` of the board, which frontends and plugins get too, for what the module reads or does beyond its block, such as the status of another block or a blockr option |

A module meets the contract of a block’s UI by these rules:

1.  A module submits only when the user acts, never to fill in a value
    once data arrives. So a state arg that the user has to pick stays
    unset, and the block reads `invalid` until then. The summarize and
    join blocks of blockr.dplyr, in their `new_block()` versions, break
    this rule: they fill in their first or shared columns once the data
    arrives
    ([`summarize-block.js#L601-L607`](https://github.com/BristolMyersSquibb/blockr.dplyr/blob/bdac6b38f7097425bfe96883032531cc919f6ee7/inst/js/summarize-block.js#L601-L607),
    [`join-block.js#L678-L680`](https://github.com/BristolMyersSquibb/blockr.dplyr/blob/bdac6b38f7097425bfe96883032531cc919f6ee7/inst/js/join-block.js#L678-L680)).
2.  A module takes changes of the state that it did not make, since
    undo, an assistant and plugins make them too. It updates its inputs
    in place, but leaves alone the one that the user is editing.
3.  An input whose text is the start of what the user means while they
    type, such as a text field, submits once the user pauses, presses
    Enter or leaves it. So a burst of typing is one edit and one undo
    step. A module submits such typing still pending as core unmounts
    it. An input whose value passes through wrong values as the user
    types, as a number passes through 15 on the way to 150 and a date
    through the year 202 on the way to 2026, submits only as the user
    presses Enter, leaves it or steps the value, as by an arrow key. So
    a pause submits no wrong value. Where core unmounts the module
    before the user ends such an edit, the module drops the edit.
4.  A module builds each submit from `host.state()` as it submits, so
    that it keeps an edit made in the meantime, such as a condition that
    an assistant added to a filter.
5.  A module draws only inside its element and keeps nothing on the
    page, such as an element ID, since core can mount one block’s UI in
    several places at once.

Core’s React SDK and its controls keep these rules for every input that
they bind. A module reads the value of a board option through
`host.context().option(id)`, by the board option’s package and its ID,
as `option(host.id("blockr.core", "n_rows"))`. It reads only those that
its class names in `options` and those that its requests read, since
core puts only those on the board before it calls `render()`. For any
other ID, `option()` throws an error that names the class and the ID, a
misspelled one included.

### Written in React

A module written in React draws with the one copy of React that
blockr.ui puts on the page. Core’s React SDK, `@blockr/core/react`,
holds the hooks that follow the host, among them `useValue()`, which
binds a state arg to an input. The inputs are the components of
blockr.ui, `@blockr/ui`, which core’s own UIs draw with too. This is the
head block’s UI, with a number field whose largest number the request
`n_max` gives, and a toggle button for each end that it keeps the rows
from:

``` tsx
import type { ReactElement } from "react";
import type { BlockHost } from "@blockr/core";
import { reactModule, useRequest, useValue } from "@blockr/core/react";
import type { ModuleProps } from "@blockr/core/react";
import { FormLayout, NumberField, ToggleButton, ToggleButtonGroup } from "@blockr/ui";
import type { State } from "./state.ts";

export const api = 1;

const ends = [
  { id: "head", name: "Head" },
  { id: "tail", name: "Tail" },
];

function HeadBlock({ host }: ModuleProps<BlockHost<State>>): ReactElement {
  const rows = useRequest(host, "n_max");
  const max = Array.isArray(rows.answer) && typeof rows.answer[0] === "number" ? rows.answer[0] : undefined;
  const outdated = rows.loading || rows.error !== null;
  return (
    <FormLayout>
      <NumberField bound={useValue(host, "n")} label="Number of rows" minValue={0} maxValue={max} step={1} outdated={outdated} />
      <ToggleButtonGroup bound={useValue(host, "direction")} label="Direction" disallowEmptySelection>
        {ends.map((end) => (
          <ToggleButton key={end.id} id={end.id}>
            {end.name}
          </ToggleButton>
        ))}
      </ToggleButtonGroup>
    </FormLayout>
  );
}

export default reactModule(HeadBlock);
```

The SDK holds these:

- The function `reactModule()` makes a module from a component.
- The hook `useValue()` binds a state arg to an input, by the contract’s
  rules, or a value that two functions read from the state and change,
  as below. It gives the input a `Bound`, the interface through which an
  input of blockr.ui takes the value that it shows and submits.
- The hook `useRequest()` follows a request, which it asks again
  whenever its args or the revisions of the block’s inputs change. Its
  `loading` says whether it is asking, while `answer` keeps the last
  answer and `error` says why the latest ask failed.
- For the renderers of output classes, the function `outputRenderer()`
  and the hook `useOutput()`.
- The hooks `useBoard()`, `useStatus()` and `useNotified()`, which
  follow the board, a block’s status and the notifications about a board
  object through `CoreApi`. A plugin’s UI gets `CoreApi` as `core`. A
  block’s UI reaches it through its host, as `useStatus(host.core, id)`
  follows the status of another block. A plugin’s UI reads the
  notifications about the plugin itself with
  `useNotified(core, { plugin })`, given the id of its class. Given a
  function that takes plain data from the board, such as each block’s
  name, as in
  `useBoard(core, (board) => Object.values(board.blocks).map((block) => block.name))`,
  `useBoard()` gives that data instead. The component then draws again
  only where that data changes, and not for a change of another part of
  the board, such as a block’s state.

The SDK holds what draws nothing, so that a page whose UIs use its
hooks, but draw with no component of blockr.ui, loads no React Aria.
What core draws for a UI comes from `@blockr/core/components`, as
`NotificationList`, which shows the notifications that `useNotified()`
gives. A plugin that draws a block draws its block icon with `BlockIcon`
and its status dot with `StatusDot`, and places both itself.

The components of blockr.ui are React Aria’s, after React Aria’s
Tailwind starter kit, and draw with blockr.ui’s theme variables. Those
that an input binds take a `bound` from `useValue()`, and keep the
contract’s rules through it:

- The text field `TextField` and the number field `NumberField`, which
  are [React Aria’s `TextField`](https://react-aria.adobe.com/TextField)
  and [`NumberField`](https://react-aria.adobe.com/NumberField). Each
  takes the props of its part of React Aria, and the `label`,
  `description`, `errorMessage` and `placeholder` of React Aria’s
  Tailwind starter kit. The text field holds a text area where its
  `lines` is above 1. Given `bound`, the text field hands what the user
  types to its state arg, which it submits once the user pauses, and at
  once on Enter or as the user leaves the field. A bound number field
  submits a number as the user presses Enter, leaves the field or steps
  the number, by its buttons or an arrow key, and nothing as the user
  pauses. It submits only a number in its range, from `minValue` to
  `maxValue`, and on its `step`, which is 1 for a whole number. It marks
  a number outside them, with the message of the browser’s own number
  input.
- The search field `SearchField`, [React Aria’s
  `SearchField`](https://react-aria.adobe.com/SearchField), which
  submits as the text field does, and at once as the user clears it, by
  its button or by Escape.
- The select `ComboBox`, which is [React Aria’s
  `ComboBox`](https://react-aria.adobe.com/ComboBox), with the items
  `ComboBoxItem` and `ComboBoxSection`, and React Aria’s `Text`, which
  holds an item’s description. It takes the props of React Aria’s
  `ComboBox`, and picks one string, or an array of strings where its
  `selectionMode` is `"multiple"`, by the ids of its items, out of a
  list that the user filters by typing. The field of several shows each
  pick as a chip, which the user removes by its button, and a button at
  the field’s right clears the pick, or every pick, unless the select
  `isRequired`. A bound select of one leaves its state arg unset so.
  Given `value` and `onChange` in place of `bound`, it picks for its
  caller instead, as in the UI of a plugin.
- The select `Select`, [React Aria’s
  `Select`](https://react-aria.adobe.com/Select), for a pick of a few
  values, whose list opens whole from a button, with no field to type
  into. Its items are `SelectItem` and `SelectSection`. It picks as the
  `ComboBox` does, and submits one pick at once, and several once, as
  its list closes.
- The checkbox `Checkbox`, the switch `Switch` and the toggle button
  `ToggleButton`, each of a boolean, and the groups of several:
  `CheckboxGroup`, of an array of strings, `RadioGroup` with its radios
  `Radio`, of a string, and `ToggleButtonGroup`, of a string, or of an
  array of strings where its `selectionMode` is `"multiple"`. They are
  React Aria’s, and each submits a pick at once. A checkbox, a switch, a
  radio and a toggle button take their label as their children. A group
  holds its items, each with the value that it picks: a checkbox or a
  radio as its `value`, a toggle button as its `id`. A toggle button
  group of one leaves its state arg unset as the user unpicks its pick,
  unless it sets `disallowEmptySelection`, as the head block’s does
  above.
- The slider `Slider`, [React Aria’s
  `Slider`](https://react-aria.adobe.com/Slider), of a number, or of an
  array of numbers where it has several thumbs. It submits as the user
  lets go of a thumb, and never a number that it pulled into its range
  or onto its step.
- The parts that take no `bound`: the tags `TagGroup` and `Tag`, the
  list box `ListBox` with `ListBoxItem`, the field of tokens
  `TokenField` with `Token`, the form `Form`, and the drop zone
  `DropZone`, which are React Aria’s. React Aria’s `FileTrigger`, which
  picks a file from the button it holds, and its `Autocomplete` and
  `useFilter()`, with which a `SearchField` narrows a `ListBox` or a
  `Menu`, draw nothing of their own, and a module composes them with the
  others. A file reaches R through a request of the block class that
  receives it, as the upload block’s does.
- The layout of a UI: `FormLayout`, which puts the inputs one below the
  other, `Field`, a label that holds an input of the module’s own, and
  React Aria’s:
  - The disclosure, whose header shows and hides its panel:
    `Disclosure`, `DisclosureGroup`, `DisclosureHeader` and
    `DisclosurePanel`.
  - The tabs: `Tabs`, `TabList`, `Tab` and `TabPanel`.
  - The toolbar, `Toolbar`, with `Separator` between its groups.
  - The breadcrumbs, `Breadcrumbs` and `Breadcrumb`, and the link,
    `Link`.
  - The meter, `Meter`, and the progress bar, `ProgressBar`.
- The buttons: `Button`, in the look that its `variant` names,
  `"primary"`, `"secondary"`, `"destructive"` or `"quiet"`, and
  `FieldButton`, a button inside a field. The `Button` takes
  `aria-keyshortcuts` too, which names its shortcut to assistive
  technology.
- The overlays, which are React Aria’s:
  - The modal and its dialogs: `Modal`, `Dialog`, `DialogTrigger` and
    `Heading`, the dialog that asks, `AlertDialog`, and the sheet,
    `Sheet`.
  - The menu: `MenuTrigger`, `Menu`, `MenuItem`, `MenuSection` and
    `SubmenuTrigger`, with `Keyboard` for an item’s shortcut.
  - The popover, `Popover`, and `CommandPalette`, a menu that a search
    field narrows, in a modal.
  - The tooltip: `Tooltip` and `TooltipTrigger`, with `Focusable`, which
    makes an element of the module’s own the trigger.
  - The toasts: `ToastQueue`, `ToastRegion`, `Toast` and `ToastContent`.

  React Aria draws each overlay in a portal at the end of the page’s
  body, and opens a menu or a dialog of a trigger from its `Button`. The
  overlays stack at the `z-index` that the theme variable
  `--bk-z-index-overlay` gives them, and the toasts one above them, so a
  module gives no element of its own a higher one. The trigger of a
  tooltip takes the focus, so that the keyboard reaches the tooltip too.
  React Aria shows no tooltip for a disabled control, so a module says
  why a control is disabled in another way, such as in a line of text
  beside it.
- The dates and times: the date field `DateField`, the time field
  `TimeField`, the pickers `DatePicker` and `DateRangePicker`, and the
  calendars `Calendar` and `RangeCalendar`, which are React Aria’s. Each
  takes the props of its part of React Aria, and the fields and the
  pickers take the `label`, `description` and `errorMessage` of React
  Aria’s Tailwind starter kit. A bound date is a string, as
  `"2026-11-19"`, which R reads with
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html). Where an input’s
  `granularity` takes a time, the date has one, as
  `"2026-11-19 14:30:00"`, which R reads with
  [`as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html). These are
  R’s own forms, so a block writes them into its code as they are, as
  `as.Date(.(from))`. The string holds the time as the user picked it,
  and no time zone, so the block’s code names the zone, such as that of
  its data, as `as.POSIXct(.(at), tz = "Europe/Zurich")`. A bound time
  is `"14:30:00"`, and a bound range is `{ "start": …, "end": … }` of
  two such dates, which R reads as a named list. A field submits what
  the user types as the user leaves it or presses Enter, and a step of a
  segment by a key, such as the arrow up, at once, as a pick. A picker
  or a calendar submits a pick at once. An input submits only a value in
  its range, from `minValue` to `maxValue`. Where the state holds a
  value that does not read so, as `"2026-11-19T14:30:00"`, the input
  marks itself invalid, and says below itself that the value is not
  available.
- The table `Table`, with `TableHeader`, `Column`, `TableBody`, `Row`
  and `Cell`, the tree `Tree`, with `TreeItem`, the tree of links
  `NavigationTree`, with its parts, and the grid list `GridList`, with
  `GridListItem`, `GridListSection` and `GridListHeader`, which are
  React Aria’s. None of them binds a value. A UI hands each its rows,
  and acts on what the user does to them through the props of React
  Aria, such as `onAction` and `onSelectionChange`. The hook
  `useDragAndDrop` lets the user drag their rows, and `DropIndicator`
  shows where a dragged row would land.

A `ComboBox` whose items a request gives takes them as `undefined` until
the request answers, since an empty array says that there are none. Once
they are known, the select shows a value that they lack, such as a
column that the data no longer has, as it is, marks itself invalid, and
says below itself which values are not available, as “Not available:
wt”. It submits nothing of its own, so that the state stays as the user
left it. The last answer is for older data while the request asks again,
as after the block’s inputs changed, and after an ask failed. The module
then sets `outdated` on the select, which keeps the items on screen but
marks no value that they lack. A `NumberField` whose `maxValue` a
request gives takes `outdated` too, as in the head block above, and then
marks no number above it. The `Select` and the groups show a value that
their items lack in the same way, but draw no item for it. So in a
`Select` or a group of several, the line below holds a button, Remove,
which drops the values that the items lack, while the user drops such a
value from one of one by picking an item. A `Slider` shows a number
outside its range, or off its step, as it is beside its label, with the
thumb at the nearest end, and says below itself that the number is not
available. Each takes `outdated` too.

An input that sets several state args, or edits part of one, binds
through two functions in place of the state arg’s name. The first reads
the input’s value from the state. The second builds the change to submit
from the value that the user gave and from the state as the host holds
it then. So the merge block’s select of the join type sets `all_x` and
`all_y` in one submit, which is one edit and one undo step:

``` tsx
const joins = [
  { id: "inner", name: "Inner", args: { all_x: false, all_y: false } },
  { id: "left", name: "Left", args: { all_x: true, all_y: false } },
  { id: "right", name: "Right", args: { all_x: false, all_y: true } },
  { id: "full", name: "Full", args: { all_x: true, all_y: true } },
];

// The join that all_x and all_y make, by its id, and the state args of a join.
const joinOf = (state: State) => joins.find(({ args }) => args.all_x === state.all_x && args.all_y === state.all_y)?.id;
const argsOf = (id: Json | undefined) => joins.find((join) => join.id === id)?.args ?? {};

<Select bound={useValue(host, joinOf, argsOf)} label="Join type" items={joins} isRequired>
  {(join) => <SelectItem id={join.id}>{join.name}</SelectItem>}
</Select>
```

A text field of one condition of a list builds the list with that
condition replaced, from the list as it is when the field submits. So it
keeps a condition that an assistant added while the user typed. The
binding submits nothing that the state holds already, and its `unset()`
submits the change that the second function builds from `undefined`.

The state’s type sits in `state.ts`, from which the package’s build
writes the JSON Schema:

``` ts
export type State = Readonly<{
  /**
   * Number of rows to keep.
   * @asType integer
   * @minimum 0
   */
  n: number;
  /** Row end to keep, either head (first) or tail (last). */
  direction: "head" | "tail";
}>;
```

The schema is what describes the state, to the client and to models
alike, such as the assistant’s. So a state arg’s description goes into
its JSDoc comment, which the build writes as the `description` of the
arg’s property, beside its type. A tag of the comment, such as
`@minimum`, becomes the keyword of its name.

An arg without a default is optional in the type, as the merge block’s
`by?: readonly string[]` is, since a new block leaves it unset.

A package keeps such sources outside `inst/`, such as in `srcts/`, and
builds them into `inst/js/`. It builds with esbuild and core’s build
preset, `@blockr/core/build`, which extends the build preset of
blockr.ui, `@blockr/ui/build`, with core’s own entry points. The preset
leaves the module’s imports of React, of blockr.ui’s components,
`@blockr/ui`, of React Aria’s three packages, `react-aria-components`,
`react-aria` and `react-stately`, and of core’s React SDK, its
components, its binding and its controls, as imports. The page that R
serves resolves them through an import map, to the one copy of each that
blockr.ui or blockr.core ships, so the module’s bundle holds none of
them. The module then runs the components of the blockr.ui and the SDK
of the blockr.core that it runs on, and its inputs take the classes of
blockr.ui’s stylesheet. A module imports React Aria’s packages only for
what no component of blockr.ui does. The preset fails a build that
imports a part inside them, such as `react-aria-components/Button` or
`@react-aria/button`, and names the package to import instead. Such a
part would bundle a second copy of React Aria, whose React contexts the
components of blockr.ui do not read. A library that the React Compiler
built, such as React Flow 13, imports the compiler’s runtime. The preset
resolves that import to the runtime of the one copy of React, so the
module’s bundle holds no copy of the runtime. A script `build.ts` builds
the module, and Node runs it as it is from version 22.18:

``` ts
import { writeFile } from "node:fs/promises";
import * as esbuild from "esbuild";
import { preset } from "@blockr/core/build";
import { staticImports, vendorCheck } from "@blockr/ui/build";

const result = await esbuild.build({
  ...preset,
  plugins: [...preset.plugins, vendorCheck],
  entryPoints: { "head-block": "srcts/head-block/index.tsx" },
  outdir: "inst/js",
  metafile: true,
});

await writeFile("inst/js/preload.json", JSON.stringify(staticImports([result.metafile])));
```

The build takes the vendor check, which blockr.ui ships beside its
preset. A package’s own files hold its own code alone, not minified, so
that a diff of `inst/` shows what an edit changed. The libraries that a
package bundles from npm go, minified, into a file of their own, its
vendor file, such as `vendor-3f2a9c1d.js`, from which its modules import
them. The vendor check fails a build that puts code from `node_modules`
into one of the package’s own files, and names the npm package and the
file. The build of the vendor file leaves the check out, since that file
holds such code alone.

The build also writes what each of its files imports up front into
`inst/js/preload.json`, with `staticImports()` of blockr.ui, from the
`metafile` that esbuild gives. R reads that list as it makes the page,
and names those files in the page’s head, beside the modules of the app.
The browser then fetches them all at once, rather than each once the
file that imports it has loaded.

The package installs its tools from npm:

``` sh
npm install --save-dev esbuild @types/react typescript vitest happy-dom
```

It installs core’s types from the installed blockr.core, under the name
`@blockr/core`, with
[`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md),
before each script that reads them. Since npm runs a script named
`pretest` before the script `test`, and likewise for any other name, the
package’s `package.json` calls the function in such a script before each
of the others:

``` json
"scripts": {
  "pretypecheck": "Rscript -e 'blockr.core::install_js_types()'",
  "typecheck": "tsc --noEmit",
  "pretest": "Rscript -e 'blockr.core::install_js_types()'",
  "test": "vitest run",
  "prebuild": "Rscript -e 'blockr.core::install_js_types()'",
  "build": "node build.ts"
}
```

A script that lints with the types, as the type-checked rules of
`typescript-eslint` do, gets a `prelint` of the same kind. The function
also installs the types of the package’s other dependencies that ship
them. Core imports blockr.ui, so the function installs blockr.ui’s
components, the stubs for their tests and its build preset as well,
under the name `@blockr/ui`.

The types name the React that blockr.ui puts on the page as their peer,
at its version, so npm installs that React with them, and the package
installs none of its own. Its tests then run on the React that its
modules run on in the app. Where the package asks for another version of
React, npm refuses it rather than install a second copy, on which
React’s hooks would fail. The function installs a copy of the types,
from which TypeScript finds React’s types. A link to the R library would
leave them unresolved. A copy does not follow an update of blockr.core,
and npm removes it at its next install. So the package installs it
before each script, rather than once.

The schema can be written by hand, or generated from the type in
`build.ts`, with `typeSchemas()` from `@blockr/core/build`:

``` ts
import { typeSchemas } from "@blockr/core/build";

const schema = typeSchemas("srcts/head-block/state.ts", { tsconfig: "tsconfig.json" })("State");
await writeFile("inst/js/head-block.schema.json", `${JSON.stringify(schema, null, 2)}\n`);
```

That schema allows no state arg that the type lacks and requires each
one that the type does not mark optional. The comment on each state arg
becomes its description. A type that the state takes from core, such as
`Json`, gets no description, since core’s reference documents it. So an
edit of a comment in core leaves the package’s schema as it is. The
package commits what it builds into `inst/js/`, since `R CMD check` and
CRAN run no Node, and leaves the rest out of the R package in
`.Rbuildignore`:

    ^srcts$
    ^node_modules$
    ^package(-lock)?\.json$
    ^tsconfig\.json$
    ^build\.ts$
    ^vitest\.config\.ts$

### Written without React

A module written in plain JS or TypeScript draws with core’s controls,
which are blockr.ui’s inputs bound as `useValue()` binds them, through
`controls()`. A package that bundles its modules imports `controls()`
from `@blockr/core/controls`. A package that builds nothing reaches the
controls through its host, as the module `controls` of blockr.core,
whose ID the host’s `id()` makes of the package and the module’s ID, and
writes its modules in JS, type-checked through `// @ts-check`:

``` js
// @ts-check

export const api = 1;

const ends = [
  { id: "head", name: "Head" },
  { id: "tail", name: "Tail" },
];

/** @type {import("@blockr/core").BlockModule<{ n: number; direction: "head" | "tail" }>} */
export default {
  async render({ el, host, signal }) {
    const { controls } = /** @type {typeof import("@blockr/core/controls")} */ (
      await host.module(host.id("blockr.core", "controls"))
    );
    const ui = controls(host, signal);
    const n = ui.number("n", { label: "Number of rows", minValue: 0, step: 1 });
    ui.comboBox("direction", { label: "Direction", placeholder: "Choose an end", items: ends });
    ui.follow("n_max", {
      loading() {
        n.setOutdated(true);
      },
      answer(rows) {
        n.setMaxValue(Array.isArray(rows) && typeof rows[0] === "number" ? rows[0] : undefined);
        n.setOutdated(false);
      },
    });
    el.replaceChildren(ui.el);
    return ui.cleanup;
  },
};
```

The text field and the number field of the controls, which
[`text()`](https://rdrr.io/r/graphics/text.html) and `number()` make,
take React Aria’s names for the props of blockr.ui’s `TextField` and
`NumberField`. A select of the controls, which `comboBox()` makes, takes
React Aria’s names for the props of blockr.ui’s `ComboBox`, and items
each of an `id` and an optional `name`. It has no items until the module
gives them, in its options or through `setItems()` once a request
answers. Given the `selectionMode` `"multiple"`, it picks an array of
strings, which it submits once, as its list closes. The option `loading`
of `follow()` runs each time the request is asked, and the option
`answer` once it answers. In `loading`, a module calls
`setOutdated(true)` on each input whose items or `maxValue` the request
gives, as the head block above does, and in `answer`,
`setOutdated(false)`. Each control also takes the two functions of
`useValue()` in place of its key, as
`ui.comboBox(joinOf, argsOf, { label: "Join type", items: joins, isRequired: true })`
does for the join type.

A widget of a package’s own binds to a state arg, or through the two
functions, with `bind()` of `@blockr/core/binding`, which keeps the
contract’s rules without React, and whose `unset()` leaves the state arg
unset, as where the user clears it. A package that builds nothing writes
the schema of the state by hand, with the description of each state arg
in its property’s `description`.

### Where the files go

A module and what it ships sit in one folder of `inst/`, under one name:

| File | Holds |
|----|----|
| `inst/js/head-block.js` | the module, which the class names as `js_module("js/head-block.js")` |
| `inst/js/head-block.schema.json` | the JSON Schema of the state |
| `inst/js/head-block.css` | the module’s stylesheet, if it has one |

R serves each file at a URL that holds a hash of its content, so that no
browser runs a changed file from its cache. The package’s vendor file
and `preload.json` sit beside them. R serves the vendor file at its
name, which holds a hash of its content, since a module imports the file
by that name. A class defined outside a package, such as in an app
script, names a module beside the script, and
[`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
resolves the path against the working directory.

## Registration

Each app holds the block classes that it offers in a **block registry**
of its own, under a **registry ID** of two parts, the class’s package
and its id, such as `list(package = "blockr.core", id = "head_block")`.
The class gives its registry ID: the package is the one whose code calls
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
and the id is the one that the class takes. So renaming a constructor
leaves the registry ID as it is, while changing a class’s id changes it,
and boards saved before then no longer find the class. The registry
holds each class with its metadata, so that R evaluates a block, and
resolves a request, without building a block. R sends the client each
class’s entry, with its data inputs, its module, the schema of its
state, the state a new block starts with and its requests.

A package declares the metadata in roxygen tags on the constructor.
These are the head block’s:

``` r

#' @block head/tail block
#' @blockDescr Data head/tail
#' @blockCategory transform
#' @blockIcon eye
#' @export
new_head_block <- block_constructor(head_block)
```

No tag describes a state arg, since the schema of the state does.

With
[`blockr.core::block_registration_roclet`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)
in the `Roxygen` field of its `DESCRIPTION`, `devtools::document()`
writes the tags into `inst/registry/blocks.yml`, with the id of each
class, which it reads off the constructor. The package lists its classes
for core in the object that it exports, `._BLOCKR_MODULES_`, an
environment that its `.onLoad()` fills from that file with
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md).
Loading the package registers none of the classes. R finds the package
by that export, once it is installed, without loading it. Then
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
lists its classes, and an app offers them, as it offers every available
class unless its script narrows them through
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)’s
`blocks`, as in
`serve(new_board(), blocks = subset(available_blocks(), package != "blockr.ggplot"))`.

``` r

#' @export
._BLOCKR_MODULES_ <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) {
  ._BLOCKR_MODULES_$blocks <- blockr.core::read_blocks_yml(pkgname)
}
```

See
[`?block_registration_roclet`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)
for every tag, and
[`?read_blocks_yml`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)
for the rest of what a package lists there, its plugin classes, board
options and the modules it offers others.

A package that does without the roclet can write
`inst/registry/blocks.yml` itself, with the fields that
[`?block_registration_roclet`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)
describes, or give its classes’ entries in `._BLOCKR_MODULES_` directly.
It can also register its classes with
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
in its `.onLoad()`, in which case
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
lists them, and an app offers them as it offers the classes that a
package lists, once the package is loaded.

A package builds its classes while R installs it, as R sources its
files. A class that names a function of its own package, such as a
request, finds that function only once R has sourced the file that
defines it. An `@include` tag, from which roxygen writes the `Collate`
field, makes R source that file first.

Registration reads the class from its constructor. A class defined
outside a package, such as in an app script, records no package, so the
package of its registry ID is `NULL`:

``` r

register_block(new_head_block, "Head", "Keeps the first or last rows")

id <- registry_id_from_block(new_head_block())
id
#> $package
#> NULL
#> 
#> $id
#> [1] "head_block"

unregister_blocks(id)
```

## Testing

A class is tested without Shiny. Its R tests run its expression and its
requests with core’s helpers, and its module tests mount the module on a
stub of its host, which core ships. The two share one fixture file,
since the two halves of the class meet only in JSON.

### The R tests

The function
[`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
evaluates the class with a state and sample inputs, and
[`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
runs a request:

``` r

test_that("the head block keeps the last rows", {
  res <- evaluate_block(head_block, list(n = 2L, direction = "tail"),
                        list(data = "a"), list(a = datasets::BOD))
  expect_identical(res$status, "ok")
  expect_identical(res$expr, quote(utils::tail(a, n = 2L)))
  expect_identical(run_block_request(head_block, "n_max",
                                     list(data = datasets::BOD)), 6L)
})
```

The function
[`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md)
writes the fixture file. It checks that the block expression of each
listed state runs on the sample inputs. It then records what each listed
request answers, and keeps both as a testthat snapshot:

``` r

test_that("the head block's fixture", {
  expect_block_fixture(
    head_block,
    states = list(
      list(n = 6L, direction = "head"),
      list(n = 10L, direction = "tail")
    ),
    inputs = list(data = datasets::iris),
    requests = list(list(name = "n_max"))
  )
})
```

In `tests/testthat/test-head-block.R`, this writes
`tests/testthat/_snaps/head-block/head_block.json`:

``` json
{
  "states": [
    { "n": 6, "direction": "head" },
    { "n": 10, "direction": "tail" }
  ],
  "requests": [
    { "name": "n_max", "args": {}, "options": {}, "answer": [150] }
  ]
}
```

The package commits the snapshot. A change to what a request answers
then fails the test until the new snapshot is accepted with
[`testthat::snapshot_accept()`](https://testthat.r-lib.org/reference/snapshot_accept.html).

A package sets `Config/covr/full_traversal: true` in its `DESCRIPTION`.
Covr then reaches the functions that its block classes hold in the class
objects that its namespace binds. Registration and block construction
use those same objects, so a coverage run counts the functions that R
runs.

### The module tests

The module tests run in Vitest with `happy-dom`, through a
`vitest.config.ts`. Loading `@blockr/core/stubs` makes `happy-dom`
measure elements and check numbers as blockr.ui’s components need it to,
through the stubs of blockr.ui, `@blockr/ui/stubs`, which it loads.
Those stubs also hold the helpers that act on blockr.ui’s components as
a user does, such as `type()`, which types into a field, and `picked()`,
which picks the rows of a select with the labels given.

``` ts
import { defineConfig } from "vitest/config";

export default defineConfig({
  test: { environment: "happy-dom" },
});
```

The stub of a block’s host, `stubBlockHost()` of `@blockr/core/stubs`,
takes the fixture file and a state. It answers the module’s requests
from the file, and it refuses a submit of a state that the file does not
list. So the module tests check that the module submits only states that
the R tests ran. The stub keeps what the module submitted, in
`submitted`, and what it requested, in `requested`. A module drawn with
React is mounted inside React’s `act()`, which runs what React scheduled
before the test reads the page:

``` ts
import { act } from "react";
import { expect, test } from "vitest";
import { mount, stubBlockHost } from "@blockr/core/stubs";
import type { BlockFixture } from "@blockr/core/stubs";
import recorded from "../testthat/_snaps/head-block/head_block.json";
import * as head from "../../srcts/head-block/index.tsx";
import type { State } from "../../srcts/head-block/state.ts";

(globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT = true;

const fixture: BlockFixture = recorded;

test("marks n above the rows of its input and submits a pick", async () => {
  const host = stubBlockHost<State>(fixture, { state: { n: 10, direction: "head" } });
  const view = await act(() => mount(head, host));

  const n = view.el.querySelector("input") as HTMLInputElement;
  const direction = view.el.querySelector('[role="combobox"]') as HTMLInputElement;
  // The state changes from outside, as undo changes it.
  act(() => host.setState({ n: 200, direction: "head" }));
  expect(n.getAttribute("aria-invalid")).toBe("true");
  act(() => host.setState({ n: 10, direction: "head" }));

  await act(async () => {
    direction.click();
  });
  // React Aria draws the list at the end of the page's body, and marks each
  // option with the id of its item.
  await act(async () => {
    document.querySelector<HTMLElement>('[role="option"][data-key="tail"]')?.click();
  });
  expect(host.submitted).toEqual([{ n: 10, direction: "tail" }]);

  act(() => view.unmount());
});
```

The stub’s `setState()` and `setContext()` change the state or the
context from outside the module, as undo or a new revision of an input
does. A module that reaches other packages’ modules through its host
gets them from the stub’s option `modules`, by package and then by id,
such as `{ "blockr.core": { controls } }`, with `controls` imported from
`@blockr/core/controls`. A module that reads the board through its
host’s `core` gets the `CoreApi` from the stub’s option `core`. The
function `stubCore()` of `@blockr/core/stubs` gives one in its `core`.
It starts core on a board whose R replies come from the fixtures of the
wire protocol. Without the option `core`, reading the host’s `core`
throws an error that names the option.

## Porting a block from `new_block()`

A block made by `new_block()` runs its UI logic in R: a Shiny module
server keeps its state in reactives and returns its expression as one. A
block class keeps none of that in R. This is the head block as it was
defined with `new_block()`, with its UI function and roxygen left out:

``` r

new_head_block <- function(n = 6L, direction = c("head", "tail"), ...) {

  direction <- match.arg(direction)

  new_transform_block(
    function(id, data) {
      moduleServer(
        id,
        function(input, output, session) {

          nrw <- reactiveVal(n)
          til <- reactiveVal(isTRUE(direction == "tail"))

          observeEvent(input$n, nrw(input$n))
          observeEvent(input$tail, til(input$tail))

          observeEvent(
            nrow(data()),
            updateNumericInput(inputId = "n", value = nrw(), min = 1L,
                               max = nrow(data()))
          )

          list(
            expr = reactive(
              if (isTRUE(til())) {
                bbquote(utils::tail(.(data), n = .(n)), list(n = nrw()))
              } else {
                bbquote(utils::head(.(data), n = .(n)), list(n = nrw()))
              }
            ),
            state = list(
              n = nrw,
              direction = reactive(if (isTRUE(til())) "tail" else "head")
            )
          )
        }
      )
    },
    ui_function,
    dat_val = function(data) stopifnot(is.data.frame(data)),
    expr_type = "bquoted",
    class = "head_block",
    ...
  )
}
```

Each part of it has a new home:

| `new_block()` | A block class |
|----|----|
| the constructor’s args and its checks, such as [`match.arg()`](https://rdrr.io/r/base/match.arg.html) | the formals of `expr` and the checks in its body |
| the server’s `expr`, a reactive | the value that `expr` returns, from the state args |
| the server’s `state`, reactives of every constructor arg | the formals of `expr`, which are the state |
| what the server computes from the data for the UI, such as `updateNumericInput(max = nrow(data()))` | a request, such as `n_max` |
| the Shiny UI and the observers that keep it in step with the state | the UI module |
| `dat_valid` | a function given as `inputs` |
| `allow_empty_state` | a state arg without a default |
| `expr_type` | the class of what `expr` returns |
| `external_ctrl` | nothing, since every state arg can be set from outside |
| the specializations, such as `new_transform_block()` | the output family named in `output` |
| methods of `block_output()` and `block_ui()` | the output family of an output class, which holds its renderer |
| `block_summary()` | [`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md), which dispatches on the result |
| `testServer()` | [`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md), [`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md), [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md) and the stub hosts |

A port takes these steps:

1.  The author writes `expr` with the constructor’s args as its formals
    and its defaults, and moves the constructor’s checks into its body.
2.  The author writes the block expression that the server built in the
    body of `expr`, from the state args where the server read reactives.
3.  The author turns each value that the server computed from the data
    for the UI into a request, and each check in `dat_valid` into a
    function given as `inputs`.
4.  The author writes the UI as a module, which ships the schema of the
    state, and names it in `ui`.
5.  The author names the output family of the block’s outputs in
    `output`, in place of the specialization that the block was built
    with.
6.  The author makes the constructor with
    [`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
    and keeps the roxygen tags that register it.
7.  The author replaces the block’s `testServer()` tests with tests of
    `expr` and the requests, and with the fixture file and the module
    tests.

The head block’s class at the top of this guide is the result.
