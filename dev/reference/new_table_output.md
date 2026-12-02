# Table outputs

A table output shows a table: its columns, the rows of one page, the
total row count, which page it shows and how many rows a page holds. The
constructor `new_table_output()` makes one, and the output family
`table_output()` makes one from a result, by the result's class, which a
block class names in its `output` property (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
Its method for data frames pages and sorts the result. A package that
knows another kind of table, such as a lazy table that it pages in a
database, adds a method that returns a table output. Every renderer of
table outputs then draws it.

## Usage

``` r
new_table_output(
  columns,
  rows,
  total,
  page = 1L,
  page_size = max(nrow(rows), 1L),
  ...,
  class = character()
)

table_output(result, options = list(), info = list(), params = list(), ...)

# S3 method for class 'data.frame'
table_output(result, options = list(), info = list(), params = list(), ...)
```

## Arguments

- columns:

  The table's columns: a data frame with the character columns `name`
  and `class`

- rows:

  One page of the table's rows, as a data frame with a column for each
  of `columns`

- total:

  The table's total row count, or `NA` where it is unknown

- page:

  The page that `rows` holds, the first by default

- page_size:

  How many rows a page holds, by default as many as `rows` holds, so
  that the table has one page

- ...:

  For `new_table_output()`, further properties, which a subclass adds,
  and otherwise passed on to methods

- class:

  The classes of a subclass, which come before `table_output`

- result:

  The result to make an output from

- options:

  The values of the board options, by package and then by board option
  ID, as `list(blockr.core = list(n_rows = 5L))`

- info:

  What the client measured for the output's element

- params:

  The output's parameters

## Value

Both `new_table_output()` and `table_output()` return an object of class
`table_output`.

## Details

The family takes the result and what the renderer asks with: the board
option values in `options`, by package and then by ID, what the client
measured for the output's element in `info`, and the output's parameters
in `params`. The method for data frames reads three parameters. It shows
page `params$page`, the first by default. A page holds
`params$page_size` rows, or else as many as core's board option `n_rows`
gives, `options$blockr.core$n_rows`. The family holds the constructor of
`n_rows` (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)),
so that the client puts it on the board before it asks for the first
table output of a block, and sends its value with every output request.
The output holds the page and the page size, by which a renderer draws
its pager, so that no renderer reads `n_rows` itself. The rows are
sorted by the column that `params$sort$column` names, from the largest
value where `params$sort$desc` is `TRUE`. Asking for a page past the
last one, or for a sort by a column that the table lacks, is an error,
so that the renderer asks again.

The rows hold the values as the JSON writer writes them, so that
numbers, strings, logicals, factors and dates show as R prints them. A
missing value becomes `null`, and so do an infinite number and `NaN`,
which JSON cannot hold. A cell that is not a single value shows its
summary instead, as
[`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
gives it, such as `<lm>` or `<data.frame> [3 × 2]`. So the table stays
flat, whatever a list-column or a matrix or data frame column holds. A
[`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method that returns no string makes the family fail. Values of other
classes go to the writer as they are, which writes a time in UTC and
fails on a complex number. Each column keeps its name and its first
class. Row names are dropped, as tibble drops them. A table that needs
more takes a renderer of its own.

The total row count may be unknown, as for a lazy table, whose count
would run its whole query. A renderer then shows no page count, and a
page with fewer rows than a page holds is the last.

## Examples

``` r
new_table_output(
  columns = data.frame(name = "x", class = "integer"),
  rows = data.frame(x = 1:3),
  total = 10L
)
#> <table_output>
#> Properties: "columns", "rows", "total", "page" and "page_size"

out <- table_output(
  datasets::iris,
  options = list(blockr.core = list(n_rows = 5L)),
  params = list(page = 2L, sort = list(column = "Sepal.Length"))
)

out$total
#> [1] 150
out$rows
#>   Sepal.Length Sepal.Width Petal.Length Petal.Width Species
#> 1          4.6         3.1          1.5         0.2  setosa
#> 2          4.6         3.4          1.4         0.3  setosa
#> 3          4.6         3.6          1.0         0.2  setosa
#> 4          4.6         3.2          1.4         0.2  setosa
#> 5          4.7         3.2          1.3         0.2  setosa
```
