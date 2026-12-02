# CSV block

The CSV block reads a delimited text file into a data frame, as
[`utils::read.table()`](https://rdrr.io/r/utils/read.table.html) does.
The block class `csv_block` defines it, and its constructor
`new_csv_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
csv_block

new_csv_block(sep = ",", quote = "\"", block_name = NULL, locked = NA)
```

## Arguments

- sep, quote:

  Forwarded to
  [`utils::read.table()`](https://rdrr.io/r/utils/read.table.html)

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `csv_block` is an object of class `block_class`, and its
constructor `new_csv_block()` returns a block of that class.

## Details

Files in CSV format provided for example by a file browser or an upload
block may be parsed into `data.frame` by CSV blocks.

## Block class

The block's data input `file` is checked to be the path of a file that
exists, as the file browser and the upload block give it. Its results
show as a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_csv_block(sep = ";")
#> <csv_block<block>>
#> Name: "Csv"
#> Data inputs: "file"
#> Block state:
#>  $ sep  : chr ";"
#>  $ quote: chr "\""

csv <- tempfile(fileext = ".csv")
write.csv(datasets::BOD, csv, row.names = FALSE)

evaluate_block(csv_block, list(), list(file = "a"), list(a = csv))
#> <block_evaluation> ok
#> Block expression: utils::read.table(a, header = TRUE, sep = ",", quote = "\"", dec = ".", fill = TRUE, comment.char = "")
#> Summary: <data.frame> [6 × 2]
```
