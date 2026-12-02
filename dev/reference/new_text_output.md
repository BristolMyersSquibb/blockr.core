# Text outputs

A text output shows a result as
[`print()`](https://rdrr.io/r/base/print.html) shows it, at R's own
width, in lines that its renderer scrolls. The constructor
`new_text_output()` makes one. The output family `text_output()` makes
one from a result, by the result's class, and its default method prints
any result. A block class that names no other family in its `output`
property shows its results through it (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
new_text_output(text, ..., class = character())

text_output(result, options = list(), info = list(), params = list(), ...)

# Default S3 method
text_output(result, options = list(), info = list(), params = list(), ...)
```

## Arguments

- text:

  The text to show, as a string

- ...:

  For `new_text_output()`, further properties, which a subclass adds,
  and otherwise passed on to methods

- class:

  The classes of a subclass, which come before `text_output`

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

Both `new_text_output()` and `text_output()` return an object of class
`text_output`.

## Examples

``` r
new_text_output("Hello")
#> <text_output>
#> Properties: "text"

out <- text_output(summary(datasets::iris$Sepal.Length))
cat(out$text)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   4.300   5.100   5.800   5.843   6.400   7.900 
```
