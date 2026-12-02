# Outputs

A block's result can be any R object. An output is what R shows of it:
the output family that a block class names in its `output` property
makes an output from the result (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
R sends the output to the client as JSON, and a renderer draws it there.
So nothing in the protocol assumes a table.

## Usage

``` r
new_block_output(x, class)

new_reply_body(x, type, name = NULL)
```

## Arguments

- x:

  For `new_block_output()`, the output's properties, as a named list,
  and for `new_reply_body()`, a raw vector or the path of a file

- class:

  The output's class vector, without `block_output`

- type:

  The body's MIME type

- name:

  The file name that a download gets

## Value

The constructor `new_block_output()` returns an object of class
`block_output` and `new_reply_body()` one of class `reply_body`.

## Details

An output is an S3 object of an output class, whose class vector ends in
`block_output`. The package that defines an output class gives it two
functions. A constructor makes an output of the class and checks its
properties. An output family is a generic that makes an output from a
result, by the result's class, under the name of the output class, as
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
makes table outputs (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
Core defines three output classes, for tables, text and plots (see
[`new_table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md),
[`new_text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md)
and
[`new_plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)).
Their constructors build on `new_block_output()`. Another package
extends an output class with a subclass. Its outputs hold every property
of the class and add properties of their own.

An output may hold one binary body, such as a plot's PNG. R sends the
body beside the JSON, not in it. The function `new_reply_body()` makes a
body from a raw vector or from a file's path. It takes the body's MIME
type and, for a download, a file name.

The package that defines an output class gives R its JSON Schema and its
requests through its methods of two generics (see
[`output_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)),
and the renderer of its outputs through the output family that makes
them.

## Examples

``` r
out <- new_block_output(list(text = "Hello"), "greeting_output")
class(out)
#> [1] "greeting_output" "block_output"   

new_reply_body(charToRaw("a,b\n1,2\n"), "text/csv", name = "data.csv")
#> <reply_body> text/csv, "data.csv", 8 B
```
