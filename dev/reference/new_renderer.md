# Renderers

A renderer is a module that draws the outputs of an output family (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
A renderer object, which `new_renderer()` makes, holds the renderer's
module, made by
[`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
its name and the renderer's own requests. It is identified by the
package of its module and its name, each a part of its own, as a block
class is by its registry id, with the package `NULL` for a module from
no package, such as one beside an app script. R sends it to the client
with its name as the id, as
`{"package": "blockr.core", "id": "table_output"}`.

## Usage

``` r
new_renderer(name, module, requests = list())
```

## Arguments

- name:

  The renderer's name, which identifies it within the package of its
  module

- module:

  The renderer's module, made by
  [`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)

- requests:

  A named list of the renderer's own requests, each a function

## Value

The constructor `new_renderer()` returns an object of class `renderer`.

## Details

The package that defines an output family gives the renderer that draws
its outputs as the family's `renderer`, as core's `table_output` holds
the renderer `table_output` of blockr.core. R names it in the entry of
each block class that names the family, in the block registry, so that
the client loads it before it asks for a block's first output, and in
each output that it sends. A renderer names no board options of its own.
It reads those that its family names for its outputs (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)),
through its host, each by its package and its ID, as
`host.option(host.id("blockr.core", "n_rows"))`, which throws for any
other ID, naming the block class, the renderer and the ID. So the board
options of a family's outputs are the same, whichever renderer a
deployment draws them with. It draws its family's outputs by their
output class, whatever data model a method of the family made them from,
so a new renderer needs no change to any of the family's methods.

Any package can offer another renderer, such as a richer table, through
a function that makes it. A deployment draws with it by naming it in the
blockr option `renderers`, under the class of the family whose outputs
it is to draw, such as `table_output`, as the examples do (see
[`blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)).
No package offers a renderer for core's outputs yet, so core's own draw
them until one does. R reads that choice before the family's own
renderer, so loading a package that offers a renderer changes nothing,
and no package takes the choice away. R ignores a key of the option that
names no output family of the app that gives a renderer, such as the
typo `tabel_output`. As
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
is called, R warns of each such key.

A renderer may bring requests of its own, for what the output does not
hold, such as the labels of a table's columns, which core's table output
does not carry. R runs a renderer's request as it runs a request of the
output class (see
[`run_output_class_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)),
with the result that the output was made from and the board option
values and parameters that the output was asked with. A request that
names a renderer is one of the requests of the renderer that drew the
output, which has to be the one named, and a request that names none is
one of the output class's. So a renderer's request and a request of the
output class may share a name, and neither hides the other.

## Examples

``` r
# A renderer that a package, here mypkg, offers, which draws a table with
# the labels of its columns
labelled_table <- function() {
  new_renderer(
    "labelled_table",
    js_module("js/labelled-table.js", package = "mypkg"),
    requests = list(
      labels = function(result) lapply(result, attr, "label", exact = TRUE)
    )
  )
}

labelled_table()
#> <renderer> labelled_table of mypkg
#> Requests: "labels"

# In an app script, which draws every table output with it
options(blockr.renderers = list(table_output = labelled_table()))

options(blockr.renderers = NULL)
```
