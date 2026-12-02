# Block registry

Listing of blocks is available via a block registry, which holds each
block class under its registry id, with the metadata registration gives
it, in order to provide a browsable block directory and so that R
evaluates a block, and resolves its class's requests, without building a
block. A block class is registered by its constructor, made by
[`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
from which registration reads the class, and the registry keeps one
entry per class.

## Usage

``` r
register_block(
  ctor,
  name,
  description,
  category = NULL,
  icon = NULL,
  link = NULL,
  guidance = NULL,
  keywords = NULL,
  overwrite = FALSE
)

default_icon(category = default_category())

default_category()

suggested_categories()

list_blocks()

registry_id_from_block(block)

unregister_blocks(blocks = list_blocks())

register_blocks(...)

available_blocks()

create_block(id, ..., package = NULL)
```

## Arguments

- ctor:

  Block constructor, made by
  [`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)

- name, description:

  Metadata describing the block

- category:

  Useful to sort blocks by topics, and gives the color of the class's
  block icon. If not specified, blocks are uncategorized.

- icon:

  Icon

- link:

  Optional URL to a block's help or documentation page

- guidance:

  Optional model-facing construction guidance (do/don't rules, enums,
  pitfalls)

- keywords:

  Optional character vector of free-text search terms for block
  discovery

- overwrite:

  Overwrite existing entry

- block:

  A block or a block class

- blocks:

  The block classes to remove, as rows with each class's package in
  `package` and its id in `id`, as `list_blocks()` gives them, or the
  registry id of one class, as `registry_id_from_block()` gives it

- ...:

  For `register_blocks()`, arguments forwarded to `register_block()`

- id:

  The id of the block class, as `list_blocks()` gives it in `id`

- package:

  For `create_block()`, the package of the block class, as
  `list_blocks()` gives it in `package`, or `NULL` for a class that an
  app script defines

## Value

`register_block()` and `register_blocks()` are invoked for their side
effects and return `block_registry_entry` object(s) invisibly, while
`unregister_blocks()` returns `NULL` (invisibly). Listing via
`list_blocks()` and `available_blocks()` returns a data frame of
`package` and `id` with a row for each class. Block construction via
`create_block()` returns a newly instantiated `block` object, and the
lookup `registry_id_from_block()` returns the registry id that a block's
class gives, a list of its `package`, a string or `NULL`, and its `id`,
a string. The categories that registration expects a class to name come
from `suggested_categories()`, as a character vector.

## Details

A block class's registry id comes from the class alone. It holds the
package whose code defines the class and the class's id (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)),
as two parts of their own, as
`list(package = "blockr.core", id = "head_block")`. A class that an app
script defines records no package, so the package of its registry id is
`NULL`. So renaming a constructor leaves the registry id as it is, while
changing a class's id changes it. The `registry_id_from_block()`
function reads the registry id from a block's class, whether or not the
block registry holds the class.

Which block classes an app offers is the app's choice. The methods of
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
for a board and for a path take them in `blocks`, which defaults to
`available_blocks()`: a data frame with a row for each block class of
each available package, with the class's package in `package` and its id
in `id`. The app of a block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone offers the block's class alone. A package is available
where it exports `._BLOCKR_MODULES_`, installed or loaded by
[`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html),
and lists its block classes there, as it reads them from its
`inst/registry/blocks.yml`, which the
[`block_registration_roclet()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)
writes (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
A package is also available where the block registry of the process
holds a class of it (below). R loads each available package to read what
it lists. A script narrows the rows with plain R, as
`subset(available_blocks(), package != "blockr.ggplot")` offers every
class but those of blockr.ggplot, or gives the path of a YAML file that
lists packages and, for each, the ids of the classes to offer, all of
them where it lists none:

    - blockr.core:
      - dataset_block
      - head_block
    - blockr.dplyr

The file offers what the same rows would, and a package that it leaves
out offers nothing. A row whose package is not available, or whose class
its package does not list, stops the app, naming the row, and so does a
package that lists two constructors whose classes give one registry id.
A package that lists block classes that R cannot read stops
`available_blocks()`, and every app that offers the package's classes,
with each fault of each entry (see
[`block_registration_roclet()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)).

Each app holds a block registry of its own, which
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
builds as it is called, and which the app's sessions read alone. R loads
the packages of the rows and registers their classes in it. The block
registry of the R process holds the classes that `register_block()` and
`register_blocks()` register. A package that lists no block classes may
register its own classes there as it loads, and an app script may
register a package's class there in place of the one that the package
lists. Each class of a package that the process registry holds is a row
of `available_blocks()`, as a class that a package lists is, and an app
offers it where its rows hold it, from the process registry. A class
that an app script defines itself records no package, so no row names
it, and every app for a board or a path that the script serves after
registering it holds it. So a later
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
or `register_block()` changes no app that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
built before.

Every block class in an app's block registry comes from a registration:
a package's listing, or the block registry of the process. A block on
the board that the script serves may be of a class that the app's rows
leave out, such as core's static block. Then
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
registers that class in the app's block registry from its registration,
so that the block runs, and the app offers it like the classes of its
rows. A block of a class that nothing registers stops the app, so a
script registers a class that it defines itself before it serves a board
with a block of it (see
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)).

An entry holds, beside the metadata, the block class, its data inputs
and the JSON Schema of the block's state that the class's UI module
ships beside it, as `<name>.schema.json` for a module `<name>.js`,
decoded with an array of length one marked with
[`I()`](https://rdrr.io/r/base/AsIs.html), so that R writes it back as
the module ships it, and whose properties must be the state args where
it ships one, a description of each request, with the inputs and state
args it names, the ids of the board options it reads, named by the
arguments that take their values, whether it is volatile or an action,
and the argument that takes a file, where it takes one, and the state a
new block starts with, from `expr` called without args. The schema is
what describes the block's state, to the client and to models alike.
Each of its properties gives a state arg's type, and may give the arg's
description (see
[`vignette("create-block")`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)).

R sends the client what it needs of each entry, in its reply to `hello`,
without building a block: the metadata, with `link` as `url`, the data
inputs, where R serves the UI module, the schema, the state a new block
starts with and the requests. R serves the module, and the stylesheet
beside it, at a URL that holds a hash of the file's content, so that no
browser runs a changed file from its cache. It writes the starting state
by the schema of the block's state. So registration refuses a class
whose starting state is not a plain value, as a block's state has to be
(see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)).

Blocks can be registered (i.e. added to the registry) via
`register_block()` with scalar-valued arguments and `register_blocks()`,
where arguments may be vector-valued, while de-registration (or removal)
is handled via `unregister_blocks()`, all in the block registry of the
process. The registered classes come from `list_blocks()`, as rows with
each class's package in `package` and its id in `id`, the package `NA`
for a class that an app script defines. The function
`unregister_blocks()` takes such rows, or the registry id of one class,
as `registry_id_from_block()` gives it. The function
`available_blocks()` lists the block classes of the available packages,
which an app may offer, as rows in the same shape. Finally, block
construction via a registry id is available as `create_block()`, which
takes the class's id, and its package in `package` for a class that a
package defines.

A class's category gives the color of its block icon, the square that
shows the class's icon, which every plugin that draws a block draws
alike, as the cards of core's basic frontend do. Core gives each
category that `suggested_categories()` lists a color of its own, the
same in light mode and in dark mode, as `"#0072b2"` for `"input"`. Any
other category takes the color of `"uncategorized"`. An app sets colors
of its own through the blockr option `category_colors`, a character
vector of colors named by their categories, which may name a category
that `suggested_categories()` lacks as well:

    options(blockr.category_colors = c(input = "#1f77b4", clinical = "#7b3294"))

Only an R option sets it, as only one sets `renderers`, since its value
is a named vector. R writes the colors into the page's head as CSS
variables of core's, as `--bc-color-category-input`, so that every block
icon draws in them from the first paint. A value that is not such a
vector stops the app as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
is called, and so does a color that holds `}` or `<`, either of which
would end the rule or the element that holds it.

## Examples

``` r
new_identity_block <- block_constructor(
  new_block_class(
    "identity_block",
    inputs = "data",
    expr = function() bbquote(.(data)),
    ui = js_module("identity-block.js")
  )
)

register_block(new_identity_block, "Identity", "Returns its input")

subset(list_blocks(), id == "identity_block")
#>   package             id
#> 1    <NA> identity_block

id <- registry_id_from_block(new_identity_block())
id
#> $package
#> NULL
#> 
#> $id
#> [1] "identity_block"
#> 

create_block("identity_block")
#> <identity_block<block>>
#> Name: "Identity"
#> Data inputs: "data"
#> Stateless block

unregister_blocks(id)
subset(list_blocks(), id == "identity_block")
#> [1] package id     
#> <0 rows> (or 0-length row.names)
```
