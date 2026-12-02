# Serialization

R writes the board that an app script builds as a JSON board once: the
opening board, which it sends the client. A JSON board is the format in
which the client saves every board, so R writes the opening board as the
client would save it. Both write each value of a board by the same JSON
Schemas, so that no shape depends on R's JSON writer. So `blockr_ser()`
returns the board as R values that yyjsonr, jsonlite and Shiny's encoder
all write as the same JSON. A value that a schema has as an array is
marked with [`I()`](https://rdrr.io/r/base/AsIs.html), so that a vector
of length one stays an array, and an object is a named list, an empty
one included. Nothing in R reads a board back, since the client opens
every board itself.

## Usage

``` r
blockr_ser(x, ...)

# S3 method for class 'board'
blockr_ser(x, ...)

# S3 method for class 'blocks'
blockr_ser(x, ...)

# S3 method for class 'block'
blockr_ser(x, ...)

# S3 method for class 'links'
blockr_ser(x, ...)

# S3 method for class 'link'
blockr_ser(x, ...)

# S3 method for class 'stacks'
blockr_ser(x, ...)

# S3 method for class 'stack'
blockr_ser(x, ...)

# S3 method for class 'board_options'
blockr_ser(x, ...)

# S3 method for class 'board_option'
blockr_ser(x, ...)

# S3 method for class 'plugin'
blockr_ser(x, ...)

# Default S3 method
blockr_ser(x, ...)
```

## Arguments

- x:

  Object to serialize

- ...:

  Generic consistency

## Value

For a board, `blockr_ser()` returns the board as a JSON board, as a list
that R's JSON writers write as its JSON. Its methods for the parts of a
board return what the board holds in their place, before the schemas
shape it.

## Writing a board

A JSON board holds the board under `board`, with two things beside it:
`format`, the version of the format, and `packages`, the version of each
package that the board's content comes from, by package. Those are the
packages of the plugins' classes and of the blocks' classes, which each
block and each plugin records apart from its class's id. A block class
that an app script defines records no package. They are also the
packages that list the board options that the board holds a value of,
since a board option's ID names no package. The board holds its `id` and
`name`, its blocks, links and stacks, each by ID, in their order, and
the state of its plugins, by the package of each plugin's class and then
by the id of the class. Each block holds the version of its class's
state in `version` (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)),
and so does each plugin, beside its state (see
[`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)),
so that the client migrates by the versions of the shapes that a JSON
board holds. It holds each board option that the script gives a value,
by ID, as its `value` with the `version` of the value's shape (see
[`board_option_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_option_version.md)),
and no other. Beside the value, it holds the `package` that lists the
board option, or `null` where no available package lists it, since a
board option's ID names no package.

A plugin is written under the package and the id of its class, as
`plugins$blockr.dag$dag_plugin`, as its `state`, with the `version` of
its class's state (see
[`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).
A plugin whose constructor gives it no state is not written at all, so
that no board names a plugin that keeps nothing, such as core's basic
frontend. R checks no plugin's state, since the plugin's class is
defined in the client, which checks the state against the class's schema
as it opens the board.

A stack is written with its name, its blocks and its color, which is
`null` for a stack without one.

A block is written by the registry id that its class gives, the package
of the class and its id, as
`{"package": "blockr.core", "id": "head_block"}`, with a `package` of
`null` for a class that an app script defines (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)).
Beside it go the block's state, its name and its lock, `locked`, which a
block whose lock is `NA` holds as `null`. R reads the registry id, the
version of the block's state and the schema of the state from the
block's class. It reads nothing from the block registry, so writing a
board registers no class (see
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)).

Core's objects are written by the JSON Schema of a JSON board, which
core generates from its TypeScript types, so that a stack's blocks stay
an array and an empty collection an object. A block's state is written
by the schema that its class's UI ships (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)),
and bare where it ships none. The state of each plugin and the value of
each board option are written by the schema that the package that lists
the plugin's class or the board option ships beside the module that it
lists for it, as `dag.schema.json` beside `dag.js` (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
Each is written bare where no package gives one.

A board that the format cannot hold fails as it is written, and so as
the script runs. Every value has to be `NULL`, a vector of logicals,
numbers or strings, or a list of such values, with no attribute but
names. So a function, an environment, a call or a value of a class, such
as a factor or a data frame, is an error. A named vector is written as
an object.

## Examples

``` r
new_identity_block <- block_constructor(
  new_block_class(
    "identity_block",
    inputs = "data",
    expr = function(note = "") bbquote(.(data)),
    ui = js_module("identity-block.js")
  )
)

board <- new_board(
  blocks = c(a = new_identity_block(), b = new_identity_block("Second")),
  links = links(from = "a", to = "b"),
  stacks = stacks(s = new_stack("a", "Start")),
  options = new_n_rows_option(25L),
  name = "My board"
)

str(blockr_ser(board))
#> List of 3
#>  $ format  : int 1
#>  $ packages:List of 1
#>   ..$ blockr.core: chr "0.2.0"
#>  $ board   :List of 7
#>   ..$ id     : chr "sepia_cod"
#>   ..$ name   : chr "My board"
#>   ..$ blocks :List of 2
#>   .. ..$ a:List of 5
#>   .. .. ..$ registry_id:List of 2
#>   .. .. .. ..$ package: NULL
#>   .. .. .. ..$ id     : chr "identity_block"
#>   .. .. ..$ version    : int 1
#>   .. .. ..$ state      :List of 1
#>   .. .. .. ..$ note: chr ""
#>   .. .. ..$ name       : chr "Identity"
#>   .. .. ..$ locked     : logi NA
#>   .. ..$ b:List of 5
#>   .. .. ..$ registry_id:List of 2
#>   .. .. .. ..$ package: NULL
#>   .. .. .. ..$ id     : chr "identity_block"
#>   .. .. ..$ version    : int 1
#>   .. .. ..$ state      :List of 1
#>   .. .. .. ..$ note: chr "Second"
#>   .. .. ..$ name       : chr "Identity"
#>   .. .. ..$ locked     : logi NA
#>   ..$ links  :List of 1
#>   .. ..$ far_deer:List of 3
#>   .. .. ..$ from : chr "a"
#>   .. .. ..$ to   : chr "b"
#>   .. .. ..$ input: chr "data"
#>   ..$ stacks :List of 1
#>   .. ..$ s:List of 3
#>   .. .. ..$ name  : chr "Start"
#>   .. .. ..$ blocks: 'AsIs' chr "a"
#>   .. .. ..$ color : chr NA
#>   ..$ options:List of 1
#>   .. ..$ n_rows:List of 3
#>   .. .. ..$ value  : int 25
#>   .. .. ..$ version: int 1
#>   .. .. ..$ package: chr "blockr.core"
#>   ..$ plugins: Named list()
```
