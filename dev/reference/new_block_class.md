# Block classes

A block class is a value made by `new_block_class()`, holding everything
that is the same for every block of the class, and the constructor that
app scripts call is a function that `block_constructor()` makes from it.
A package exports both: the class, from whose properties another class
can be built, and the constructor.

## Usage

``` r
new_block_class(
  id,
  inputs = NULL,
  expr,
  ui,
  requests = NULL,
  output = text_output,
  version = 1L,
  options = NULL
)

is_block_class(x)

block_constructor(cls)

js_module(path, package = pkg_name(parent.frame()))

default_block_name(class)

is_block(x)

as_block(x, ...)

blocks(...)

is_blocks(x)

as_blocks(x, ...)
```

## Arguments

- id:

  Class id, from which the class's registry id comes, which leads the
  class vector of every block of the class

- inputs:

  Data inputs, as a character vector of names, a list of formals or a
  function of them

- expr:

  Function of the state args that returns what interpolation makes the
  block expression from

- ui:

  The class's UI module, made by `js_module()`

- requests:

  Named list of requests, each a function or made by
  [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)

- output:

  Output family of the class's outputs, such as
  [`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md),
  which makes an output from a result

- version:

  Version of the shape of the class's state, a whole number from 1,
  which a package raises as it changes that shape, so that the client
  migrates the states that a JSON board holds of an older version (see
  [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md))

- options:

  The constructors of the board options that the class's UI module reads
  itself, a function such as `new_n_rows_option` or a list of them,
  beside those that its requests read

- x:

  Object

- cls:

  Block class

- path:

  Path of the module, relative to the package's `inst/`

- package:

  The package whose code names the module (`NULL` outside a package)

- class:

  A block class's class vector

- ...:

  For `blocks()`, the blocks to combine, and otherwise generic
  consistency

## Value

The class constructor `new_block_class()` returns an object of class
`block_class` and `block_constructor()` a function of class
`block_constructor`, which returns a block, an object inheriting from
`block`, as does `as_block()`. A UI module made by `js_module()` is an
object of class `js_module`. The predicates `is_block_class()` and
`is_block()` return a scalar logical. Block vectors, created using
`blocks()`, `as_blocks()`, or by combining multiple blocks using
[`base::c()`](https://rdrr.io/r/base/c.html) all inherit from `blocks`
and `is_blocks()` returns a scalar logical.

## Details

A class has an id of its own, which `new_block_class()` takes and by
which R identifies the class. The id also leads the class vector of
every block of the class, which serves S3 dispatch alone. A class
records the package whose code calls `new_block_class()`, as
`js_module()` records the package of a module. A class that an app
script defines records no package. The class's registry id holds that
package and the class's id, each as a part of its own, as
`list(package = "blockr.core", id = "head_block")`, with the package
`NULL` where the class records none (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)).

Every class has an `expr`, a function whose formals are the state args
and whose body checks them, as a constructor checks its args, and
returns what interpolation makes the block expression from (see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)):
a call, a string, a function of the data inputs or an object of a class
that inherits from `blockr_expr`, such as what
[`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
returns. An arg without a default starts unset and stays out of the
block's state until something sets it. A body that uses an unset arg, or
signals
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
with a message, makes R run nothing and report the block as `invalid`,
and a body that can do without an unset arg tests it with
[`missing()`](https://rdrr.io/r/base/missing.html). A body that signals
[`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
makes R report the block as `waiting`, since its state can run, but only
once something else happens. Called without args, `expr` gives the state
a new block starts with.

The data inputs, apart from the state args, are given as `inputs`: a
character vector names them, such as `"data"`, `c("x", "y")` or `"..."`
for a variadic block, a list from
[`alist()`](https://rdrr.io/r/base/list.html) gives them as formals, and
a function gives them as its formals and checks them in its body, as
`function(data) stopifnot(is.data.frame(data))` does. Such a function
signals an error where the inputs do not fit and otherwise returns
`NULL`, and any other value fails the check too. No input has a default.
A class names its UI module with `js_module()`, which keeps the module's
path in the package's `inst/` and the package whose code calls it, for R
to resolve when it serves the module, and which resolves the path
against the working directory outside a package. R serves a package's
module under the package's name, at its path in the package, and a
module from outside a package at a URL of its own, read from the path
given, each at a URL that holds a hash of the file's content. A class
further takes a named list of `requests`, for what its UI asks of R,
each a function or made by
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md),
which names the board options it reads, and the output family of its
outputs, as `output`, such as `table_output`, or else `text_output`. The
family makes an output from a result, and holds the board options that
it reads and the renderer of its outputs (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
A class names the board options that its UI module reads itself in
`options`, by their constructors, as a request names those that it
reads, such as `options = new_n_rows_option`. Any other property that a
class leaves out is `NULL`.

A UI module is an ES module that exports the major of core's JS API that
it was built against, as `export const api = 1`, and a default with a
`render()` function. Core calls `render()` with the element to draw in,
the block's host and a signal, once it has added to the board the board
options that the class reads, those that it names in `options` and those
that its requests read. The module reads their values through its host,
each by its package and its ID, as
`host.context().option(host.id("blockr.core", "n_rows"))`, which throws
for any other ID, naming the class and the ID. The types that a module
is written against ship in the installed package, in the directory
`system.file("types", package = "blockr.core")`. A package's build
resolves that directory as `@blockr/core`, once
[`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md)
has installed a copy of it, from which TypeScript finds the React that
npm installs beside it. Stubs of the hosts ship there too, as
`@blockr/core/stubs`, with which a module's tests mount it on the
fixture file that
[`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md)
writes.

A class is checked once, when it is defined: no state arg is `...`,
`block_name` or `locked`, no input or state arg shares the name of
another, the arguments of each request name inputs or state args, but
for parameters, which have a default, for the argument that takes a file
and for those that take board options, which are neither, and `expr`,
called without args, cannot run yet or returns a call, a string, a
function whose formals are the inputs or an object of a class that
inherits from `blockr_expr`, holding no function.

The constructor has the formals of `expr`, a `block_name` and a
`locked`, and no `...`, so a misspelled state arg fails as an unused
argument. It calls `expr` with its args and returns a block, a list of
the state that the checks in `expr` left in the frame it ran in, which
leaves out an arg that is still unset. A block holds its name, which
defaults to one made from its class's id by `default_block_name()`, and
its lock, `locked`, which fixes the block's state where the board lock
is on: `TRUE` locks the block, `FALSE` leaves it open, and `NA`, the
default, follows the board lock, which then locks it (see
[locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md)).
A block refers to its class, which every block of the class shares.

## Block vectors

Multiple blocks can be combined into a `blocks` object, a container for
an (ordered) set of blocks. Block IDs are handled at the `blocks` level,
which ensures that they are unique and, as every ID, strings that are
neither empty nor made of digits alone. A block passed without a name
gets an ID that
[`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
draws.

## Examples

``` r
head_block <- new_block_class(
  "head_block",
  inputs = function(data) stopifnot(is.data.frame(data)),
  expr = function(n = 6L, direction = c("head", "tail")) {
    direction <- match.arg(direction)
    fn <- if (direction == "tail") quote(utils::tail) else quote(utils::head)
    bbquote(.(fn)(.(data), n = .(n)))
  },
  ui = js_module("head-block.js"),
  requests = list(n_max = function(data) nrow(data))
)

new_head_block <- block_constructor(head_block)

blk <- new_head_block(n = 10L)
blk
#> <head_block<block>>
#> Name: "Head"
#> Data inputs: "data"
#> Block state:
#>  $ n        : int 10
#>  $ direction: chr "head"

is_block_class(head_block)
#> [1] TRUE
is_block(blk)
#> [1] TRUE

blks <- c(a = new_head_block(), b = new_head_block(direction = "tail"))

is_blocks(blks)
#> [1] TRUE
names(blks)
#> [1] "a" "b"
```
