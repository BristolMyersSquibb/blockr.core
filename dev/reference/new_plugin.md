# Plugins

A plugin extends a board as a whole, such as a frontend that draws the
page, the DAG or a document of `blockr.md`, and is core's one way to
extend a board besides block classes. An app runs at most one plugin of
each plugin class, and the app says which plugins run, not the board:
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
takes them in `plugins`, as rows that give each plugin's class by its
package and its id. So a plugin is identified by its class's package and
id, and named by its class.

## Usage

``` r
new_plugin(state = list(), id, class = id)

new_basic_frontend_plugin()

new_file_storage_plugin()

new_edit_board_plugin()

is_plugin(x)

plugin_class_id(x)

plugin_state(x)

plugin_version(x, ...)

# S3 method for class 'plugin'
plugin_version(x, ...)

plugin_options(x, ...)

# S3 method for class 'plugin'
plugin_options(x, ...)

# S3 method for class 'basic_frontend_plugin'
plugin_options(x, ...)

frontend_args(x, ...)

# S3 method for class 'frontend_plugin'
frontend_args(x, ...)

frontend_theme(x, ...)

# S3 method for class 'frontend_plugin'
frontend_theme(x, ...)

complete_plugin(x, board, aliases, ...)

# S3 method for class 'plugin'
complete_plugin(x, board, aliases, ...)

available_plugins()
```

## Arguments

- state:

  The plugin's state, the args of its constructor, as a list by name

- id:

  The id of the plugin's class without its package, named as
  `{name}_plugin`, as `"dag_plugin"`

- class:

  The plugin's class vector without `"plugin"`, its own class first, as
  `c("dock_plugin", "frontend_plugin")`, which defaults to `id`

- x:

  Plugin

- ...:

  For `frontend_args()`, the arguments that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  hands the app's frontend, and generic consistency otherwise

- board:

  For `complete_plugin()`, the board that holds the plugin, as
  [`validate_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  passed it

- aliases:

  For `complete_plugin()`, the names that the script gives the board's
  plugins, as a list by name of the classes of the plugins, each a list
  of its `package` and its `id`

## Value

The constructors `new_plugin()`, `new_basic_frontend_plugin()`,
`new_file_storage_plugin()` and `new_edit_board_plugin()` return a
`plugin` object, and `is_plugin()` a scalar logical. Of the getters,
`plugin_class_id()` returns the class of the plugin, a list of its
`package` and its `id`, each a string, and `plugin_state()` the state, a
list by name. The generic `plugin_version()` returns a whole number,
`plugin_options()` a board option constructor, a list of them or `NULL`,
and `available_plugins()` a data frame with a row for each plugin class.
The generic `frontend_args()` returns what the frontend reads of the
arguments, a list by name, `frontend_theme()` the frontend's theme, an
object of class `blockr_theme`, and `complete_plugin()` the plugin with
its state completed.

## Details

A plugin object holds the state that a plugin gives the board that an
app script builds, as a block holds its state, and
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
takes such objects in `plugins` for their state alone. A package's
constructor `new_{name}_plugin()` returns one, made by `new_plugin()`,
of class `c("{name}_plugin", ..., "plugin")`. The constructor's args are
the plugin's state, such as the positions of the DAG, which it passes to
`new_plugin()` as a list by name, followed by the id of the plugin's
class, as `new_plugin(list(positions = positions), "dag_plugin")`. The
class vector, `class`, defaults to the id, and serves S3 dispatch alone.

A plugin's class is identified by its package and its id, each a part of
its own, as `list(package = "blockr.dag", id = "dag_plugin")`, which
`plugin_class_id()` returns. The package is the one that the constructor
lives in, since that package defines the class in JavaScript, in a
module of its own, whose default export the client registers under that
package and id. So an app script defines no plugin class, and
`new_plugin()` raises an error where the constructor that calls it lives
outside a package. A package lists each of its plugin classes in its
`._BLOCKR_MODULES_`, by its constructor, with its id, its name, the
human-readable form of its id, such as "Document" for `md_plugin`, which
titles the plugin's panel, and its module (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
The function `available_plugins()` gives the plugin classes that the
available packages list, as a data frame with a row for each class, with
its package in `package` and its id in `id`, which identify the class.
The rest of a class, such as its name, stays with its package's listing.

Core defines two plugin classes beside `plugin`, since every page relies
on what each does: `frontend_plugin`, the class of a plugin that draws
the page, and `storage_plugin`, the class of a plugin through which
every frontend saves boards and opens them. A package's class extends
one of them or `plugin` itself, as
`c("session_plugin", "storage_plugin", "plugin")`. Core's own plugins do
so too, and none of them keeps any state. Its basic frontend, which
`new_basic_frontend_plugin()` makes, is of class
`c("basic_frontend_plugin", "frontend_plugin", "plugin")`. Its storage
plugin, which `new_file_storage_plugin()` makes, is of class
`c("file_storage_plugin", "storage_plugin", "plugin")`, and saves a
board as a download and opens an upload. Its Edit board plugin, which
`new_edit_board_plugin()` makes, is of class
`c("edit_board_plugin", "plugin")`. It adds, renames and removes blocks,
and adds, changes and removes links and stacks. Every frontend places it
as it places any plugin with a UI. An app runs it unless its rows leave
it out, as it runs every plugin class that `available_plugins()` gives.
So the user can add the first block to the board that
`serve(new_board())` draws.

The definition of a plugin class in JavaScript agrees with the class in
R: the class of a frontend has `frontend`, and the class of a storage
plugin has `storage`. R tells the client which of the app's plugins it
runs as the frontend and which as the storage plugin. The client opens
no board where a class disagrees, and names the module that defines the
class.

The version of a plugin class is the version of the shape of its
plugins' state, a whole number from 1, which the class's method of
`plugin_version()` gives, and which is 1 for a class without one. A
package raises it as it changes that shape, so that the client migrates
the state of a plugin that a JSON board holds at an older version. R
calls the method on the plugin that the class's constructor makes,
called without args, and sends the version of the class of each of the
app's plugins in its reply to `hello`. A plugin class names the board
options that its plugin reads through its method of `plugin_options()`,
by their constructors, as a request names those that it reads (see
[`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)).
The method returns a constructor, such as `new_dark_mode_option`, or a
list of them, and core's method for `plugin` names none. R calls it on
the same plugin, and sends the IDs of the board options in its reply to
`hello`. The client puts them on the board before it starts the plugin
or draws its UI, as core's basic frontend gets `dark_mode`. A plugin
class that needs R gives its requests through its method of
[`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md),
which R calls on such a plugin too.

The app's frontend may take arguments of
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md),
as the dock takes the items of its bar in `navbar`, through its class's
method of `frontend_args()`. As
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
is called, R calls the method on the plugin that the frontend's
constructor makes, with every argument in the `...` of
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md).
The method takes the arguments that the frontend knows and refuses the
rest, naming the frontend. It returns what the frontend reads of them,
as a list by name. R writes that list as a JSON object, and sends it in
its reply to `hello`, so that no board or file sets it. Core then calls
the `render()` of the frontend's module with it, in `args`. A method
cannot hand the arguments that it does not know on to core's method with
[`NextMethod()`](https://rdrr.io/r/base/UseMethod.html), since R would
hand on those that it took as well, so each method refuses them itself.
Core's method for `frontend_plugin` takes no argument and returns an
empty list. So core's basic frontend refuses every argument, and so does
a frontend whose class has no method of its own.

The app's frontend gives the values of the theme variables that it wants
its own, such as the color of its cards, through its class's method of
`frontend_theme()`. The method returns the frontend's theme, as
[`blockr.ui::new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/new_blockr_theme.html)
makes it, with the frontend's values for light mode and for dark mode.
As
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
is called, R calls the method on the plugin that the frontend's
constructor makes. It writes the rules of the frontend's theme into the
page's head before those of the app's theme, so that the app's values
win. A method that returns anything but a theme stops the app, naming
the frontend. Core's method for `frontend_plugin` returns a theme with
no values. So a frontend that keeps every default of blockr.ui, as
core's basic frontend does, has no method of its own. A frontend's tests
compare
[`blockr.ui::unset_variables()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/unset_variables.html)
of its theme with the defaults that it keeps on purpose, so that a theme
variable that a later blockr.ui adds fails them until the frontend sets
it or keeps its default.

A plugin class may complete the state of its plugins on the board that a
script builds, through its method of `complete_plugin()`. Once the board
is valid,
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
calls the method on each of the board's plugins. The method gets the
board in `board`. In `aliases`, it gets the names that the script gives
the board's plugins, each mapped to the package and the id of its
plugin's class, as
`list(dag = list(package = "blockr.dag", id = "dag_plugin"))`. It
returns the plugin with its state completed, such as with each such name
turned into the package and the id of a class, and the board holds what
it returns. It may refuse a state that names what the board lacks, such
as a block, so that a script's mistake fails where the script builds its
board. Each method gets the board as
[`validate_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
passed it, before any plugin completed its state, so the order of the
plugins does not matter. Core's method for `plugin` returns the plugin
as it is. The board holds each plugin under the package and the id of
its class, so
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
refuses a result that is not a plugin of the same class. R reads nothing
of a JSON board but its format, so only
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
calls `complete_plugin()`, and the names exist only there.

## Examples

``` r
if (FALSE) { # \dontrun{
# In a package such as blockr.dag, whose plugin class is dag_plugin
new_dag_plugin <- function(positions = list()) {
  new_plugin(list(positions = positions), "dag_plugin")
}

plugin_version.dag_plugin <- function(x, ...) 2L

# In a package whose frontend, of the class grid_plugin, reads the board
# option compact, which the package defines, and core's dark_mode
plugin_options.grid_plugin <- function(x, ...) {
  list(new_compact_option, blockr.core::new_dark_mode_option)
}

# In a package whose frontend, of the class grid_plugin, shows a title that
# the app script gives, as in serve(board, title = "Trials")
frontend_args.grid_plugin <- function(x, ..., title = "Grid") {
  if (...length()) {
    stop("The Grid frontend takes no argument of `serve()` but `title`.")
  }
  list(title = title)
}

# In a package whose frontend, of the class grid_plugin, draws its cards in
# a color of its own, in each mode
frontend_theme.grid_plugin <- function(x, ...) {
  blockr.ui::new_blockr_theme(
    light = list("--bk-color-card" = "#fafafa"),
    dark = list("--bk-color-card" = "#262626")
  )
}

# In a package whose plugin class, notes_plugin, keeps the plugin that its
# notes are about, which a script may give by a name, as in
# list(dag = new_dag_plugin(), new_notes_plugin(about = "dag"))
complete_plugin.notes_plugin <- function(x, board, aliases, ...) {
  if (is.character(x[["about"]]) && x[["about"]] %in% names(aliases)) {
    x[["about"]] <- aliases[[x[["about"]]]]
  }
  x
}
} # }

available_plugins()
#>       package                    id
#> 1 blockr.core basic_frontend_plugin
#> 2 blockr.core   file_storage_plugin
#> 3 blockr.core     edit_board_plugin

plugin_class_id(new_basic_frontend_plugin())
#> $package
#> [1] "blockr.core"
#> 
#> $id
#> [1] "basic_frontend_plugin"
#> 

frontend_args(new_basic_frontend_plugin())
#> list()

frontend_theme(new_basic_frontend_plugin())
#> $light
#> list()
#> 
#> $dark
#> list()
#> 
#> $fonts
#> list()
#> 
#> attr(,"class")
#> [1] "blockr_theme"
```
