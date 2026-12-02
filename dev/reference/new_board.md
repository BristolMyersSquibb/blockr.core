# Board

A set of blocks, optionally connected via links and grouped into stacks
are organized as a `board` object. Boards are constructed using
`new_board()` and inheritance can be tested with `is_board()`, while
validation is available as (generic function) `validate_board()`.
Several utilities are available for retrieving board components (see
[`board_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)).

## Usage

``` r
new_board(
  blocks = list(),
  links = list(),
  stacks = list(),
  options = list(),
  plugins = list(),
  id = NULL,
  name = NULL
)

validate_board(x)

is_board(x)
```

## Arguments

- blocks:

  Set of blocks

- links:

  Set of links

- stacks:

  Set of stacks

- options:

  Board options, with the values the script gives

- plugins:

  The state of the board's plugins, a list of plugins made by their
  packages' constructors, in which a script may name a plugin, or the
  plugins of another board, as
  [`board_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  gives them

- id:

  Board ID, which
  [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  draws where it is `NULL`

- name:

  Board name, which is made from the ID where it is `NULL`

- x:

  Board object

## Value

The board constructor `new_board()` returns a `board` object, as does
the validator `validate_board()`, which typically is called for side
effects in the form of errors. Inheritance checking as `is_board()`
returns a scalar logical.

## Details

A board holds what the client's board holds: its blocks, links and
stacks, the values of the board options that the script gives, the state
of its plugins, and its ID and name. Every board is of class `board`:
what a package adds to a board, such as the views of a frontend like
blockr.dock's, is the state of one of its plugins (see
[`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).
A board takes no board options by default, since a board holds the value
of a board option only once something sets it (see
[`new_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)).

A board gives only the state of its plugins, which `new_board()` takes
in `plugins` as a list of plugins. It holds them by the package of each
plugin's class, and each package's by the id of the plugin's class, as a
JSON board does, so that
`board_plugins(board)[["blockr.dag"]][["dag_plugin"]]` is the plugin of
the class `dag_plugin` of blockr.dag. It holds one plugin of each class,
so the constructor refuses two of one class. A script may give a plugin
a name in that list, as `dag` in
`list(new_dock_plugin(), dag = new_dag_plugin())`. The state of another
plugin may then refer to the plugin by that name, as a grid of the dock
places the panel of the DAG with `plg("dag")`. The constructor refuses a
name that the list gives to more than one plugin. The board keeps no
name. Once the board is valid, the constructor calls
[`complete_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
on each of its plugins, with the board and the names, and the board
holds what each call returns. So the method of a plugin's class can turn
each name in the plugin's state into the package and the id of a class,
as `plg("dag")` into the class `dag_plugin` of blockr.dag. Which plugins
run is the app's choice, never the board's:
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
takes the app's plugins in `plugins`, and refuses a board that holds a
plugin of a class that the app does not run. Each of the app's plugins
runs on every board that the app opens, with the state that the board
holds for it, or its class's default state where the board holds none.

A board has an ID, which identifies it, and a name, which the user calls
it by. A script may leave either out, as it may leave out the IDs of
blocks, links and stacks: R draws each missing ID with
[`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md),
and names a board without a name after its ID, as `"Calm heron"` for
`calm_heron`. Every ID, a board's as well as a block's, a link's, a
stack's or a plugin's, is a string that is neither empty nor made of
digits alone, since a JavaScript object puts keys that look like
integers first, and the constructors refuse any other.

## Examples

``` r
brd <- new_board(
  c(
     a = new_dataset_block(),
     b = new_subset_block()
  ),
  list(from = "a", to = "b"),
  name = "My board"
)

is_board(brd)
#> [1] TRUE
board_name(brd)
#> [1] "My board"
```
