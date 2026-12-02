# Board utils

A set of utility functions is available for querying board components,
such as blocks, links and stacks. Functions for working with board
options are documented in
[`new_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md).

## Usage

``` r
board_blocks(x)

board_block_ids(x)

board_links(x)

board_link_ids(x)

board_stacks(x)

board_stack_ids(x)

board_options(x)

board_option_ids(x)

board_plugins(x)

available_stack_blocks(
  x,
  stacks = board_stacks(x),
  blocks = board_stack_ids(x)
)

board_id(x)

board_name(x)
```

## Arguments

- x:

  Board

- blocks, stacks:

  Sets of blocks/stacks

## Value

Functions for retrieving components (`board_blocks()`, `board_links()`,
`board_stacks()` and `board_options()`) return objects of the
corresponding classes `blocks`, `links`, `stacks` and `board_options`,
and `board_plugins()` a list by package of lists of plugins by the ids
of their classes, while ID getters (`board_block_ids()`,
`board_link_ids()` and `board_stack_ids()`) return character vectors, as
does `available_stack_blocks()`, and `board_id()` and `board_name()`
return a string. The getter `board_option_ids()` returns a list of the
IDs of the board options, each a list of a `package` and an `id`.

## Blocks

Board blocks can be retrieved using `board_blocks()`. If just the
current board IDs are of interest, `board_block_ids()` is available as
short for `names(board_blocks(x))`.

## Links

Board links can be retrieved using `board_links()`. If only links IDs
are of interest, this is available as `board_link_ids()`, which is short
for `names(board_links(x))`.

## Stacks

Board stacks can be retrieved using `board_stacks()`. If only the stack
IDs are of interest, this is available as `board_stack_ids()`, which is
short for `names(board_stacks(x))`. If block IDs that are not already
associated with a stack (i.e. "free" blocks) are of interest, this is
available as `available_stack_blocks()`.

## Options

Board options can be retrieved using `board_options()`. If only the
option IDs are of interest, this is available as `board_option_ids()`,
which calls
[`board_option_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
on each board option, so that each ID names the package that lists the
board option and its ID within it.

## Plugins

A board's plugins can be retrieved using `board_plugins()`, a list by
the package of each plugin's class, and each package's a list of plugins
by the id of the plugin's class, each of which holds the state that the
board gives the plugin (see
[`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).

## ID and name

The board's ID, which identifies it, is available as `board_id()`, and
its name, which the user calls it by, as `board_name()`.

## Examples

``` r
brd <- new_board(
  c(
     a = new_dataset_block(),
     b = new_subset_block()
  ),
  list(from = "a", to = "b")
)

board_blocks(brd)
#> <blocks[2]>
#> 
#> a
#>  <dataset_block<block>>
#>  Name: "Dataset"
#>  No data inputs
#>  Block state:
#>   $ package: chr "datasets"
#> 
#> b
#>  <subset_block<block>>
#>  Name: "Subset"
#>  Data inputs: "data"
#>  Block state:
#>   $ subset: chr ""
#>   $ select: chr ""
board_block_ids(brd)
#> [1] "a" "b"

board_links(brd)
#> <links[1]>
#>     rich_paca 
#> a -> b (data) 
board_link_ids(brd)
#> [1] "rich_paca"

board_stacks(brd)
#> <stacks[0]>
board_stack_ids(brd)
#> character(0)

board_options(brd)
#> <board_options[0]>

board_plugins(brd)
#> named list()

board_id(brd)
#> [1] "flying_anole"
board_name(brd)
#> [1] "Flying anole"
```
