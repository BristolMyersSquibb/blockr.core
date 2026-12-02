# Board options

A board option is an option that the user sees and changes while the app
runs, such as `n_rows`, the rows of a table output's page. The package
that ships a board option defines it in the client, with its label,
category, schema, UI and default, in a module of its own. The package
lists that module with the board option's ID in its `._BLOCKR_MODULES_`
(see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
A board option is named by that package and that ID, as
`list(package = "blockr.core", id = "n_rows")`, as a plugin class is
(see
[`pkg_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md)).
So two packages may each list a board option of one ID. A board holds
only its value, under its package and its ID, once something sets one:
the app script or, while the app runs, a command.

## Usage

``` r
new_board_option(id, value, package = pkg_name(parent.frame()))

is_board_option(x)

as_board_option(x, ...)

# S3 method for class 'board_option'
as_board_option(x, ...)

board_option_id(x)

board_option_value(x)

new_n_rows_option(value)

new_dark_mode_option()

new_board_options(...)

is_board_options(x)

as_board_options(x)

# S3 method for class 'board_options'
as_board_options(x)

# S3 method for class 'board_option'
as_board_options(x)

# S3 method for class 'list'
as_board_options(x)

# S3 method for class 'board'
as_board_options(x)

validate_board_options(x)

board_option_values(x)

combine_board_options(...)
```

## Arguments

- id:

  The board option's ID within the package that lists it, which says
  which board option of the package it is, such as `"n_rows"`

- value:

  The board option's value, which a board holds under the board option's
  package and ID. A board option made without one has none.

- package:

  The package that lists the board option, which defaults to the package
  that the caller of `new_board_option()` lives in.

- x:

  Board options object

- ...:

  Board options

## Value

Both `new_board_option()` and the constructors of core's board options
return a `board_option` object, while `new_board_options()`,
`as_board_options()` and `combine_board_options()` return a
`board_options` object, as does the validator
`validate_board_options()`, which is called for the errors it throws.
The predicates `is_board_option()` and `is_board_options()` return a
scalar logical, `board_option_id()` returns a list of the board option's
`package` and its `id`, each a string, and `board_option_value()` the
value, or `NULL` where there is none. The function
`board_option_values()` returns the values that a set of board options
holds, a list by package of lists by ID.

## Details

In R, a board option is its package, its ID and the value that a script
gives it, which `new_board_option()` makes. Its package is the one that
lists the board option, as `package` names it. The argument defaults to
the package that the constructor calling `new_board_option()` lives in,
so a package's constructors leave it out. A caller outside a package,
such as a test, names the package, since `new_board_option()` raises an
error where it finds none. The function `board_option_id()` returns the
package and the ID. The constructors of core's board options, such as
`new_n_rows_option(25L)`, make one each and compute nothing, neither a
default nor a check. A board option made without a value has none. The
board then holds no value for it, so that whatever needs it takes the
default of its definition in the client.

Core ships two board options: `n_rows`, the rows of a table output's
page, and `dark_mode`, which switches between the light and the dark
mode. Their schemas ship beside their modules, and R writes the value
that a script gives by them (see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)).

The mode is a reader's choice rather than the board's, so `dark_mode`
keeps its value with the user. The client keeps the user's pick in the
browser's local storage, so that it holds for every board that they open
in that browser, and puts it on each board as the board opens. No file
saves a value of `dark_mode`, so `new_dark_mode_option()` takes no
value. An app sets the default through the blockr option `dark_mode`
instead, as `options(blockr.dark_mode = "dark")` does. R writes into the
page's head a line that sets the mode before the page first paints: the
user's pick, else the blockr option, else the mode that the user's
system prefers.

Each of core's board options takes its default from the blockr option of
its name, which the client asks R for the first time that something on
the page requires the board option (see
[`blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)).
So `options(blockr.n_rows = 25L)`, or the environment variable
`BLOCKR_N_ROWS`, still sets the rows of a page on a board that holds no
value for `n_rows`. Without a blockr option, `n_rows` takes 10, and
`dark_mode` the theme that the user's system prefers.

Several board options make a `board_options` object, which
`new_board_options()` makes, holding one board option per package and
ID. The predicate `is_board_options()` tests for one,
`as_board_options()` coerces to one and `validate_board_options()`
checks one. The values that it holds are given by
`board_option_values()`, by package and then by ID, as a JSON board
holds them, and `combine_board_options()` combines sets of board
options, keeping the first for each package and ID.

## Examples

``` r
opts <- new_board_options(
  new_n_rows_option(25L),
  new_dark_mode_option()
)

is_board_options(opts)
#> [1] TRUE

board_option_id(opts[[1L]])
#> $package
#> [1] "blockr.core"
#> 
#> $id
#> [1] "n_rows"
#> 
board_option_values(opts)
#> $blockr.core
#> $blockr.core$n_rows
#> [1] 25
#> 
#> 
```
