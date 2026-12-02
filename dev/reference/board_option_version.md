# Board option versions

The version of a board option is the version of the shape of its value,
a whole number from 1. The package that defines a board option gives it
through its method of `board_option_version()` for the board option's
class, which is its ID followed by `_option`, as `n_rows_option`. A
board option without such a method is at version 1. The package raises
the version as it changes that shape, so that the client migrates the
values that a JSON board holds of an older version. R sends the version
of each board option that core and the packages that the app uses list
in their `._BLOCKR_MODULES_` in its reply to `hello` (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)),
and writes each value of a board with its version (see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)).

## Usage

``` r
board_option_version(x, ...)

# S3 method for class 'board_option'
board_option_version(x, ...)
```

## Arguments

- x:

  Board option

- ...:

  Generic consistency

## Value

A whole number.

## Examples

``` r
board_option_version(new_n_rows_option(25L))
#> [1] 1
```
