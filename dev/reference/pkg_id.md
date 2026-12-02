# Ids of what packages define

A package names what it defines, such as a block class, a plugin class,
a renderer, a module that it offers other packages, a command or a board
action, by the package and by its id within the package. R holds such an
id as a list of the two, as
`list(package = "blockr.core", id = "head_block")`, with a package of
`NULL` for what an app script defines. It writes one to the client as
`{ "package": "blockr.core", "id": "head_block" }`, with `null` for no
package, and reads it back as the same list.

## Usage

``` r
pkg_id(package, id)

is_pkg_id(x)

pkg_id_label(x)
```

## Arguments

- package:

  The package, a string, or `NULL` or `NA` for what an app script
  defines

- id:

  The id within the package, a string

- x:

  An id, or any value

## Value

An id for `pkg_id()`, `TRUE` or `FALSE` for `is_pkg_id()`, and a string
for `pkg_id_label()`.

## Details

The function `pkg_id()` makes an id of a package and an id within it,
and takes a package of `NA` for none, as a row of
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
gives it. It checks neither of the two. The function `is_pkg_id()` tells
whether `x` is an id: a list of exactly a `package` and an `id`, in
either order, whose package is `NULL` or a string that is not empty, and
whose id is a string that is not empty. These are the ids that the
client's `core.id()` makes. The function `pkg_id_label()` names an id as
core's messages do, as `head_block of blockr.core`, or by its id alone
for what an app script defines. Anything else it names as
[`format()`](https://rdrr.io/r/base/format.html) writes it.

## Examples

``` r
head <- pkg_id("blockr.core", "head_block")
is_pkg_id(head)
#> [1] TRUE
pkg_id_label(head)
#> [1] "head_block of blockr.core"

pkg_id_label(pkg_id(NULL, "my_block"))
#> [1] "my_block"
is_pkg_id(list(package = "blockr core", id = "head_block"))
#> [1] TRUE
```
