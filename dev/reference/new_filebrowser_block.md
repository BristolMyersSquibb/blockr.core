# File browser block

The file browser block gives the path of a file on the server's file
system, which a user picks, for a block downstream to read, such as the
CSV block. The block class `filebrowser_block` defines it, and its
constructor `new_filebrowser_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
filebrowser_block

new_filebrowser_block(
  file_path,
  volumes = filebrowser_volumes(),
  block_name = NULL,
  locked = NA
)

filebrowser_volumes(default = c(home = path.expand("~")))
```

## Arguments

- file_path:

  File path

- volumes:

  Named character vector of the directories the browser starts from

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

- default:

  Default volumes specification (use the blockr option "volumes" to
  override)

## Value

The block class `filebrowser_block` is an object of class `block_class`,
and its constructor `new_filebrowser_block()` returns a block of that
class, while `filebrowser_volumes()` returns a named character vector.

## Details

In order to make data on the server available to blockr, this block lets
a user browse the directories under a set of volumes and pick a file.
Its result is the path of that file, which a parser block, such as the
CSV block, reads.

## Block class

The block has no data inputs. Its state arg `file_path` has no default,
so a new block leaves it unset and is `invalid` until something sets it,
and the block expression is that path, as
`file.path("/data/sales.csv")`. Its state arg `volumes` names the
directories the browser starts from, a named character vector, which the
client sends back as a named list. Its UI lists a directory through the
volatile request `list_dir`, which reads `volumes` and takes as
parameters the name of a volume and a path within it. It answers with
the directories and the files there, each with its name and the time it
was last modified, in UTC, and each file with its size in bytes. Its
results show as text, through
[`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md).

## Examples

``` r
vols <- c(pkg = system.file(package = "blockr.core"))

new_filebrowser_block(volumes = vols)
#> <filebrowser_block<block>>
#> Name: "Filebrowser"
#> No data inputs
#> Block state:
#>  $ volumes: Named chr "/home/runner/work/_temp/Library/blockr.core"
#>   ..- attr(*, "names")= chr "pkg"

run_block_request(filebrowser_block, "list_dir", args = list(volumes = vols))
#> $dirs
#>        name             modified
#> 1      Meta 2026-12-03T14:35:32Z
#> 2         R 2026-12-03T14:35:31Z
#> 3     board 2026-12-03T14:35:29Z
#> 4      help 2026-12-03T14:35:32Z
#> 5      html 2026-12-03T14:35:32Z
#> 6       ids 2026-12-03T14:35:29Z
#> 7        js 2026-12-03T14:35:29Z
#> 8   outputs 2026-12-03T14:35:29Z
#> 9  protocol 2026-12-03T14:35:29Z
#> 10 registry 2026-12-03T14:35:29Z
#> 11    types 2026-12-03T14:35:29Z
#> 
#> $files
#>          name   size             modified
#> 1 DESCRIPTION   3585 2026-12-03T14:35:33Z
#> 2       INDEX   2063 2026-12-03T14:35:32Z
#> 3   NAMESPACE  10868 2026-12-03T14:35:29Z
#> 4     NEWS.md 189762 2026-12-03T14:35:29Z
#> 5   README.md   3849 2026-12-03T14:35:29Z
#> 6      SHA256  28093 2026-12-03T14:35:32Z
#> 7    WORDLIST    954 2026-12-03T14:35:29Z
#> 
```
