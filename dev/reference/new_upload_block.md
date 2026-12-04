# Upload block

The upload block gives the path of a file that a user uploads, for a
block downstream to read, such as the CSV block. The block class
`upload_block` defines it, and its constructor `new_upload_block()`
makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
upload_block

new_upload_block(file_path, block_name = NULL, locked = NA)
```

## Arguments

- file_path:

  Path of the uploaded file

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `upload_block` is an object of class `block_class`, and
its constructor `new_upload_block()` returns a block of that class.

## Details

In order to make user data available to blockr, this block lets a user
upload a file. Unless the app keeps uploads in a durable directory, data
provided in this way are only available for the life-time of the R
session, so a script containing code from an upload block cannot be run
in a new session.

## Block class

The block has no data inputs. Its UI sends the file a user picks to R
through the action `upload`, which receives it in its argument `file` as
a list of the path of the temporary file R wrote, as `datapath`, and the
file's `name`, `type` and `size`. The action copies the file into a new
folder with a random name, where it keeps its own name, and answers with
its path, which the UI sets as the block's state arg `file_path`. That
arg has no default, so a new block is `invalid` until a file is
uploaded, and the block expression is the path, as
`file.path("/tmp/Rtmp/uploads/3f9a2c/sales.csv")`. Its results show as
text, through
[`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md).

## Upload directory

The folders go in the session's temporary directory, which R removes
with the session's process. A deployment that offers a durable path
names it in the blockr option `upload_dir`, through the R option
`blockr.upload_dir` or the environment variable `BLOCKR_UPLOAD_DIR`, so
that a board saved with an upload can read its file in a later session.

## Examples

``` r
new_upload_block()
#> <upload_block<block>>
#> Name: "Upload"
#> No data inputs
#> Stateless block

csv <- tempfile(fileext = ".csv")
write.csv(datasets::BOD, csv, row.names = FALSE)

run_block_request(
  upload_block,
  "upload",
  file = list(datapath = csv, name = "bod.csv")
)
#> [1] "/tmp/RtmpYT7XBc/uploads/1f101282ebbe/bod.csv"
```
