# Request types

A request asks R for an answer that the client needs, rather than for a
block's result. Every request names its type in `type`, one of core's
five, and R reads it into an object of class `{type}_request`, which
holds the request's properties. By the request's type, R then finds the
function that answers the request, and binds the function's arguments.
Core's types are these:

## Usage

``` r
plugin_requests(x, ...)

# S3 method for class 'plugin'
plugin_requests(x, ...)
```

## Arguments

- x:

  A plugin, which the constructor of the plugin's class makes

- ...:

  Generic consistency

## Value

The generic `plugin_requests()` returns the requests of a plugin class,
a list of functions by name.

## Details

- The type `block_class`, a request of a block class, which the block's
  UI sends (see
  [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)).
  R finds it among the requests of the class that `registry_id` names,
  by the class's package and its id.

- The type `output_class`, a request of an output class, which a
  renderer sends (see
  [`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)).
  R finds it among the requests that the classes' methods of
  [`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  gave for the latest output that R made from the result that `output`
  names.

- The type `renderer`, a renderer's own request (see
  [`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)).
  R finds it among the requests of the renderer that draws that output,
  which has to be the one that `renderer` names, by the package of its
  module and its name.

- The type `option`, a board option's request, which the board option's
  UI sends. R finds it among the requests of the board option that
  `option` names by its package and its ID, which
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  reads from the board option's entry in that package's listing as it
  builds the app.

- The type `plugin`, a plugin's request, which a plugin sends through
  `CoreApi.request()` in the client. R finds it among the requests of
  the app's plugin whose class `plugin` names by its package and its id,
  as the package `blockr.md` and the id `md_plugin`, which
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  gets from the method of `plugin_requests()` for the class as it builds
  the app. R calls the method on the plugin that the class's constructor
  makes, called without args, and refuses a request of a plugin class
  that the app does not run.

No package adds a type of its own, and R replies `error` to a request of
a type that is not core's. R checks the results that a request reads,
and replies `missing` where it lacks one. R calls the request's
function, and replies with its answer, or with an `error` that names the
phase `request` where the function fails. A function may answer with a
file that
[`new_reply_body()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)
makes, and reports how far it has come with
[`report_progress()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/report_progress.md).

The package that ships a board option gives the board option's requests
in the board option's entry of its `._BLOCKR_MODULES_`, in `requests`,
beside its module (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
The package of a plugin class gives the class's requests with a method
of `plugin_requests()` for the class. Each gives the requests as a list
of functions by name. R calls a board option's request, or a plugin's,
with the arguments that the client passes, by name, and with the
request's body in its argument `file`, where the function takes one.
That is a list of the path of the temporary file that R wrote the bytes
to, in `datapath`, and the file's `name`, `type` and `size`. R passes a
plugin's request the blocks that it reads as well, in its argument
`reads`, where the function takes one. That is a list by block ID, each
a list of the block's `result` and the block expression `expr` that R
built for it. R runs a plugin's request inside the Shiny session that
the request comes from, so that its function finds the session with
[`get_session()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/get_session.md).
There it reads what the server attached to the session, such as the
headers of the HTTP request that opened it, in `session$request`. It
reads the session and does nothing else with it: it reports progress
with
[`report_progress()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/report_progress.md),
and its conditions reach the user through core, never through Shiny's
own UI. Outside a Shiny session, the function finds none. A board
option's request and a plugin's may write, so the client keeps none of
their answers. R runs a plugin's request on a locked board as on any
other.

## Examples

``` r
# A package that ships the board option data_dir lists its requests beside
# its module, in the board option's entry of its `._BLOCKR_MODULES_`.
listing <- list(
  options = list(
    data_dir = list(
      module = "js/data-dir.js",
      requests = list(list_dir = function(path = ".") list.files(path))
    )
  )
)

names(listing$options$data_dir$requests)
#> [1] "list_dir"

# blockr.code, whose plugin class is code_plugin, gives the request
# script, for the code of the blocks that the request reads.
plugin_requests.code_plugin <- function(x, ...) {
  list(
    script = function(reads) {
      code <- vapply(reads, function(r) deparse1(r$expr), character(1L))
      paste(names(reads), "<-", code)
    }
  )
}

plugin <- structure(list(), class = c("code_plugin", "plugin"))
names(plugin_requests(plugin))
#> [1] "script"
```
