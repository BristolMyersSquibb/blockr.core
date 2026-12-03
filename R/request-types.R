#' Request types
#'
#' A request asks R for an answer that the client needs,
#' rather than for a block's result.
#' Every request names its type in `type`, one of core's five,
#' and R reads it into an object of class `{type}_request`,
#' which holds the request's properties.
#' By the request's type, R then finds the function that answers the request,
#' and binds the function's arguments.
#' Core's types are these:
#'
#' * The type `block_class`, a request of a block class,
#'   which the block's UI sends (see [new_block_request()]).
#'   R finds it among the requests of the class that `registry_id` names, by
#'   the class's package and its id.
#' * The type `output_class`, a request of an output class,
#'   which a renderer sends (see [output_requests()]).
#'   R finds it among the requests that the classes' methods of
#'   `output_requests()` gave for the latest output that R made from the
#'   result that `output` names.
#' * The type `renderer`, a renderer's own request (see [new_renderer()]).
#'   R finds it among the requests of the renderer that draws that output,
#'   which has to be the one that `renderer` names, by the package of its
#'   module and its name.
#' * The type `option`, a board option's request,
#'   which the board option's UI sends.
#'   R finds it among the requests of the board option that `option` names by
#'   its package and its ID, which [serve()] reads from the board option's
#'   entry in that package's listing as it builds the app.
#' * The type `plugin`, a plugin's request,
#'   which a plugin sends through `CoreApi.request()` in the client.
#'   R finds it among the requests of the app's plugin whose class `plugin`
#'   names by its package and its id, as the package `blockr.md` and the id
#'   `md_plugin`, which [serve()] gets from the method of `plugin_requests()`
#'   for the class as it builds the app.
#'   R calls the method on the plugin that the class's constructor makes,
#'   called without args, and refuses a request of a plugin class that the app
#'   does not run.
#'
#' No package adds a type of its own,
#' and R replies `error` to a request of a type that is not core's.
#' R checks the results that a request reads,
#' and replies `missing` where it lacks one.
#' R calls the request's function, and replies with its answer,
#' or with an `error` that names the phase `request` where the function fails.
#' A function may answer with a file that [new_reply_body()] makes,
#' and reports how far it has come with [report_progress()].
#'
#' The package that ships a board option gives the board option's requests in
#' the board option's entry of its `._BLOCKR_MODULES_`, in `requests`, beside
#' its module (see [read_blocks_yml()]).
#' The package of a plugin class gives the class's requests with a method of
#' `plugin_requests()` for the class.
#' Each gives the requests as a list of functions by name.
#' R calls a board option's request, or a plugin's, with the arguments that the
#' client passes, by name, and with the request's body in its argument `file`,
#' where the function takes one.
#' That is a list of the path of the temporary file that R wrote the bytes to,
#' in `datapath`, and the file's `name`, `type` and `size`.
#' R passes a plugin's request the blocks that it reads as well,
#' in its argument `reads`, where the function takes one.
#' That is a list by block ID, each a list of the block's `result` and the block
#' expression `expr` that R built for it.
#' R runs a plugin's request inside the Shiny session that the request comes
#' from, so that its function finds the session with [get_session()].
#' There it reads what the server attached to the session, such as the headers
#' of the HTTP request that opened it, in `session$request`.
#' It reads the session and does nothing else with it: it reports progress
#' with [report_progress()], and its conditions reach the user through core,
#' never through Shiny's own UI.
#' Outside a Shiny session, the function finds none.
#' A board option's request and a plugin's may write,
#' so the client keeps none of their answers.
#' R runs a plugin's request on a locked board as on any other.
#'
#' @param x A plugin, which the constructor of the plugin's class makes
#' @param ... Generic consistency
#'
#' @examples
#' # A package that ships the board option data_dir lists its requests beside
#' # its module, in the board option's entry of its `._BLOCKR_MODULES_`.
#' listing <- list(
#'   options = list(
#'     data_dir = list(
#'       module = "js/data-dir.js",
#'       requests = list(list_dir = function(path = ".") list.files(path))
#'     )
#'   )
#' )
#'
#' names(listing$options$data_dir$requests)
#'
#' # blockr.code, whose plugin class is code_plugin, gives the request
#' # script, for the code of the blocks that the request reads.
#' plugin_requests.code_plugin <- function(x, ...) {
#'   list(
#'     script = function(reads) {
#'       code <- vapply(reads, function(r) deparse1(r$expr), character(1L))
#'       paste(names(reads), "<-", code)
#'     }
#'   )
#' }
#'
#' plugin <- structure(list(), class = c("code_plugin", "plugin"))
#' names(plugin_requests(plugin))
#'
#' @return The generic `plugin_requests()` returns the requests of a plugin
#' class, a list of functions by name.
#'
#' @name request-types
NULL

# The function that answers a request, which R reads into an object of class
# `{type}_request`, and the arguments to call it with: a list of the function,
# in `fun`, and its arguments by name, in `args`.
# The results that the request reads come in `reads`, by block ID, each a list
# of the block's `result`, its block expression `expr` and, where R made an
# output from the result, what R kept of the latest output: its class vector in
# `output`, the requests that its classes gave for it in `requests` and the
# renderer that drew it in `renderer`.
# A request of a block class reads the class from the app's block registry,
# which R hands it in `registry`, a request of a board option finds its
# function among the app's board options, which R hands it in `options`, and a
# plugin's request among the app's plugins, which R hands it in `plugins`.
# A plugin's request also gets the Shiny session that the evaluator keeps,
# which R hands it in `session`.
# Its call holds that session in `session`, and R runs the function inside it.
# Core keeps the generic to itself, since no package adds a type.
# R reads no request of another type, so the generic needs no default method.
request_call <- function(x, reads, ...) {
  UseMethod("request_call")
}

#' @export
request_call.block_class_request <- function(x, reads, registry, ...) {

  entry <- get_registry_entry(x[["registry_id"]], registry)
  bound <- bind_inputs(x[["reads"]], reads, entry[["inputs"]])

  block_request_call(
    x[["registry_id"]],
    x[["name"]],
    input_values(bound),
    x[["args"]],
    x[["options"]],
    x[["body"]],
    registry
  )
}

#' @export
request_call.output_class_request <- function(x, reads, ...) {
  output_read_call(x, reads, NULL)
}

#' @export
request_call.renderer_request <- function(x, reads, ...) {
  output_read_call(x, reads, x[["renderer"]])
}

# A board option's request, which R finds by the package and the ID of the
# board option among the requests of the app's board options, `options`, which
# `serve()` read from the board option's entry in its package's listing as it
# built the app.
# So R dispatches on no class and loads no package to answer it, in whatever
# process runs the app.
#' @export
request_call.option_request <- function(x, reads, options = list(), ...) {

  option <- x[["option"]]
  name <- x[["name"]]

  fun <- options[[option[["package"]]]][[option[["id"]]]][["requests"]][[name]]

  if (!is.function(fun)) {
    blockr_abort(
      "Board option {pkg_id_label(option)} has no request {name}.",
      class = "option_request_unknown"
    )
  }

  list(
    fun = fun,
    args = request_call_args(
      fun,
      name,
      x[["args"]],
      Filter(not_null, list(file = x[["body"]])),
      "file",
      "option_request_args_invalid"
    )
  )
}

# A plugin's request, which R finds by the package and the id of the plugin's
# class among the requests of the app's plugins, `plugins`, which `serve()`
# got from the class's method of `plugin_requests()` as it built the app.
# So R reads no package's listing to answer it, and refuses a request of a
# plugin class that the app does not run.
# Its function gets the blocks that the request reads in `reads`, each with its
# result and its block expression alone, and the request's body in `file`.
# R runs the function inside the Shiny session `session`, where it has one,
# so that the function finds the session with `get_session()`.
# No other type of request names a session, so their functions run outside it.
#' @export
request_call.plugin_request <- function(x, reads, plugins = list(),
                                        session = NULL, ...) {

  plugin <- find_pkg_id(plugins, x[["plugin"]])
  name <- x[["name"]]

  if (is.null(plugin)) {
    blockr_abort(
      "The app runs no plugin of class {pkg_id_label(x[['plugin']])}, so R ",
      "has no request {name} of it.",
      class = "plugin_request_unknown"
    )
  }

  fun <- plugin[["requests"]][[name]]

  if (!is.function(fun)) {
    blockr_abort(
      "Plugin class {pkg_id_label(x[['plugin']])} has no request {name}.",
      class = "plugin_request_unknown"
    )
  }

  list(
    fun = fun,
    args = request_call_args(
      fun,
      name,
      x[["args"]],
      c(
        list(reads = lapply(reads, `[`, c("result", "expr"))),
        Filter(not_null, list(file = x[["body"]]))
      ),
      c("reads", "file"),
      "plugin_request_args_invalid"
    ),
    session = session
  )
}

#' @rdname request-types
#' @export
plugin_requests <- function(x, ...) {
  UseMethod("plugin_requests")
}

#' @rdname request-types
#' @export
plugin_requests.plugin <- function(x, ...) {
  list()
}

# The call of a request of an output, of its output class or of the renderer
# that `renderer` names, resolved against what R kept of the latest output that
# it made from the result that the request names, the requests that its
# classes gave for it or the renderer that drew it, and run with that result.
output_read_call <- function(x, reads, renderer) {

  out <- x[["output"]]
  held <- reads[[out[["block"]]]]

  if (is.null(held[["output"]])) {
    blockr_abort(
      "R made no output of block {out$block} at revision {out$revision},",
      " so it knows of no output class to resolve request {x$name} by.",
      class = "output_request_unresolved"
    )
  }

  drawn <- NULL

  if (not_null(renderer)) {

    drawn <- held[["renderer"]]

    if (!same_pkg_id(renderer_id(drawn), renderer)) {
      blockr_abort(
        "Renderer {pkg_id_label(renderer)} drew no output of block ",
        "{out$block}, which renderer {pkg_id_label(renderer_id(drawn))} ",
        "drew.",
        class = "renderer_class_mismatch"
      )
    }
  }

  output_request_call(
    held[["requests"]],
    held[["output"]],
    x[["name"]],
    held[["result"]],
    x[["args"]],
    x[["options"]],
    x[["params"]],
    x[["body"]],
    drawn
  )
}

# Whether `x` is a list of functions by name, as a board option's requests and
# those of a plugin class are given.
is_request_list <- function(x) {
  is.list(x) && !is.object(x) && all(lgl_ply(x, is.function)) &&
    has_unique_names(x)
}
