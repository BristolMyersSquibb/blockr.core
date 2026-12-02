#' Block class requests
#'
#' A request is a function that a block class's UI calls through its host for
#' whatever it needs from R, such as the maximum of a numeric input, which
#' never enters the block's state. A class names its requests in its
#' `requests` property (see [new_block_class()]), each a function or an object
#' made by `new_block_request()`, which says what else R and the client need
#' to know about it, and `run_block_request()` runs one with its arguments
#' bound by name: an input to the result of the upstream block that feeds it,
#' a variadic block's `...` to its inputs in link order, named by their links'
#' inputs, a state arg to the value `args` holds for it, which is left missing
#' where `args` holds none, and any other argument to a parameter that `args`
#' holds, where its default applies otherwise.
#'
#' A request reads board options only where `new_block_request()` names them,
#' by their constructors. Given one constructor, the request takes the board
#' option's value in its argument `options`, and given a named list of them,
#' it takes each value in the argument of that name. A value comes whole,
#' whatever its shape, a single value, several, `NULL` or a list.
#' The client sends exactly the values of the board options a request reads,
#' by the package of each and then by its ID, as a board holds them,
#' and keeps its answers by them,
#' so that a board option it does not read changes none of them,
#' and an argument whose board option the client sends no value for is left
#' missing.
#'
#' A request's answer is kept by the client, but for a `volatile` request,
#' which goes to R every time and suits a cheap lookup outside the board, such
#' as a directory listing, and for an `action`, which acts rather than reads,
#' such as an upload. R runs an action once per call, and it may write.
#'
#' A request takes a file that the client sends, such as the file that a user
#' picked for an upload, only where `new_block_request()` names the argument
#' that takes it, in `file`.
#' That argument may have any name.
#' It gets a list of the path of the temporary file that R wrote the bytes to,
#' in `datapath`, and the file's `name`, `type` and `size`, as
#' `shiny::fileInput()` gives a file.
#' The client passes no value of its own for that argument, and sends no file
#' with a request that names none.
#'
#' @param fun The request's function
#' @param options For `new_block_request()`, the constructor of the board
#'   option the request reads, or a list of constructors named by the
#'   arguments that take their values, and for `run_block_request()`, the
#'   values of the board options it reads, by package and then by ID, as
#'   `list(blockr.core = list(n_rows = 5L))`
#' @param volatile,action Whether the request is volatile or an action
#' @param file For `new_block_request()`, the name of the argument of `fun`
#'   that takes a file that the client sends, or `NULL` for a request that
#'   takes none, and for `run_block_request()`, that file, as a list of its
#'   `datapath`, `name`, `type` and `size`, or `NULL`
#'
#' @examples
#' dir_block <- new_block_class(
#'   "dir_block",
#'   expr = function(path = character()) bbquote(readLines(.(path))),
#'   ui = js_module("dir-block.js"),
#'   requests = list(
#'     files = new_block_request(
#'       function(dir = ".", pattern = "") list.files(dir, pattern),
#'       volatile = TRUE
#'     ),
#'     preview = new_block_request(
#'       function(path, options) readLines(path, options),
#'       options = new_n_rows_option
#'     ),
#'     head = new_block_request(
#'       function(path, rows) readLines(path, rows),
#'       options = list(rows = new_n_rows_option)
#'     ),
#'     count = new_block_request(
#'       function(upload) length(readLines(upload$datapath)),
#'       file = "upload"
#'     )
#'   )
#' )
#'
#' dir_block$requests$head
#' dir_block$requests$count
#'
#' pkg <- system.file(package = "blockr.core")
#' rows <- list(blockr.core = list(n_rows = 3L))
#'
#' run_block_request(dir_block, "files", args = list(dir = pkg))
#' run_block_request(dir_block, "preview",
#'                   args = list(path = file.path(pkg, "DESCRIPTION")),
#'                   options = rows)
#' run_block_request(dir_block, "head",
#'                   args = list(path = file.path(pkg, "DESCRIPTION")),
#'                   options = rows)
#' run_block_request(dir_block, "count",
#'                   file = list(datapath = file.path(pkg, "DESCRIPTION"),
#'                               name = "DESCRIPTION"))
#'
#' @return An object of class `block_request` for `new_block_request()`, and
#' the answer of the request for `run_block_request()`.
#'
#' @export
new_block_request <- function(fun, options = NULL, volatile = FALSE,
                              action = FALSE, file = NULL) {

  if (!is.function(fun)) {
    blockr_abort(
      "A request's `fun` is expected to be a function.",
      class = "block_request_invalid"
    )
  }

  if (is.function(options)) {
    options <- list(options = options)
  }

  if (!is.null(options) && !is_option_ctors(options)) {
    blockr_abort(
      "A request's `options` are expected to be a board option constructor ",
      "or a list of them named by the arguments that take their values.",
      class = "block_request_invalid"
    )
  }

  absent <- setdiff(names(options), formal_names(fun))

  if (length(absent)) {
    blockr_abort(
      "A request reads board options into {absent}, which its function does ",
      "not take.",
      class = "block_request_invalid"
    )
  }

  if (!is_bool(volatile) || !is_bool(action)) {
    blockr_abort(
      "A request's `volatile` and `action` are expected to be `TRUE` or ",
      "`FALSE`.",
      class = "block_request_invalid"
    )
  }

  if (!is.null(file) && !(is_nonempty_string(file) &&
                            file %in% setdiff(formal_names(fun), "..."))) {
    blockr_abort(
      "A request's `file` is expected to name an argument of its function, ",
      "which takes the file that the client sends.",
      class = "block_request_invalid"
    )
  }

  if (isTRUE(file %in% names(options))) {
    blockr_abort(
      "A request reads a board option into {file}, which takes the file that ",
      "the client sends.",
      class = "block_request_invalid"
    )
  }

  structure(
    list(
      fun = fun,
      options = options,
      volatile = volatile,
      action = action,
      file = file
    ),
    class = "block_request"
  )
}

#' @param x A block class, or the registry id of one that the block registry
#'   holds, as [registry_id_from_block()] gives it
#' @param name The name of the request
#' @param inputs Upstream results by data input
#' @param args Values of the state args and parameters by name
#' @rdname new_block_request
#' @export
run_block_request <- function(x, name, inputs = list(), args = list(),
                              options = list(), file = NULL) {

  call <- block_request_call(x, name, inputs, args, options, file)

  do.call(call[["fun"]], call[["args"]], quote = TRUE)
}

# The function of a block class's request, with the arguments that R binds for
# it, so that R can resolve a request apart from running it.
block_request_call <- function(x, name, inputs, args, options, file = NULL,
                               registry = block_registry) {

  cls <- as_block_class(x, registry)

  if (!is_string(name) || is.null(cls[["requests"]][[name]])) {
    blockr_abort(
      "Block class {cls[['class']][1L]} has no request {name}.",
      class = "block_request_unknown"
    )
  }

  req <- cls[["requests"]][[name]]

  bound <- if (is_pkg_id(x)) {
    get_registry_entry(x, registry)[["requests"]][[name]][["options"]]
  } else {
    request_option_ids(req)
  }

  list(
    fun = req[["fun"]],
    args = request_args(req, bound, inputs, args, options, file)
  )
}

#' @export
format.block_request <- function(x, ...) {

  args <- formal_names(x[["fun"]])
  takes <- ifelse(args %in% request_option_args(x), " (board option)", "")
  takes[args %in% x[["file"]]] <- " (file)"
  kind <- c("volatile", "action")[c(x[["volatile"]], x[["action"]])]

  c(
    paste(c("<block_request>", kind), collapse = " "),
    if (length(args)) {
      paste0(
        "Arguments: ",
        paste_enum(paste0("\"", args, "\"", takes), quotes = "")
      )
    }
  )
}

#' @export
print.block_request <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

is_block_request <- function(x) {
  inherits(x, "block_request")
}

as_block_request <- function(x) {
  if (is.function(x)) new_block_request(x) else x
}

is_option_ctors <- function(x) {
  is.list(x) && all(lgl_ply(x, is.function)) &&
    length(names(x)) == length(x) && all(nzchar(names(x))) &&
    !anyDuplicated(names(x))
}

request_option_args <- function(x) {
  coal(names(x[["options"]]), character(), fail_all = FALSE)
}

# The IDs of the board options that the request `x` reads, by the arguments
# that take their values, each a list of the package that lists the board
# option and its ID within it.
request_option_ids <- function(x) {
  lapply(call_option_ctors(x[["options"]]), board_option_id)
}

# The arguments that R calls a block class's request with: its inputs, the
# state args and parameters that `args` gives, the values of the board options
# it reads, which `options` gives by package and then by ID, into the
# arguments that `bound` names for their IDs, and the file that the client
# sends, into the argument that the request names for it.
request_args <- function(req, bound, inputs, args, options, file) {

  fmls <- formal_names(req[["fun"]])
  file_arg <- req[["file"]]
  unknown <- setdiff(names(args), setdiff(fmls, c(names(bound), file_arg)))

  if (length(unknown)) {
    blockr_abort(
      "The request takes no {qty(unknown)}argument{?s} {unknown} from `args`.",
      class = "block_request_args_invalid"
    )
  }

  given_ids <- nested_ids(options)
  read <- lgl_ply(given_ids, function(x) not_null(find_pkg_id(bound, x)))
  unread <- given_ids[!read]

  if (length(unread)) {
    unread <- chr_ply(unread, pkg_id_label)
    blockr_abort(
      "The request reads no {qty(unread)}board option{?s} {unread}.",
      class = "block_request_args_invalid"
    )
  }

  if (not_null(file) && is.null(file_arg)) {
    blockr_abort(
      "The request takes no file, since its `new_block_request()` names no ",
      "argument for one.",
      class = "block_request_args_invalid"
    )
  }

  given <- c(inputs[setdiff(names(inputs), "...")], args)
  res <- given[intersect(fmls, names(given))]

  for (arg in names(bound)) {

    id <- bound[[arg]]
    values <- options[[id[["package"]]]]

    if (id[["id"]] %in% names(values)) {
      res[arg] <- list(values[[id[["id"]]]])
    }
  }

  if (not_null(file)) {
    res[file_arg] <- list(file)
  }

  if ("..." %in% fmls) {
    res <- c(res, inputs[["..."]])
  }

  res
}

request_entry <- function(x, cls) {

  fmls <- formal_names(x[["fun"]])

  list(
    inputs = intersect(fmls, class_inputs(cls)),
    state_args = intersect(fmls, class_state_args(cls)),
    options = request_option_ids(x),
    volatile = x[["volatile"]],
    action = x[["action"]],
    file = x[["file"]]
  )
}
