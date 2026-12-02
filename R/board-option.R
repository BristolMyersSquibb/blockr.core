#' @param id The board option's ID within the package that lists it, which
#'   says which board option of the package it is, such as `"n_rows"`
#' @param value The board option's value, which a board holds under the board
#'   option's package and ID.
#'   A board option made without one has none.
#' @param package The package that lists the board option, which defaults to
#'   the package that the caller of `new_board_option()` lives in.

#' @rdname new_board_options
#' @export
new_board_option <- function(id, value, package = pkg_name(parent.frame())) {

  if (is.null(package)) {
    blockr_abort(
      "A board option is named by the package that lists it, which its ",
      "constructor gives in `package` where it lives outside that package.",
      class = "board_option_package_missing"
    )
  }

  if (!is_nonempty_string(package)) {
    blockr_abort(
      "Expecting the package of a board option to be a non-empty string.",
      class = "board_option_package_invalid"
    )
  }

  if (!is_nonempty_string(id)) {
    blockr_abort(
      "Expecting a board option ID to be a non-empty string.",
      class = "board_option_component_id_invalid"
    )
  }

  structure(
    if (missing(value)) list() else list(value = value),
    id = pkg_id(package, id),
    class = "board_option"
  )
}

#' @rdname new_board_options
#' @export
is_board_option <- function(x) {
  inherits(x, "board_option")
}

# A getter checks only that it reads a board option. The function
# `validate_board_option()` checks a board option in full.
check_board_option <- function(x) {

  if (!is_board_option(x)) {
    blockr_abort(
      "Expecting a board option to inherit from `board_option`.",
      class = "board_option_inheritance_invalid"
    )
  }

  invisible(x)
}

validate_board_option <- function(x) {

  check_board_option(x)

  id <- board_option_id(x)

  if (!is_pkg_id(id) || is.null(id[["package"]])) {
    blockr_abort(
      "Expecting a board option ID to name the package that lists the board ",
      "option and the board option's ID within it, each a non-empty string.",
      class = "board_option_component_id_invalid"
    )
  }

  invisible(x)
}

#' @rdname new_board_options
#' @export
as_board_option <- function(x, ...) {
  UseMethod("as_board_option", x)
}

#' @rdname new_board_options
#' @export
as_board_option.board_option <- function(x, ...) {
  x
}

#' @rdname new_board_options
#' @export
board_option_id <- function(x) {
  check_board_option(x)
  attr(x, "id")
}

#' @rdname new_board_options
#' @export
board_option_value <- function(x) {
  check_board_option(x)
  x[["value"]]
}

has_board_option_value <- function(x) {
  check_board_option(x)
  "value" %in% names(x)
}

# The board option constructors that a component names, a function such as
# `new_n_rows_option` or a list of them, as a list, or `NULL` for none.
# Anything else stops with the error `msg` of class `class`, which `msg`
# interpolates in the caller's frame.
as_option_ctors <- function(x, msg, class, envir = parent.frame()) {

  if (is.function(x)) {
    x <- list(x)
  }

  if (!is.null(x) && !is_option_ctor_list(x)) {
    blockr_abort(msg, class = class, envir = envir)
  }

  if (length(x)) unname(x)
}

# Whether `x` is a list of board option constructors, each a function that
# makes a board option of its ID, called without a value. A board option, a
# list of a class of its own, is none.
is_option_ctor_list <- function(x) {
  is.list(x) && !is.object(x) && all(
    lgl_ply(x, function(new) {
      is.function(new) &&
        tryCatch(is_board_option(new()), error = function(e) FALSE)
    })
  )
}

# The IDs of the board options that the constructors `ctors` make, called
# without a value, each once, which R names in its reply to `hello`, each a
# list of the package that lists the board option and its ID within it.
option_ctor_ids <- function(ctors) {
  unique(lapply(call_option_ctors(ctors), board_option_id))
}

#' @export
format.board_option <- function(x, ...) {

  if (has_board_option_value(x)) {
    val <- format_head(board_option_value(x), 5L)
  } else {
    val <- "<unset>"
  }

  paste0(pkg_id_label(board_option_id(x)), ": ", val)
}

#' @export
print.board_option <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @export
str_value.board_option <- function(x, ...) {
  format(x, ...)
}

#' @export
str.board_option <- function(object, ...) {
  cat_str_value(object, ...)
}

#' @export
c.board_option <- function(...) {
  as_board_options(list_to_list_of_opts(list(...)))
}

#' @rdname new_board_options
#' @export
new_n_rows_option <- function(value) {
  new_board_option("n_rows", value)
}

# The board option `dark_mode` keeps its value with the user, in the browser,
# and no file saves a value of it, so its constructor takes none.
#' @rdname new_board_options
#' @export
new_dark_mode_option <- function() {
  new_board_option("dark_mode")
}
