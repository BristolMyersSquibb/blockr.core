#' Board
#'
#' A set of blocks, optionally connected via links and grouped into stacks
#' are organized as a `board` object. Boards are constructed using `new_board()`
#' and inheritance can be tested with `is_board()`, while validation is
#' available as (generic function) `validate_board()`. Several utilities are
#' available for retrieving board components (see [board_blocks()]).
#'
#' A board holds what the client's board holds: its blocks, links and stacks,
#' the values of the board options that the script gives, the state of its
#' plugins, and its ID and name.
#' Every board is of class `board`: what a package adds to a board, such as the
#' views of a frontend like blockr.dock's, is the state of one of its plugins
#' (see [new_plugin()]).
#' A board takes no board options by default, since a board holds the value of a
#' board option only once something sets it (see [new_board_options()]).
#'
#' A board gives only the state of its plugins, which `new_board()` takes in
#' `plugins` as a list of plugins.
#' It holds them by the package of each plugin's class, and each package's by
#' the id of the plugin's class, as a JSON board does, so that
#' `board_plugins(board)[["blockr.dag"]][["dag_plugin"]]` is the plugin of the
#' class `dag_plugin` of blockr.dag.
#' It holds one plugin of each class, so the constructor refuses two of one
#' class.
#' A script may give a plugin a name in that list, as `dag` in
#' `list(new_dock_plugin(), dag = new_dag_plugin())`.
#' The state of another plugin may then refer to the plugin by that name, as a
#' grid of the dock places the panel of the DAG with `plg("dag")`.
#' The constructor refuses a name that the list gives to more than one plugin.
#' The board keeps no name.
#' Once the board is valid, the constructor calls [complete_plugin()] on each of
#' its plugins, with the board and the names, and the board holds what each call
#' returns.
#' So the method of a plugin's class can turn each name in the plugin's state
#' into the package and the id of a class, as `plg("dag")` into the class
#' `dag_plugin` of blockr.dag.
#' Which plugins run is the app's choice, never the board's: [serve()] takes
#' the app's plugins in `plugins`, and refuses a board that holds a plugin of a
#' class that the app does not run.
#' Each of the app's plugins runs on every board that the app opens, with the
#' state that the board holds for it, or its class's default state where the
#' board holds none.
#'
#' A board has an ID, which identifies it, and a name, which the user calls it
#' by.
#' A script may leave either out, as it may leave out the IDs of blocks, links
#' and stacks: R draws each missing ID with [rand_names()], and names a board
#' without a name after its ID, as `"Calm heron"` for `calm_heron`.
#' Every ID, a board's as well as a block's, a link's, a stack's or a plugin's,
#' is a string that is neither empty nor made of digits alone, since a
#' JavaScript object puts keys that look like integers first, and the
#' constructors refuse any other.
#'
#' @param blocks Set of blocks
#' @param links Set of links
#' @param stacks Set of stacks
#' @param options Board options, with the values the script gives
#' @param plugins The state of the board's plugins, a list of plugins made by
#'   their packages' constructors, in which a script may name a plugin, or the
#'   plugins of another board, as [board_plugins()] gives them
#' @param id Board ID, which [rand_names()] draws where it is `NULL`
#' @param name Board name, which is made from the ID where it is `NULL`
#'
#' @examples
#' brd <- new_board(
#'   c(
#'      a = new_dataset_block(),
#'      b = new_subset_block()
#'   ),
#'   list(from = "a", to = "b"),
#'   name = "My board"
#' )
#'
#' is_board(brd)
#' board_name(brd)
#'
#' @return The board constructor `new_board()` returns a `board` object, as does
#' the validator `validate_board()`, which typically is called for side effects
#' in the form of errors. Inheritance checking as `is_board()` returns a scalar
#' logical.
#'
#' @export
new_board <- function(blocks = list(), links = list(), stacks = list(),
                      options = list(), plugins = list(), id = NULL,
                      name = NULL) {

  blocks <- as_blocks(blocks)
  links <- as_links(links)
  stacks <- as_stacks(stacks)
  options <- as_board_options(options)
  plugins <- as_plugin_list(plugins)

  aliases <- plugin_aliases(plugins)
  plugins <- plugins_by_class(plugins)

  links <- complete_unary_inputs(links, blocks)

  id <- coal(id, rand_names(), fail_all = FALSE)

  if (is.null(name) && is_string(id)) {
    name <- id_to_sentence_case(id)
  }

  board <- validate_board(
    structure(
      list(
        blocks = blocks,
        links = links,
        stacks = stacks,
        options = options,
        plugins = plugins
      ),
      id = id,
      name = name,
      class = "board"
    )
  )

  complete_board_plugins(board, aliases)
}

# A list of plugins, from a list of plugins or a plugin alone, with the names
# that the script gives them, or from the plugins of a board, by package and
# then by the id of each one's class, as `board_plugins()` gives them, which
# hold no such names.
as_plugin_list <- function(x) {

  if (is_plugin(x)) {
    x <- list(x)
  }

  by_package <- is.list(x) && !is.object(x) && length(x) &&
    all(
      lgl_ply(
        x,
        function(p) is.list(p) && !is.object(p) && all(lgl_ply(p, is_plugin))
      )
    )

  if (by_package) {
    x <- flat_by_package(x)
  }

  if (!is.list(x) || is.object(x) || !all(lgl_ply(x, is_plugin))) {
    blockr_abort(
      "Expecting the plugins of a board to be a list of plugins.",
      class = "board_plugins_invalid"
    )
  }

  x
}

# The names that a script gives the plugins of a board, each mapped to the
# package and the id of its plugin's class, as
# `list(dag = list(package = "blockr.dag", id = "dag_plugin"))` for
# `list(new_dock_plugin(), dag = new_dag_plugin())`.
# A name names one plugin, so a name given to two is refused.
plugin_aliases <- function(x) {

  nms <- coal(names(x), rep("", length(x)), fail_all = FALSE)
  named <- !is.na(nms) & nzchar(nms)

  twice <- unique(nms[named][duplicated(nms[named])])

  if (length(twice)) {
    blockr_abort(
      "A name in the list of a board's plugins names one plugin, while the ",
      "list gives {qty(twice)}the name{?s} {twice} to more than one plugin.",
      class = "board_plugins_invalid"
    )
  }

  set_names(lapply(unname(x[named]), plugin_class_id), nms[named])
}

# The plugins of the list `x` by the package of each one's class, and each
# package's by the id of its class, as a board holds them.
# A board holds one plugin of each class, so two of one class are refused.
plugins_by_class <- function(x) {

  ids <- lapply(unname(x), plugin_class_id)
  twice <- unique(chr_ply(ids[duplicated(ids)], pkg_id_label))

  if (length(twice)) {
    blockr_abort(
      "A board holds one plugin of each class, while it is given ",
      "{qty(twice)}two plugins of the class{?es} {twice}.",
      class = "board_plugins_invalid"
    )
  }

  res <- set_names(list(), character())

  for (i in seq_along(ids)) {

    pkg <- ids[[i]][["package"]]

    if (is.null(res[[pkg]])) {
      res[[pkg]] <- set_names(list(), character())
    }

    res[[pkg]][[ids[[i]][["id"]]]] <- x[[i]]
  }

  res
}

# The board, with each of its plugins replaced by what the method of
# `complete_plugin()` for the plugin's class returns. Each method gets the
# board as `validate_board()` passed it, before any plugin completed its
# state, so the order of the plugins does not matter.
complete_board_plugins <- function(board, aliases) {

  plugins <- board_plugins(board)

  for (pkg in names(plugins)) {
    for (id in names(plugins[[pkg]])) {

      res <- complete_plugin(plugins[[pkg]][[id]], board, aliases)
      class_id <- pkg_id(pkg, id)

      if (!is_plugin(res) || !same_pkg_id(plugin_class_id(res), class_id)) {
        blockr_abort(
          "The method of `complete_plugin()` for plugin class ",
          "{pkg_id_label(class_id)} returns no plugin of that class.",
          class = "plugin_complete_invalid"
        )
      }

      plugins[[pkg]][[id]] <- res
    }
  }

  board[["plugins"]] <- plugins

  board
}

# A board holds its plugins in a list by package, each package's in a list by
# the id of each plugin's class, as `plugins_by_class()` makes it.
validate_board_plugins <- function(plugins) {

  by_package <- function(x) {
    is.list(x) && !is.object(x) && has_unique_names(x)
  }

  valid <- by_package(plugins) &&
    all(
      lgl_ply(
        plugins,
        function(x) by_package(x) && all(lgl_ply(x, is_plugin))
      )
    )

  if (!valid) {
    blockr_abort(
      "Expecting the plugins of a board to be a list by package of lists of ",
      "plugins by the id of each plugin's class.",
      class = "board_plugins_invalid"
    )
  }

  for (pkg in names(plugins)) {
    for (id in names(plugins[[pkg]])) {
      held <- plugin_class_id(plugins[[pkg]][[id]])
      if (!same_pkg_id(held, pkg_id(pkg, id))) {
        blockr_abort(
          "A board holds each plugin under the package and the id of its ",
          "class.",
          class = "board_plugins_invalid"
        )
      }
    }
  }

  invisible(plugins)
}

complete_unary_inputs <- function(x, blocks) {

  ids <- names(blocks)

  to_complete <- x$to %in% ids[int_ply(blocks, block_arity) == 1L] & (
    is.na(x$input) | nchar(x$input) == 0L
  )

  inputs <- lapply(blocks[unique(x$to[to_complete])], block_data_inputs)

  x$input[to_complete] <- chr_ply(inputs[x$to[to_complete]], identity)

  x
}

validate_board_blocks_links <- function(blocks, links) {

  ids <- names(blocks)

  if (!all(links$from %in% ids) || !all(links$to %in% ids)) {
    blockr_abort(
      "Expecting all links to refer to known block IDs.",
      class = "board_block_link_name_mismatch"
    )
  }

  arity <- int_ply(blocks, block_arity)

  for (i in Filter(Negate(is.na), unique(arity))) {

    fail <- table(factor(links$to, levels = ids[arity == i])) > i

    if (any(fail)) {
      blockr_abort(
        "{i}-ary blocks are expected to have at most {i} incoming edge{?s}, ",
        "which does not hold for {qty(sum(fail))}block{?s} ",
        "{names(fail)[fail]}.",
        class = "board_block_link_arity_mismatch"
      )
    }
  }

  inputs <- lapply(blocks[!is.na(arity)], block_data_inputs)

  for (i in intersect(links$to, names(inputs))) {

    unknown <- setdiff(links$input[links$to == i], inputs[[i]])

    if (length(unknown)) {
      blockr_abort(
        "Block {i} expects input{?s} {inputs[[i]]} but received {unknown} ",
        "instead.",
        class = "board_block_link_input_mismatch"
      )
    }
  }

  invisible()
}

validate_board_blocks_stacks <- function(blocks, stacks) {

  for (i in seq_along(stacks)) {

    stk <- stacks[[i]]
    chk <- is.element(stk, names(blocks))

    if (!all(chk)) {
      blockr_abort(
        "Unknown {qty(sum(!chk))}block{?s} {stk[!chk]} {?is/are} assigned to ",
        "stack {names(stacks)[i]}.",
        class = "board_block_stack_name_mismatch"
      )
    }
  }

  invisible()
}

#' @param x Board object
#' @rdname new_board
#' @export
validate_board <- function(x) {
  UseMethod("validate_board", x)
}

#' @export
validate_board.board <- function(x) {

  if (!is.list(x)) {
    blockr_abort(
      "Expecting a board object to be list-like.",
      class = "board_list_like_invalid"
    )
  }

  cmps <- c("blocks", "links")

  if (!all(cmps %in% names(x))) {
    blockr_abort(
      "Expecting a board object to contain components {cmps}.",
      class = "board_list_components_invalid"
    )
  }

  id <- board_id(x)

  if (!is_string(id)) {
    blockr_abort(
      "Expecting the board ID to be a string.",
      class = "board_id_invalid"
    )
  }

  validate_ids(id, "Board", "board_id_invalid")

  name <- board_name(x)

  if (!is_string(name) || is.na(name)) {
    blockr_abort(
      "Expecting the board name to be a string.",
      class = "board_name_invalid"
    )
  }

  blks <- validate_blocks(board_blocks(x))

  validate_board_blocks_links(blks, validate_links(board_links(x)))
  validate_board_blocks_stacks(blks, validate_stacks(board_stacks(x)))
  validate_board_plugins(board_plugins(x))

  x
}

#' @export
validate_board.default <- function(x) {
  check_board(x)
}

#' @rdname new_board
#' @export
is_board <- function(x) {
  inherits(x, "board")
}

# A getter checks only that it reads a board. The function `validate_board()`
# checks a board in full.
check_board <- function(x) {

  if (!is_board(x)) {
    blockr_abort(
      "Expecting a board object to inherit from \"board\".",
      class = "board_inheritance_invalid"
    )
  }

  invisible(x)
}

#' @export
as.matrix.board <- function(x, ...) {

  block_ids <- board_block_ids(x)
  links <- board_links(x)

  as_adjacency_matrix(links$from, links$to, block_ids)
}

#' @rdname topo_sort
#' @export
is_acyclic.board <- function(x) {
  is_acyclic(as.matrix(x))
}

#' Board utils
#'
#' A set of utility functions is available for querying board components,
#' such as blocks, links and stacks. Functions for working with board options
#' are documented in [new_board_options()].
#'
#' @section Blocks:
#' Board blocks can be retrieved using `board_blocks()`. If just the current
#' board IDs are of interest, `board_block_ids()` is available as short for
#' `names(board_blocks(x))`.
#'
#' @param x Board
#'
#' @examples
#' brd <- new_board(
#'   c(
#'      a = new_dataset_block(),
#'      b = new_subset_block()
#'   ),
#'   list(from = "a", to = "b")
#' )
#'
#' board_blocks(brd)
#' board_block_ids(brd)
#'
#' board_links(brd)
#' board_link_ids(brd)
#'
#' board_stacks(brd)
#' board_stack_ids(brd)
#'
#' board_options(brd)
#'
#' board_plugins(brd)
#'
#' board_id(brd)
#' board_name(brd)
#'
#' @return Functions for retrieving components (`board_blocks()`,
#' `board_links()`, `board_stacks()` and `board_options()`) return objects of
#' the corresponding classes `blocks`, `links`, `stacks` and `board_options`,
#' and `board_plugins()` a list by package of lists of plugins by the ids of
#' their classes,
#' while ID getters (`board_block_ids()`, `board_link_ids()` and
#' `board_stack_ids()`) return character vectors, as
#' does `available_stack_blocks()`, and `board_id()` and `board_name()` return
#' a string.
#' The getter `board_option_ids()` returns a list of the IDs of the board
#' options, each a list of a `package` and an `id`.
#'
#' @export
board_blocks <- function(x) {
  check_board(x)
  x[["blocks"]]
}

#' @rdname board_blocks
#' @export
board_block_ids <- function(x) {
  names(board_blocks(x))
}

#' @section Links:
#' Board links can be retrieved using `board_links()`. If only links IDs are
#' of interest, this is available as `board_link_ids()`, which is short for
#' `names(board_links(x))`.
#'
#' @rdname board_blocks
#' @export
board_links <- function(x) {
  check_board(x)
  x[["links"]]
}

#' @rdname board_blocks
#' @export
board_link_ids <- function(x) {
  names(board_links(x))
}

#' @section Stacks:
#' Board stacks can be retrieved using `board_stacks()`. If only the stack IDs
#' are of interest, this is available as `board_stack_ids()`, which is short
#' for `names(board_stacks(x))`. If block IDs that are not already associated
#' with a stack (i.e. "free" blocks) are of interest, this is available as
#' `available_stack_blocks()`.
#'
#' @rdname board_blocks
#' @export
board_stacks <- function(x) {
  check_board(x)
  x[["stacks"]]
}

#' @rdname board_blocks
#' @export
board_stack_ids <- function(x) {
  names(board_stacks(x))
}

#' @section Options:
#' Board options can be retrieved using `board_options()`.
#' If only the option IDs are of interest, this is available as
#' `board_option_ids()`, which calls [board_option_id()] on each board option,
#' so that each ID names the package that lists the board option and its ID
#' within it.
#'
#' @rdname board_blocks
#' @export
board_options <- function(x) {
  UseMethod("board_options")
}

#' @export
board_options.board <- function(x) {
  res <- x[["options"]]
  validate_board_options(res)
  res
}

#' @rdname board_blocks
#' @export
board_option_ids <- function(x) {
  check_board(x)
  lapply(board_options(x), board_option_id)
}

#' @section Plugins:
#' A board's plugins can be retrieved using `board_plugins()`, a list by the
#' package of each plugin's class, and each package's a list of plugins by the
#' id of the plugin's class, each of which holds the state that the board gives
#' the plugin (see [new_plugin()]).
#'
#' @rdname board_blocks
#' @export
board_plugins <- function(x) {
  check_board(x)
  x[["plugins"]]
}

#' @param blocks,stacks Sets of blocks/stacks
#' @rdname board_blocks
#' @export
available_stack_blocks <- function(x, stacks = board_stacks(x),
                                   blocks = board_stack_ids(x)) {

  Reduce(setdiff, lapply(stacks, as.character), blocks)
}

#' @section ID and name:
#' The board's ID, which identifies it, is available as `board_id()`, and its
#' name, which the user calls it by, as `board_name()`.
#'
#' @rdname board_blocks
#' @export
board_id <- function(x) {
  check_board(x)
  attr(x, "id", exact = TRUE)
}

#' @rdname board_blocks
#' @export
board_name <- function(x) {
  check_board(x)
  attr(x, "name", exact = TRUE)
}

#' @export
format.board <- function(x, ...) {

  paste_name_append_empty <- function(x, nme) {
    c(paste0(nme, x[1L]), x[-1L], "")
  }

  out <- c(
    "<board>",
    paste0("ID: \"", board_id(x), "\""),
    paste0("Name: \"", board_name(x), "\"")
  )

  blk <- board_blocks(x)

  if (length(blk)) {

    blk <- lapply(blk, format, ...)
    blk <- map(paste_name_append_empty, blk, names(blk))

    out <- c(
      out,
      "",
      paste0("Blocks[", length(blk), "]:"),
      "",
      unlst(blk)
    )
  }

  lnk <- board_links(x)

  if (length(lnk)) {

    out <- c(
      out,
      paste0("Links[", length(lnk), "]:"),
      "",
      paste0(names(lnk), ": ", format(lnk))
    )
  }

  stk <- board_stacks(x)

  if (length(stk)) {

    stk <- lapply(stk, format, ...)
    stk <- map(paste_name_append_empty, stk, names(stk))

    out <- c(
      out,
      if (length(lnk)) "",
      paste0("Stacks[", length(stk), "]:"),
      "",
      unlst(stk)
    )
  }

  if ((length(blk) && !length(lnk)) || length(stk)) {
    out <- out[-length(out)]
  }

  out <- c(
    out,
    "",
    "Options:",
    format(as_board_options(x))
  )

  plg <- flat_by_package(board_plugins(x))

  if (length(plg)) {

    plg <- lapply(plg, function(p) c(format(p, ...), ""))

    out <- c(
      out,
      "",
      paste0("Plugins[", length(plg), "]:"),
      "",
      unlst(plg)
    )

    out <- out[-length(out)]
  }

  out
}

#' @export
print.board <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @export
str_value.board <- function(x, ...) {
  paste(
    c(
      paste0("<board> \"", board_name(x), "\""),
      str_value(board_blocks(x)),
      str_value(board_links(x)),
      str_value(board_stacks(x)),
      str_value(as_board_options(x)),
      if (length(board_plugins(x))) {
        paste0(
          "plugins: ",
          paste(
            chr_ply(flat_by_package(board_plugins(x)), str_value),
            collapse = ", "
          )
        )
      }
    ),
    collapse = "\n"
  )
}

#' @export
str.board <- function(object, ...) {
  cat_str_value(object, ...)
}
