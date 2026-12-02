#' @import vctrs
#' @keywords internal
#' @importFrom cli qty
#' @importFrom grDevices col2rgb
#' @importFrom graphics plot
#' @importFrom methods is
NULL

# `datasets` has no function exports (only lazy data), so @importFrom
# can't anchor it, and `glue` is called only by the code the glue block
# builds; reference both here to silence the unused-Imports NOTE.
ignore_unused_imports <- function() list(datasets::iris, glue::glue)

#' @param env An environment that is resolved to a package name
#' @rdname set_names
#' @export
pkg_name <- function(env = parent.frame()) {
  utils::packageName(env)
}

#' @param pkg A string.valued package name or an environment passed to
#' [pkg_name()]
#' @rdname set_names
#' @export
pkg_version <- function(pkg = parent.frame()) {

  if (is.environment(pkg)) {
    pkg <- pkg_name(pkg)
  }

  utils::packageVersion(pkg)
}

#' @rdname set_names
#' @export
pkg_file <- function(..., pkg = parent.frame()) {

  if (is.environment(pkg)) {
    pkg <- pkg_name(pkg)
  }

  # Through the package's own `system.file()` where its namespace is loaded,
  # which for a package that `pkgload::load_all()` loaded is pkgload's, which
  # looks under the package's `inst/`, while base R's looks in its source
  # directory, where no installed file is
  fun <- if (is_string(pkg) && isNamespaceLoaded(pkg)) {
    get("system.file", envir = asNamespace(pkg), mode = "function")
  } else {
    system.file
  }

  fun(..., package = pkg)
}

#' @rdname set_names
#' @export
pkg_avail <- function(...) {
  pkgs <- c(...)
  log_trace("checking availability of package{?s} {pkgs}")
  all(lgl_ply(pkgs, requireNamespace, quietly = TRUE))
}

#' Ids of what packages define
#'
#' A package names what it defines, such as a block class, a plugin class, a
#' renderer, a module that it offers other packages, a command or a board
#' action, by the package and by its id within the package.
#' R holds such an id as a list of the two,
#' as `list(package = "blockr.core", id = "head_block")`,
#' with a package of `NULL` for what an app script defines.
#' It writes one to the client as
#' `{ "package": "blockr.core", "id": "head_block" }`,
#' with `null` for no package, and reads it back as the same list.
#'
#' The function `pkg_id()` makes an id of a package and an id within it,
#' and takes a package of `NA` for none, as a row of [available_blocks()]
#' gives it.
#' It checks neither of the two.
#' The function `is_pkg_id()` tells whether `x` is an id: a list of exactly a
#' `package` and an `id`, in either order, whose package is `NULL` or a string
#' that is not empty, and whose id is a string that is not empty.
#' These are the ids that the client's `core.id()` makes.
#' The function `pkg_id_label()` names an id as core's messages do,
#' as `head_block of blockr.core`,
#' or by its id alone for what an app script defines.
#' Anything else it names as [format()] writes it.
#'
#' @param package The package, a string,
#' or `NULL` or `NA` for what an app script defines
#' @param id The id within the package, a string
#' @param x An id, or any value
#'
#' @return An id for `pkg_id()`, `TRUE` or `FALSE` for `is_pkg_id()`,
#' and a string for `pkg_id_label()`.
#'
#' @examples
#' head <- pkg_id("blockr.core", "head_block")
#' is_pkg_id(head)
#' pkg_id_label(head)
#'
#' pkg_id_label(pkg_id(NULL, "my_block"))
#' is_pkg_id(list(package = "blockr core", id = "head_block"))
#'
#' @export
pkg_id <- function(package, id) {

  if (length(package) == 1L && is.na(package)) {
    package <- NULL
  }

  list(package = package, id = id)
}

#' @rdname pkg_id
#' @export
is_pkg_id <- function(x) {
  is.list(x) && !is.object(x) && length(x) == 2L &&
    setequal(names(x), c("package", "id")) &&
    (is.null(x[["package"]]) || is_nonempty_string(x[["package"]])) &&
    is_nonempty_string(x[["id"]])
}

# Whether `x` and `y` name one thing: whether they hold the same package and
# the same id, as an id does, and as an entry that holds `package` and `id`
# does too.
same_pkg_id <- function(x, y) {
  identical(x[["package"]], y[["package"]]) && identical(x[["id"]], y[["id"]])
}

#' @rdname pkg_id
#' @export
pkg_id_label <- function(x) {

  if (!is.list(x) || !is_string(x[["id"]])) {
    return(paste(format(x), collapse = ", "))
  }

  if (is.null(x[["package"]])) {
    return(x[["id"]])
  }

  paste(x[["id"]], "of", x[["package"]])
}

# How a message names what each row of the data frame `x` names, with its
# package in `package` and its id in `id`, as `pkg_id_label()` names one.
pkg_row_labels <- function(x) {

  ids <- as.character(x[["id"]])
  packages <- as.character(x[["package"]])

  ifelse(is.na(packages), ids, paste(ids, "of", packages))
}

# The entry of the list `x` that the id `id` names, where each entry
# holds a `package` and an `id`, or `NULL` where none does.
find_pkg_id <- function(x, id) {

  for (entry in x) {
    if (same_pkg_id(entry, id)) {
      return(entry)
    }
  }

  NULL
}

# For each row of the data frame `x`, with a `package` and an `id`, the index
# of the first entry of the list `table` that names the same, where each entry
# holds a `package` and an `id`, or `NA` where none does.
match_rows <- function(x, table) {
  int_ply(
    seq_len(nrow(x)),
    function(i) {
      id <- pkg_id(x[["package"]][i], x[["id"]][i])
      hit <- which(lgl_ply(table, same_pkg_id, id))
      if (length(hit)) hit[1L] else NA_integer_
    }
  )
}

# The entries of `x`, a list by package of lists by id, as one list, in the
# order of their packages and, within each package, in their order there.
flat_by_package <- function(x) {
  unlst(lapply(unname(x), unname))
}

# The ids of what `x`, a list by package of lists by id, holds, as a list of
# ids, in the order of their packages and, within each package, in their order
# there.
nested_ids <- function(x) {
  unlst(
    lapply(
      names(x),
      function(pkg) lapply(names(x[[pkg]]), pkg_id, package = pkg)
    )
  )
}
