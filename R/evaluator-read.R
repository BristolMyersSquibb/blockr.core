# Reading the requests that the evaluator queues.
# R checks the properties of each kind as inst/protocol/README.md gives them.
# So R replies `error` at once to a request that it cannot read,
# rather than once the request's turn comes.
# A map that a request leaves out, such as its `args`, reads as empty.

protocol_abort <- function(..., envir = parent.frame()) {
  blockr_abort(..., class = "protocol_request_invalid", envir = envir)
}

# Whether a value is a vector of strings, as an array of strings decodes,
# or an empty array, which decodes as an empty list.
is_strings <- function(x) {
  (is.character(x) && !anyNA(x)) || (is.list(x) && !length(x))
}

# Whether a value is a JSON object as R decodes it,
# a named list, or an empty array or object.
is_json_object <- function(x) {
  is.list(x) && has_unique_names(x)
}

read_blockr_options <- function(req) {

  names <- req[["names"]]

  if (!is_strings(names)) {
    protocol_abort(
      "A blockr_options request names the blockr options it reads, in `names`."
    )
  }

  list(names = as.character(names))
}

read_evaluate <- function(req) {

  fields <- read_block_revision(req, "An evaluate")
  recipe <- req[["recipe"]]

  if (!is.list(recipe) || !is_pkg_id(recipe[["registry_id"]])) {
    protocol_abort(
      "An evaluate carries a recipe that names the registry id of the block's ",
      "class, as the class's package, or null, and its id."
    )
  }

  id <- recipe[["registry_id"]]

  list(
    fields = fields,
    locked = read_evaluate_lock(req[["locked"]]),
    recipe = list(
      registry_id = pkg_id(id[["package"]], id[["id"]]),
      state = read_map(recipe, "state"),
      inputs = read_reads(recipe[["inputs"]], input = TRUE)
    ),
    params = read_map(req, "params")
  )
}

# The block's lock that an evaluation carries, as `read_block_lock()` reads
# it, with `NA` for `null`, which follows the board lock.
# An evaluation that carries none counts as one of `null`.
read_evaluate_lock <- function(x) {
  tryCatch(
    read_block_lock(x, "An evaluate"),
    block_locked_invalid = function(e) {
      protocol_abort(
        "An evaluate carries the block's `locked`, as true, false or null."
      )
    }
  )
}

read_output <- function(req) {
  list(
    output = read_block_revision(req, "An output"),
    options = read_option_values(req),
    info = read_map(req, "info"),
    params = read_map(req, "params")
  )
}

# A request names one of core's types, and R reads it into an object of class
# `{type}_request`, which `request_call()` answers.
# No package adds a type, so R refuses one that is not core's.
read_request <- function(req) {

  type <- req[["type"]]

  if (!is_string(type) || !type %in% request_types()) {
    protocol_abort(
      "A request names one of core's types in `type`: {request_types()}."
    )
  }

  read <- switch(
    type,
    block_class = c(
      list(
        registry_id = read_pkg_id(req, "registry_id"),
        reads = read_reads(req[["reads"]], input = TRUE),
        options = read_option_values(req)
      ),
      read_call(req)
    ),
    output_class = read_output_request(req, NULL),
    renderer = read_output_request(req, read_pkg_id(req, "renderer")),
    option = c(list(option = read_option(req)), read_call(req)),
    plugin = c(
      list(
        plugin = read_plugin_class(req),
        reads = read_reads(req[["reads"]], input = FALSE)
      ),
      read_call(req)
    )
  )

  structure(read, class = c(paste0(type, "_request"), "request"))
}

request_types <- function() {
  c("block_class", "output_class", "renderer", "option", "plugin")
}

# The properties that every request of core's types has: the name of the
# request, its args and, where it carries one, its body.
read_call <- function(req) {

  if (!is_nonempty_string(req[["name"]])) {
    protocol_abort("A request names the request it runs, in `name`.")
  }

  list(name = req[["name"]], args = read_map(req, "args"), body = req[["body"]])
}

# The class of the plugin whose request it is, as an id: a package's
# name and the id of a class of the package's own, which ends in `_plugin`,
# as the package blockr.md and the id md_plugin.
read_plugin_class <- function(req) {

  x <- req[["plugin"]]

  if (!is_pkg_id(x) || is.null(x[["package"]]) ||
        !grepl(".+_plugin$", x[["id"]]) ||
        x[["id"]] %in% core_plugin_classes()) {
    protocol_abort(
      "A request of type plugin names the plugin's class in `plugin`, as its ",
      "package and its id, such as the package blockr.md and the id ",
      "md_plugin."
    )
  }

  pkg_id(x[["package"]], x[["id"]])
}

# The id that a request names in `field`, a package and an id, where the
# package may be `null`, as for a block class that an app script defines.
read_pkg_id <- function(req, field) {

  x <- req[[field]]

  if (!is_pkg_id(x)) {
    protocol_abort(
      "A request of type {req$type} names a package, or null, and an id in ",
      "`{field}`."
    )
  }

  pkg_id(x[["package"]], x[["id"]])
}

# The board option whose request it is, as an id: the package that lists the
# board option and its ID within it, as the package blockr.io and the ID
# data_dir.
read_option <- function(req) {

  x <- req[["option"]]

  if (!is_pkg_id(x) || is.null(x[["package"]])) {
    protocol_abort(
      "A request of type option names the board option in `option`, as its ",
      "package and its id, such as the package blockr.io and the id data_dir."
    )
  }

  pkg_id(x[["package"]], x[["id"]])
}

# The values of the board options that a request or an output carries in
# `options`, an object by package of objects by ID, as a board holds them.
read_option_values <- function(req) {

  res <- read_map(req, "options")

  if (!all(lgl_ply(res, is_json_object))) {
    protocol_abort(
      "The property `options` of a request holds the values of board options ",
      "by package and then by id."
    )
  }

  res
}

# A request of an output's class or of its renderer.
# R counts the output as the result that the request reads.
read_output_request <- function(req, renderer) {

  output <- read_block_revision(req[["output"]], "The output of a request")

  c(
    list(
      output = output,
      renderer = renderer,
      reads = list(output),
      options = read_option_values(req),
      params = read_map(req, "params")
    ),
    read_call(req)
  )
}

read_block_revision <- function(x, what) {

  if (!is.list(x) || !is_nonempty_string(x[["block"]]) ||
        !is_number(x[["revision"]])) {
    protocol_abort("{what} names a block and its revision.")
  }

  list(block = x[["block"]], revision = x[["revision"]])
}

# The results that a recipe's inputs or a request's reads name,
# each by its block and revision.
# Where `input` is set, each names the input that it feeds as well.
# An input named alone is one that R binds itself.
read_reads <- function(x, input) {

  x <- coal(x, list(), fail_all = FALSE)

  if (!is.list(x) || not_null(names(x))) {
    protocol_abort(
      "The results that a request reads are an array of block revisions."
    )
  }

  lapply(
    x,
    function(read) {

      if (!input) {
        return(read_block_revision(read, "Each result that a request reads"))
      }

      if (!is.list(read) || !is_string(read[["input"]])) {
        protocol_abort(
          "Each result that a recipe or a block class's request reads names ",
          "the input it feeds."
        )
      }

      if (is.null(read[["block"]])) {
        return(list(input = read[["input"]]))
      }

      c(
        list(input = read[["input"]]),
        read_block_revision(read, "Each result that a request reads")
      )
    }
  )
}

read_map <- function(x, field) {

  res <- coal(x[[field]], list(), fail_all = FALSE)

  if (!is_json_object(res)) {
    protocol_abort("The property `{field}` of a request holds an object.")
  }

  res
}

# The blocks that a request evaluates or reads, by which a `forget` drops it.
# Of a request that `request_call()` answers, these are the blocks of `reads`.
request_blocks <- function(read) {

  if (inherits(read, "request")) {
    return(unique(unlst(lst_xtr(read[["reads"]], "block"))))
  }

  unique(
    c(
      read[["fields"]][["block"]],
      read[["output"]][["block"]],
      unlst(lst_xtr(read[["recipe"]][["inputs"]], "block"))
    )
  )
}
