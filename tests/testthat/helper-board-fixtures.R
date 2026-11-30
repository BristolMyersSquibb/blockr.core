# The fixtures of boards that app scripts build, in inst/board/fixtures, which
# both test suites read.
# Each is a board as constructor calls, here, which gives every id, so that
# none is drawn at random, and the JSON board that `blockr_ser()` writes for it,
# with a description beside it.
# R's suite checks the JSON board, and the client's opens it and saves it as it
# is.
# To write the fixtures again after a change, run write_board_fixtures() with
# the package loaded by pkgload::load_all().

board_fixture_dir <- function() {
  system.file("board", "fixtures", package = "blockr.core")
}

board_fixtures <- function() {
  sub("\\.json$", "", list.files(board_fixture_dir(), pattern = "\\.json$"))
}

board_fixture <- function(name) {
  file <- file.path(board_fixture_dir(), paste0(name, ".json"))
  paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

# The block classes of the fixtures, defined outside a package, as an app
# script defines them, which name their UI modules in the fixtures' modules/.
# There, only the schema of the join block's state exists, since no test loads
# a module.
fixture_classes <- list(
  letters = test_block_class(
    "letters_block",
    expr = function(n = 3L) {
      bbquote(data.frame(x = letters[seq_len(.(n))]))
    },
    ui = js_module(
      file.path(board_fixture_dir(), "modules", "letters-block.js"),
      package = NULL
    )
  ),
  join = test_block_class(
    "join_block",
    inputs = c("x", "y"),
    expr = function(by = character(), all_x = FALSE) {
      bbquote(merge(.(x), .(y), by = .(by), all.x = .(all_x)))
    },
    ui = js_module(
      file.path(board_fixture_dir(), "modules", "join-block.js"),
      package = NULL
    )
  )
)

# Gives packages that no library holds, such as those a test declares for,
# these versions until the calling test ends.
local_versions <- function(..., frame = parent.frame()) {

  versions <- list(...)
  installed <- pkg_version

  testthat::local_mocked_bindings(
    pkg_version = function(pkg = parent.frame()) {

      if (is_string(pkg) && pkg %in% names(versions)) {
        return(package_version(versions[[pkg]]))
      }

      installed(pkg)
    },
    .package = "blockr.core",
    .env = frame
  )
}

# Gives the plugin class `class`, `{name}_plugin`, a method of
# `plugin_version()` that gives `version`, from a namespace of `package`, as
# that package registers it, until `frame` ends.
local_plugin_version <- function(class, version, package = "blockr.test",
                                 frame = parent.frame()) {
  local_method("plugin_version", class, version, package, frame)
}

# A plugin constructor of `package`, which makes plugins of the class whose id
# is the first of the class vector `class`, with the args of `fun` as their
# state, as a constructor that the package defines does, from a namespace of
# the package.
plugin_ctor <- function(fun, class, package = "blockr.test") {

  ns <- list2env(
    list(.packageName = package),
    parent = asNamespace("blockr.core")
  )

  ctor <- function() {
    state <- as.character(names(formals(sys.function())))
    new_plugin(mget(state, envir = environment()), class[1L], class)
  }

  formals(ctor) <- formals(fun)
  environment(ctor) <- list2env(list(class = class), parent = ns)

  ctor
}

# Has the available packages list the plugin classes given, beside those that
# they list already, until `frame` ends, each by its name, as
# `local_plugin_classes(Notes = new_notes_plugin)`, with the constructor that
# makes its plugins, made by `plugin_ctor()`, which gives its package and its
# id. Each class's module is the file of `modules` under its name, as
# `modules = list(Notes = "js/notes.js")`, or `js/{id}.js` in its package.
local_plugin_classes <- function(..., modules = list(),
                                 frame = parent.frame()) {

  given <- list(...)

  classes <- Map(
    function(ctor, name) {
      id <- plugin_class_id(ctor())
      path <- coal(
        modules[[name]],
        paste0("js/", id$id, ".js"),
        fail_all = FALSE
      )
      list(
        package = id$package,
        id = id$id,
        name = name,
        constructor = ctor,
        module = js_module(path, package = id$package)
      )
    },
    given,
    names(given)
  )

  listed <- available_plugin_classes

  testthat::local_mocked_bindings(
    available_plugin_classes = function() {
      res <- listed()
      for (cls in classes) {
        res[[cls$package]][[cls$id]] <- cls
      }
      res
    },
    .package = "blockr.core",
    .env = frame
  )

  invisible()
}

# The IDs of core's board options given, as a list, as R gives the IDs of the
# board options that a component reads.
core_option_ids <- function(...) {
  lapply(c(...), pkg_id, package = "blockr.core")
}

# A board option constructor of `package`, which makes board options of the
# ID `id`, as a constructor that the package defines does, from a namespace of
# the package.
option_ctor <- function(id, package = "blockr.test") {

  ns <- list2env(
    list(.packageName = package),
    parent = asNamespace("blockr.core")
  )

  ctor <- function(value) new_board_option(id, value)
  environment(ctor) <- list2env(list(id = id), parent = ns)

  ctor
}

# A method of `generic` for `class` that returns `value`, from a namespace of
# `package`, until `frame` ends.
# A class given a method twice in a frame loses it in the second's cleanup,
# which runs first.
local_method <- function(generic, class, value, package, frame) {

  method <- function(x, ...) value
  environment(method) <- list2env(list(.packageName = package, value = value))

  registerS3method(generic, class, method, envir = asNamespace("blockr.core"))

  table <- get(".__S3MethodsTable__.", envir = asNamespace("blockr.core"))
  key <- paste0(generic, ".", class)

  withr::defer(
    rm(list = intersect(key, ls(table, all.names = TRUE)), envir = table),
    envir = frame
  )

  invisible()
}

# The frontend Sheet of the package blockr.test, whose method of
# `frontend_theme()` returns `theme`, until `frame` ends.
local_sheet_frontend <- function(theme, frame = parent.frame()) {

  local_plugin_classes(
    Sheet = plugin_ctor(function() NULL, c("sheet_plugin", "frontend_plugin")),
    frame = frame
  )
  local_versions(blockr.test = "0.1.0", frame = frame)
  local_method("frontend_theme", "sheet_plugin", theme, "blockr.test", frame)
}

# The plugin constructors of the package blockr.test of the fixtures, whose
# classes it defines in JavaScript: a frontend, of the class grid_plugin, the
# notes of the class notes_plugin, and the tools of the class tools_plugin,
# which keep no state.
fixture_plugins <- list(
  grid = plugin_ctor(
    function(columns = 2L) NULL,
    c("grid_plugin", "frontend_plugin")
  ),
  notes = plugin_ctor(function(notes = list()) NULL, "notes_plugin"),
  tools = plugin_ctor(function() NULL, "tools_plugin")
)

# What the package blockr.test of the fixtures lists in its
# `._BLOCKR_MODULES_`: its plugin classes, "Grid", "Notes" and "Tools", each
# with its module, beside which the package ships the schema of the state of
# its plugin class notes_plugin, in notes.schema.json beside notes.js, its
# files here in the fixtures' blockr.test/, as it would install them, at the
# version 0.1.0.
# Its method of `plugin_version()` gives the class notes_plugin version 2.
# The block registry is restored once `frame` ends, so that the classes that
# serving a fixture registers go too.
local_fixture_package <- function(frame = parent.frame()) {

  # Linting skips the call of local_block_registry(), a helper of another
  # file, which lintr does not see.
  local_block_registry(frame) # nolint: object_usage_linter.

  # Linting skips the call of local_listing(), a helper of another file, which
  # lintr does not see.
  local_listing("blockr.test", frame = frame) # nolint: object_usage_linter.

  local_plugin_version("notes_plugin", 2L, frame = frame)

  local_plugin_classes(
    Grid = fixture_plugins$grid,
    Notes = fixture_plugins$notes,
    Tools = fixture_plugins$tools,
    modules = list(
      Grid = "js/grid.js",
      Notes = "js/notes.js",
      Tools = "js/tools.js"
    ),
    frame = frame
  )

  local_versions(blockr.test = "0.1.0", frame = frame)

  installed <- package_file

  testthat::local_mocked_bindings(
    package_file = function(path, package) {

      if (!identical(package, "blockr.test")) {
        return(installed(path, package))
      }

      path <- file.path(board_fixture_dir(), "blockr.test", path)

      if (file.exists(path)) path else ""
    },
    .package = "blockr.core",
    .env = frame
  )

  invisible()
}

# The R values of each fixture, by its file name: a description and the board
# as constructor calls.
board_fixture_values <- function() {

  new_letters_block <- block_constructor(fixture_classes$letters)
  new_join_block <- block_constructor(fixture_classes$join)

  list(
    board = list(
      description = paste(
        "A board that an app script builds, with every id given, so that",
        "none is drawn at random. Its block classes are defined outside a",
        "package, so the registry id of each holds a package of null beside",
        "the class's id, and it holds no",
        "plugin, so the JSON board records only blockr.core, the package",
        "that lists the board option n_rows. The UI of the join",
        "block ships the schema of its state. R writes that block's by, a",
        "vector of length one, as an array, and its all_x as a value, while",
        "it writes the state of the letters blocks bare. The stack of one",
        "block keeps its blocks an array, by the schema of a JSON board, and",
        "the value of n_rows is recorded with the version of its shape and",
        "blockr.core, the package that lists it, as each board option's",
        "value is. The stack has a color, a hex color",
        "that frontends draw it in. The block b holds a locked of false,",
        "which leaves it open under the board lock, while the blocks a and c",
        "hold null, which R writes for a lock of NA and which follows the",
        "board lock. The client opens the JSON board and saves it as it is."
      ),
      board = new_board(
        blocks = c(
          a = new_letters_block(block_name = "Letters"),
          b = new_letters_block(
            n = 5L,
            block_name = "More letters",
            locked = FALSE
          ),
          c = new_join_block(by = "x", block_name = "Join")
        ),
        links = links(
          ac = new_link("a", "c", "x"),
          bc = new_link("b", "c", "y")
        ),
        stacks = stacks(s1 = new_stack("a", "Input", color = "#66c2a5")),
        options = new_n_rows_option(25L),
        id = "curious_otter",
        name = "Sales review"
      )
    ),
    plugins = list(
      description = paste(
        "A board that holds the state of two plugins of the package",
        "blockr.test, which defines their classes in JavaScript, under the",
        "package and then under the id of each one's class, each with the",
        "version of its class's state. The",
        "plugin of the class grid_plugin",
        "is a frontend, and the plugin of the class notes_plugin",
        "holds two notes. The package ships the schema of the state of its",
        "notes class beside the module that it lists for the class, here",
        "blockr.test/js/notes.schema.json beside blockr.test/js/notes.js.",
        "By that schema, R writes the notes as an array, and the blocks of",
        "each note",
        "as an array, the empty one included. It writes the state of the grid",
        "plugin, whose class the package gives no schema, bare. The list of",
        "the board's plugins holds a third, of the class",
        "tools_plugin, whose constructor gives it no state, so R",
        "writes nothing for it and records no version of its class. The",
        "package gives the notes class version 2 through its method of",
        "plugin_version(), and the grid class has no such method, so the",
        "board records it at version 1. R records blockr.test among the",
        "board's packages, as the package of the plugins' classes. A",
        "client keeps the state of a plugin only where the app runs the",
        "plugin and blockr.test registers its class, and drops it otherwise."
      ),
      board = new_board(
        blocks = c(a = new_letters_block(block_name = "Letters")),
        plugins = list(
          fixture_plugins$grid(),
          fixture_plugins$notes(
            notes = list(
              list(text = "To check", blocks = "a"),
              list(text = "Later", blocks = character())
            )
          ),
          fixture_plugins$tools()
        ),
        id = "quiet_heron",
        name = "Grid"
      )
    )
  )
}

write_board_fixtures <- function(dir = file.path("inst", "board",
                                                 "fixtures")) {

  local_fixture_package()

  values <- board_fixture_values()

  for (name in names(values)) {

    fixture <- c(
      list(description = values[[name]]$description),
      blockr_ser(values[[name]]$board)
    )

    writeLines(
      json_str(fixture, auto_unbox = TRUE, pretty = TRUE),
      file.path(dir, paste0(name, ".json")),
      useBytes = TRUE
    )
  }

  invisible(dir)
}
