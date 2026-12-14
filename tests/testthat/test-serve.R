# The apps that serve() returns, for a board, the path of a JSON board and a
# block that serve() serves alone: what R reads as serve() is called, the page,
# and the server function, which a test session runs as the Shiny transport
# carries the client's messages to it.

served_board <- function() {
  new_board(
    c(a = new_dataset_block("BOD"), b = new_head_block(n = 3L)),
    list(from = "a", to = "b"),
    id = "served_board",
    name = "Served"
  )
}

test_that("serve() serves a board, whose JSON R writes as serve() is called", {

  board <- served_board()
  app <- serve(board)

  expect_s3_class(app, "shiny.appobj")

  reply <- served_replies(app, hello_message())[[1L]]

  expect_identical(reply$status, "ok")
  expect_identical(
    reply$board,
    decode_message(encode_message(blockr_ser(board)))
  )
  expect_null(reply$bound)
  expect_identical(reply$lock, list(board = FALSE, load = FALSE))

  # So a board that R cannot write as JSON fails as the script runs.
  expect_error(
    serve(new_board(options = new_n_rows_option(as.Date("2024-01-01")))),
    class = "board_value_invalid"
  )
})

test_that("serve() registers the board's classes from their registrations", {

  local_declared(block_registry)

  # So that core's listing gives the static block's class
  unregister_blocks(pkg_id("blockr.core", "static_block"))

  cls <- test_block_class(
    "note_block",
    expr = function(text = "") bbquote(.(text)),
    ui = js_module("note-block.js", package = NULL)
  )

  board <- new_board(
    c(
      a = block_constructor(cls)("Hi"),
      b = new_static_block("datasets::BOD"),
      c = new_head_block()
    )
  )

  # A class that the script defines stops the app until the script registers
  # it, naming each block of such a class
  expect_error(
    serve(board),
    "a (note_block)",
    fixed = TRUE,
    class = "board_classes_unregistered"
  )

  register_block(block_constructor(cls), "Note", "A note")

  labels <- c("note_block", "static_block of blockr.core")
  head <- get_registry_entry(core_head_id())
  rows <- core_block_rows()

  app <- serve(board, blocks = rows[rows[["id"]] == "head_block", ])
  registry <- served_registry(app)

  # Each under the registry id that its class gives, so that a class from a
  # package keeps its package, with the metadata that its registration gives,
  # in the app's block registry alone
  expect_setequal(
    ref_labels(registry_entries(registry)),
    c(labels, "head_block of blockr.core")
  )
  expect_false(lists_block("static_block", "blockr.core"))
  expect_identical(
    get_registry_entry(pkg_id(NULL, "note_block"), registry)$name,
    "Note"
  )

  static <- get_registry_entry(pkg_id("blockr.core", "static_block"), registry)

  expect_identical(static$block_class$package, "blockr.core")
  expect_identical(static$name, "static block")
  expect_identical(static$description, "Evaluate an R expression")

  # A class that the block registry holds keeps its entry
  expect_identical(get_registry_entry(core_head_id(), registry), head)

  # The reply to `hello` sends each of them, so that the client offers the
  # static block too, by the name that its registration gives
  reply <- served_replies(app, hello_message())[[1L]]

  expect_identical(
    ref_labels(reply$block_registry),
    ref_labels(registry_entries(registry))
  )
  expect_identical(
    reply_entry(reply$block_registry, "static_block", "blockr.core")$name,
    "static block"
  )
})

test_that("serve() builds the app's block registry of the classes it offers", {

  local_declared(block_registry)
  unregister_blocks()

  # Every available class by default, beside the classes of the board
  expect_contains(
    ref_labels(registry_entries(served_registry(serve(served_board())))),
    c("merge_block of blockr.core", "csv_block of blockr.core")
  )

  # The methods for a board and for a path take the classes that the app
  # offers, and refuse one that no available package lists as they are called
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(unclass(encode_message(proto_served_file())), path)

  rows <- core_block_rows()
  absent <- data.frame(package = "blockr.absent", id = "absent_block")

  for (x in list(served_board(), path)) {

    registry <- served_registry(
      serve(x, blocks = rows[rows[["id"]] == "csv_block", ])
    )

    held <- ref_labels(registry_entries(registry))

    expect_contains(held, "csv_block of blockr.core")
    expect_false("merge_block of blockr.core" %in% held)

    expect_error(
      serve(x, blocks = absent),
      "Package blockr.absent, whose block classes the app offers, is not ",
      class = "block_classes_unavailable"
    )
  }

  # The block registry of the process holds none of the apps' classes
  expect_identical(nrow(list_blocks()), 0L)
})

test_that("an app's sessions read the block registry that serve() built", {

  local_declared(block_registry)
  unregister_blocks()

  rows <- core_block_rows()
  app <- serve(served_board(), blocks = rows)

  # A later register_block() or serve() leaves the app as it was, while the
  # later app holds the class that the script registered
  dir <- withr::local_tempdir()
  module <- file.path(dir, "note-block.js")
  writeLines("export default function mount() {}", module)

  note <- outside_class("note_block", function(text = "") bbquote(.(text)), dir)
  register_block(block_constructor(note), "Note", "A note")

  later <- serve(
    served_board(),
    blocks = rows[rows[["id"]] %in% c("dataset_block", "head_block"), ]
  )

  expect_setequal(
    ref_labels(served_replies(app, hello_message())[[1L]]$block_registry),
    paste(rows[["id"]], "of blockr.core")
  )
  expect_identical(
    ref_labels(served_replies(later, hello_message())[[1L]]$block_registry),
    c("dataset_block of blockr.core", "head_block of blockr.core", "note_block")
  )

  # The app evaluates its blocks, answers their requests and makes their
  # outputs by its registry, whose classes the block registry of the process
  # lacks
  replies <- served_replies(
    app,
    hello_message(),
    list(
      evaluate_request("2", "a", 1L, sample_recipe("a")),
      list(
        id = "3", kind = "request", type = "block_class",
        registry_id = core_head_id(), block = "b", name = "n_max",
        args = obj(), reads = list(recipe_input("a", 1L, "data"))
      ),
      output_request("4", "a", 1L, params = list(page_size = 5L))
    )
  )

  expect_identical(chr_xtr(replies[-1L], "status"), c("ok", "ok", "ok"))
  expect_identical(replies[[3L]]$value, 150L)

  # So does the board lock, which R reads from the opening board as serve() is
  # called where the load lock is on too, and otherwise from each block's first
  # evaluation
  withr::local_options(blockr.locked = TRUE, blockr.lock_load = TRUE)

  expect_no_error(serve(served_board(), blocks = rows))

  withr::local_options(blockr.lock_load = FALSE)

  replies <- served_replies(
    serve(served_board(), blocks = rows),
    hello_message(),
    list(evaluate_request("2", "a", 1L, sample_recipe("a")))
  )

  expect_identical(replies[[2L]]$status, "ok")
})

test_that("an app's replies name the board options that serve() read", {

  local_installed_package()

  app <- serve(new_board())

  # A process that runs the app without the script that built it has loaded
  # none of the packages whose listings serve() read, as here, where the test
  # unloads optprobe
  unloadNamespace("optprobe")

  reply <- served_replies(app, hello_message())[[1L]]

  # Its replies name them all the same, by package and then by ID, and R
  # loads no package for them
  expect_named(reply$options[["optprobe"]], "probe_gap")
  expect_false(isNamespaceLoaded("optprobe"))
})

test_that("blocks and plugins read their rows alike, and plugins no file", {

  # A YAML file of block classes gives rows in its order, with the id `NA` for
  # all of a package's classes
  file <- withr::local_tempfile(fileext = ".yml")
  writeLines(
    c("- blockr.dag", "- blockr.core:", "  - head_block", "  - glue_block"),
    file
  )

  rows <- yaml_block_rows(file)

  expect_identical(rows[["package"]], c("blockr.dag", rep("blockr.core", 2L)))
  expect_identical(rows[["id"]], c(NA, "head_block", "glue_block"))

  # Each argument's errors keep its own class and words, and only `blocks`
  # takes the path of a YAML file
  expect_error(
    serve(served_board(), blocks = 1L),
    paste(
      "The block classes that an app offers are expected as a data frame",
      "with the character columns `package` and `id`, as `available_blocks()`",
      "gives, or as the path of a YAML file."
    ),
    fixed = TRUE,
    class = "block_classes_invalid"
  )
  expect_error(
    serve(served_board(), plugins = file),
    paste(
      "The plugins that an app runs are expected as a data frame with the",
      "character columns `package` and `id`, as `available_plugins()` gives."
    ),
    fixed = TRUE,
    class = "app_plugins_invalid"
  )
})

test_that("serve() registers the class of a block that it serves alone", {

  local_declared(block_registry)
  unregister_blocks(pkg_id("blockr.core", "static_block"))
  register_block(new_class_head_block, "Head", "First rows")

  app <- serve(new_static_block("datasets::BOD"))
  registry <- served_registry(app)

  # The block's class alone, whatever the script registered, from the listing
  # of its package, and in the block registry of the process none
  expect_identical(
    registry_rows(registry),
    data.frame(package = "blockr.core", id = "static_block")
  )
  expect_false(lists_block("static_block", "blockr.core"))
  expect_identical(
    get_registry_entry(pkg_id("blockr.core", "static_block"), registry)$name,
    "static block"
  )

  # A class that the script defines needs its registration here too
  expect_error(
    serve(block_constructor(note_class())()),
    class = "board_classes_unregistered"
  )

  # R reads no listing but that of the block's package, so a listing of
  # another package that R cannot read stops none of these apps
  local_listing("blockr.probe", list(blocks = list("new_probe_block")))

  expect_error(available_blocks(), class = "package_blocks_invalid")
  expect_no_error(serve(new_static_block("datasets::BOD")))

  # A block takes no `blocks`, which it reads as data for an input of that name
  expect_error(
    serve(
      new_static_block("datasets::BOD"),
      blocks = data.frame(package = "blockr.core", id = "head_block")
    ),
    class = "serve_data_invalid"
  )
})

test_that("serve() replaces a class from outside a package that differs", {

  local_declared(block_registry)

  old <- note_class()
  new <- note_class(n = TRUE)

  # As when a script redefines a class after it registered it
  register_block(block_constructor(old), "Note", "A note")

  registry <- served_registry(serve(new_board(c(a = block_constructor(new)()))))

  note <- pkg_id(NULL, "note_block")

  expect_identical(get_registry_entry(note, registry)$block_class, new)
  expect_identical(get_registry_entry(note, registry)$name, "Note")
  expect_identical(get_registry_entry(note)$block_class, old)

  # A class from a package keeps the entry under its id, which the script
  # registered
  held <- note_class(package = "blockr.core")
  register_block(block_constructor(held), "Note", "A note")

  other <- block_constructor(note_class(TRUE, "blockr.core"))
  registry <- served_registry(serve(new_board(c(a = other()))))

  note <- pkg_id("blockr.core", "note_block")

  expect_identical(get_registry_entry(note, registry)$block_class, held)

  # And one that its package lists among the classes that the app offers
  local_load_all_package()

  rows <- available_blocks()
  other <- test_block_class(
    "probe_block",
    expr = function(n = 1L) bbquote(seq_len(.(n))),
    ui = js_module("probe-block.js", package = NULL),
    package = "regprobe"
  )

  registry <- served_registry(
    serve(
      new_board(c(a = block_constructor(other)())),
      blocks = rows[rows[["package"]] == "regprobe", ]
    )
  )

  probe <- pkg_id("regprobe", "probe_block")

  expect_identical(
    get_registry_entry(probe, registry)$block_class,
    get("probe_block", envir = asNamespace("regprobe"))
  )
})

test_that("serve() refuses two classes of one id from outside a package", {

  one <- block_constructor(note_class())
  two <- block_constructor(note_class(n = TRUE))

  board <- new_board(c(a = one(), b = one(), c = two()))

  expect_error(serve(board), "Blocks a and c", class = "board_blocks_invalid")
})

test_that("serve() hands the app's frontend every argument in its `...`", {

  dir <- withr::local_tempdir()
  write_declared_files(dir)

  local_empty_declarations()
  local_declared_package(dir)

  # The app runs blockr.test's frontend in place of core's basic frontend, and
  # R sends what the frontend's method returns for the title in `frontend`
  reply <- served_replies(
    serve(new_board(), title = "Trials"),
    hello_message()
  )[[1L]]

  expect_identical(reply$frontend, list(title = "Trials"))

  # The method gives its default where the script passes no title
  reply <- served_replies(serve(new_board()), hello_message())[[1L]]
  expect_identical(reply$frontend, list(title = "Grid"))

  # So does the path of a JSON board, which never sets what the frontend reads
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(unclass(encode_message(proto_served_file())), path)

  reply <- served_replies(serve(path, title = "Trials"), hello_message())[[1L]]
  expect_identical(reply$frontend, list(title = "Trials"))

  # R calls the method as serve() is called, so an argument that the method
  # refuses stops the app then
  expect_error(
    serve(new_board(), navbar = list()),
    "The Grid frontend takes no argument of `serve()` but `title`.",
    fixed = TRUE
  )

  # The method gets an unnamed argument too, such as the board's ID, which a
  # script written for blockr.core 0.1 passed second
  expect_error(
    serve(new_board(), "my_board"),
    "The Grid frontend takes no argument of `serve()` but `title`.",
    fixed = TRUE
  )
})

test_that("core's basic frontend takes no argument, and reads nothing", {

  board <- served_board()

  # An app without the dock that passes the dock's navbar stops as serve() is
  # called, which evaluates no argument for it
  expect_error(
    serve(board, navbar = default_navbar()),
    paste0(
      "The app's frontend, basic_frontend_plugin of blockr.core, takes no ",
      "argument of `serve()`, and was given `navbar`."
    ),
    fixed = TRUE,
    class = "frontend_args_invalid"
  )

  # So does a script written for blockr.core 0.1, which passed the board's ID
  # second and unnamed, and `id`, `options` and `loader` by name, with a loader
  # that no longer exists
  expect_error(
    serve(board, "my_board"),
    paste0(
      "The app's frontend, basic_frontend_plugin of blockr.core, takes no ",
      "argument of `serve()`, and was given an unnamed argument."
    ),
    fixed = TRUE,
    class = "frontend_args_invalid"
  )

  expect_error(
    serve(board, id = "my_board", options = list(), loader = local_loader()),
    "and was given `id`, `options`, and `loader`.",
    fixed = TRUE,
    class = "frontend_args_invalid"
  )

  path <- withr::local_tempfile(fileext = ".json")
  writeLines(unclass(encode_message(proto_served_file())), path)

  expect_error(
    serve(path, navbar = list(), title = "Trials"),
    "and was given `navbar` and `title`.",
    fixed = TRUE,
    class = "frontend_args_invalid"
  )

  empty <- set_names(list(), character())

  reply <- served_replies(serve(board), hello_message())[[1L]]
  expect_identical(reply$frontend, empty)

  # A block that serve() serves alone has no frontend, and takes its data in
  # `...` still
  reply <- served_replies(
    serve(new_rbind_block(), a = datasets::BOD, b = datasets::BOD),
    hello_message()
  )[[1L]]

  expect_identical(reply$frontend, empty)
  expect_identical(reply$bound, c("a", "b"))
})

test_that("serve() refuses what a frontend's method returns but a list", {

  local_plugin_classes(
    Sheet = plugin_ctor(function() NULL, c("sheet_plugin", "frontend_plugin"))
  )
  local_versions(blockr.test = "0.1.0")

  board <- served_board()

  for (value in list("dark", list("dark"), list(a = 1, a = 2))) {

    local_method(
      "frontend_args",
      "sheet_plugin",
      value,
      "blockr.test",
      environment()
    )

    expect_error(
      serve(board),
      paste0(
        "The method of `frontend_args()` for the frontend ",
        "sheet_plugin of blockr.test returns no list by name, which R writes ",
        "as a JSON object."
      ),
      fixed = TRUE,
      class = "frontend_args_invalid"
    )
  }

  local_method(
    "frontend_args",
    "sheet_plugin",
    list(theme = function() "dark"),
    "blockr.test",
    environment()
  )

  expect_error(
    serve(board),
    paste0(
      "The method of `frontend_args()` for the frontend ",
      "sheet_plugin of blockr.test returns a list that R cannot write as JSON"
    ),
    fixed = TRUE,
    class = "frontend_args_invalid"
  )
})

test_that("serve() sends the app's plugins in its reply to hello", {

  core <- list(
    list(
      package = "blockr.core",
      id = "basic_frontend_plugin",
      name = "Basic frontend",
      version = 1L
    ),
    list(
      package = "blockr.core",
      id = "file_storage_plugin",
      name = "File storage",
      version = 1L
    ),
    list(
      package = "blockr.core",
      id = "edit_board_plugin",
      name = "Edit board",
      version = 1L
    )
  )

  # The package, the id, the name and the version of each plugin's class, in
  # the order of the rows, beside where R serves the class's module
  named <- function(plugins) {
    lapply(plugins, function(x) x[c("package", "id", "name", "version")])
  }

  # By default, the app runs every plugin class that an available package
  # lists, core's Edit board plugin among them
  reply <- served_replies(serve(served_board()), hello_message())[[1L]]

  expect_match(
    app_plugin(reply$plugins, "blockr.core", "basic_frontend_plugin")$module,
    "^blockr.core/js/basic.js\\?v=[0-9a-f]{8}$"
  )

  expect_identical(named(reply$plugins), core)
  expect_false("plugin_versions" %in% names(reply))

  # Rows that narrow them leave out what they do not name, as an app without
  # storage
  rows <- subset(available_plugins(), id != "file_storage_plugin")
  reply <- served_replies(serve(served_board(), plugins = rows),
                          hello_message())[[1L]]

  expect_identical(named(reply$plugins), core[-2L])

  # So does the path of a JSON board
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(unclass(encode_message(proto_served_file())), path)

  reply <- served_replies(serve(path), hello_message())[[1L]]
  expect_identical(named(reply$plugins), core)

  reply <- served_replies(serve(path, plugins = rows), hello_message())[[1L]]
  expect_identical(named(reply$plugins), core[-2L])

  # A block that serve() serves alone runs no plugin
  reply <- served_replies(
    serve(new_head_block(), data = list(data = datasets::BOD)),
    hello_message()
  )[[1L]]

  expect_identical(reply$plugins, list())

  # Rows that R refuses stop the app as serve() is called
  expect_error(
    serve(served_board(), plugins = rows[0L, ]),
    class = "app_plugins_invalid"
  )
  expect_error(serve(path, plugins = "none.yml"), class = "app_plugins_invalid")
})

test_that("serve() refuses a board with a plugin that the app does not run", {

  local_plugin_classes(
    Notes = plugin_ctor(function(text = "") NULL, "notes_plugin")
  )
  local_versions(blockr.test = "0.1.0")

  board <- new_board(
    plugins = plugin_ctor(function(text = "") NULL, "notes_plugin")("To do")
  )

  # The app runs the plugin by default, as the available packages list it
  reply <- served_replies(serve(board), hello_message())[[1L]]

  expect_identical(
    ref_labels(reply$plugins),
    c(
      "basic_frontend_plugin of blockr.core",
      "file_storage_plugin of blockr.core",
      "edit_board_plugin of blockr.core",
      "notes_plugin of blockr.test"
    )
  )
  expect_identical(
    reply$board$board$plugins,
    list(
      blockr.test = list(
        notes_plugin = list(state = list(text = "To do"), version = 1L)
      )
    )
  )

  expect_error(
    serve(
      board,
      plugins = subset(available_plugins(), package != "blockr.test")
    ),
    "notes_plugin of blockr.test, which the app does not run",
    class = "board_plugins_invalid"
  )
})

test_that("serve() serves the path of a JSON board, whose text R sends", {

  path <- withr::local_tempfile(fileext = ".json")
  text <- unclass(encode_message(proto_served_file()))
  writeLines(text, path)

  reply <- served_replies(serve(path), hello_message())[[1L]]

  expect_identical(reply$board, decode_message(text))
  expect_null(reply$bound)

  # R reads the file as serve() is called, so a missing file fails at once.
  expect_error(serve(tempfile()), class = "board_json_missing")
})

test_that("serve() reads the opening board for the locks as it is called", {

  withr::local_options(blockr.locked = TRUE, blockr.lock_load = TRUE)

  board <- proto_json_board(
    obj(
      id = "older",
      name = "Older",
      blocks = obj(
        a = proto_block(pkg_id("blockr.foo", "bar_block"), obj(), "Bar")
      ),
      links = obj(),
      stacks = obj(),
      options = obj(),
      plugins = obj()
    )
  )

  path <- withr::local_tempfile(fileext = ".json")
  writeLines(unclass(encode_message(board)), path)

  expect_error(serve(path), class = "locked_board_unreadable")

  # Every session holds its evaluations to the lock that R read, and R logs
  # the error that it replies.
  app <- serve(served_board())

  withr::local_options(
    blockr.logger = "condition",
    blockr.log_level = "error",
    width = 500L
  )
  local_reset_logging()

  expect_warning(
    replies <- served_replies(
      app,
      hello_message(),
      list(
        evaluate_request(
          "2",
          "a",
          1L,
          list(
            registry_id = pkg_id("blockr.core", "dataset_block"),
            state = list(dataset = "iris", package = "datasets"),
            inputs = list()
          )
        )
      )
    ),
    "Block a at revision 1: The board lock fixes the state of block \"a\""
  )

  expect_identical(replies[[1L]]$lock, list(board = TRUE, load = TRUE))
  expect_identical(replies[[2L]]$status, "error")
  expect_identical(condition_class(replies[[2L]]), "lock_refused")
})

test_that("serve() stops where the logger that the app names cannot work", {

  withr::local_envvar(BLOCKR_LOGGER = "", BLOCKR_OTEL_CLIENT_ENDPOINT = "")
  withr::local_options(blockr.logger = "otel")
  local_reset_logging()

  expect_error(serve(served_board()), class = "otel_logger_unavailable")

  # Where R can write through OpenTelemetry, the client needs a collector too.
  local_mocked_bindings(get_otel_logger = function() list())

  expect_error(serve(served_board()), class = "otel_client_endpoint_missing")

  withr::local_options(blockr.otel_client_endpoint = "https://example.com/otlp")

  expect_s3_class(serve(served_board()), "shiny.appobj")

  withr::local_options(blockr.logger = otel_logger)

  expect_error(serve(served_board()), class = "logger_invalid")
})

test_that("serve() serves a block alone, binding its data by input", {

  app <- serve(new_head_block(n = 3L), data = list(data = datasets::BOD))

  replies <- served_replies(app, hello_message())
  reply <- replies[[1L]]
  blocks <- reply$board$board$blocks

  expect_length(blocks, 1L)
  expect_identical(blocks[[1L]]$registry_id, core_head_id())
  expect_identical(blocks[[1L]]$name, "Head")
  expect_identical(reply$bound, "data")

  # R evaluates the block with the data it holds, which the evaluation names
  # by the input alone.
  replies <- served_replies(
    app,
    hello_message(),
    list(
      evaluate_request(
        "2",
        names(blocks),
        1L,
        list(
          registry_id = core_head_id(),
          state = list(n = 3L, direction = "head"),
          inputs = list(list(input = "data"))
        )
      )
    )
  )

  expect_identical(replies[[2L]]$summary, "<data.frame> [3 × 2]")

  reply <- served_replies(
    serve(
      new_merge_block("Time"),
      data = list(x = datasets::BOD, y = datasets::BOD)
    ),
    hello_message()
  )[[1L]]
  expect_identical(reply$bound, c("x", "y"))

  # The data comes in `...` where `data` is empty, and a variadic block takes
  # it under any names.
  reply <- served_replies(
    serve(new_rbind_block(), a = datasets::BOD, b = datasets::BOD),
    hello_message()
  )[[1L]]
  expect_identical(reply$bound, c("a", "b"))
})

test_that("serve() refuses data that R cannot bind to the block's inputs", {

  expect_error(
    serve(new_rbind_block(), datasets::BOD, datasets::BOD),
    paste0(
      "and 2 entries have no name. A variadic block takes its data under any ",
      "names, as in `serve(new_rbind_block(), a = iris, b = mtcars)`."
    ),
    fixed = TRUE,
    class = "serve_data_invalid"
  )

  expect_error(
    serve(new_head_block(), datasets::BOD),
    "and 1 entry has no name.",
    fixed = TRUE,
    class = "serve_data_invalid"
  )

  expect_error(
    serve(new_head_block(), data = datasets::BOD),
    "is a list by input",
    class = "serve_data_invalid"
  )

  expect_error(
    serve(new_rbind_block(), a = datasets::BOD, a = datasets::BOD),
    "the data names a more than once",
    class = "serve_data_invalid"
  )

  expect_error(
    serve(
      new_merge_block(),
      data = list(x = datasets::BOD, z = datasets::BOD)
    ),
    "The block has no input z. Its inputs are x and y.",
    fixed = TRUE,
    class = "serve_data_invalid"
  )

  expect_error(
    serve(new_dataset_block(), data = list(data = datasets::BOD)),
    "The block has no inputs, so it takes no data",
    class = "serve_data_invalid"
  )
})

test_that("serve() ignores `...` where `data` is given, with a warning", {

  expect_warning(
    app <- serve(
      new_head_block(),
      n = 1,
      datasets::BOD,
      data = list(data = datasets::BOD)
    ),
    paste0(
      "R takes the block's data from `data`, and ignores `n` and an unnamed ",
      "argument in `...`."
    ),
    fixed = TRUE,
    class = "serve_dots_ignored"
  )

  reply <- served_replies(app, hello_message())[[1L]]

  expect_identical(reply$bound, "data")
})

test_that("the page names the import map first and starts the client", {

  page <- htmltools::renderTags(serve_page())

  expect_identical(page$dependencies[[1L]]$name, "blockr-import-map")
  expect_match(
    page$dependencies[[1L]]$head,
    "<script type=\"importmap\">",
    fixed = TRUE
  )
  # The stylesheet of blockr.ui comes first, with the theme variables that
  # core's stylesheet reads, and core's after it.
  at <- function(url) regexpr(url, page$head, fixed = TRUE)
  ui_css <- at("blockr.ui/js/blockr-ui.css?v=")
  core_css <- at("blockr.core/js/blockr-core.css?v=")
  expect_gt(ui_css, 0L)
  expect_gt(core_css, ui_css)
  expect_match(
    page$html,
    "import { startPage } from \"./blockr.core/js/blockr-core.js?v=",
    fixed = TRUE
  )
  expect_match(
    page$html,
    "startPage({ el: document.getElementById(\"blockr-page\") });",
    fixed = TRUE
  )

  page <- htmltools::renderTags(serve_page(alone = TRUE))

  expect_match(page$html, "\"blockr-page\"), alone: true });", fixed = TRUE)
})

test_that("the page shows the loading note in the system's theme at once", {

  page <- htmltools::renderTags(serve_page())

  expect_match(
    page$head,
    "<meta name=\"color-scheme\" content=\"light dark\"/>",
    fixed = TRUE
  )
  expect_match(
    page$html,
    paste0(
      "<div id=\"blockr-page\">\\s*",
      "<div role=\"status\" class=\"bc:loading-note\">"
    )
  )
  expect_match(
    page$html,
    paste0(
      "<progress class=\"bc:spinner\" aria-label=\"Loading the board\">",
      "</progress>"
    ),
    fixed = TRUE
  )
  expect_match(
    page$html,
    "<span aria-hidden=\"true\">Loading the board\u2026</span>",
    fixed = TRUE
  )
})

test_that("the page leaves its mode to its root, whatever `dark_mode` is", {

  # The board option `dark_mode` sets the attribute `data-bk-mode` on the
  # page's root, under which blockr.ui's stylesheet sets the browser's
  # color-scheme in each mode. So R writes `light dark` into the tag, whatever
  # value the blockr option gives.
  withr::local_options(blockr.dark_mode = "dark")

  page <- htmltools::renderTags(serve_page())

  expect_match(
    page$head,
    "<meta name=\"color-scheme\" content=\"light dark\"/>",
    fixed = TRUE
  )
  expect_false(grepl("data-bc-theme", page$html, fixed = TRUE))
})

test_that("a line in the page's head sets the mode before the page paints", {

  withr::local_options(blockr.dark_mode = "dark")

  page <- htmltools::renderTags(serve_page())
  line <- as.character(mode_script())

  # It comes before the stylesheets, which key the theme variables on the
  # mode
  expect_match(page$head, line, fixed = TRUE)
  expect_lt(
    regexpr(line, page$head, fixed = TRUE),
    regexpr("rel=\"stylesheet\"", page$head, fixed = TRUE)
  )

  # The user's pick, which the client keeps in the browser's local storage,
  # wins over the blockr option, which wins over the system's preference
  pick <- regexpr(
    "blockr/board_option/blockr.core/dark_mode",
    line,
    fixed = TRUE
  )
  given <- regexpr("mode = \"dark\";", line, fixed = TRUE)
  system <- regexpr("prefers-color-scheme: dark", line, fixed = TRUE)

  expect_gt(pick, 0L)
  expect_gt(given, pick)
  expect_gt(system, given)

  # It takes a pick only of the version of the board option's shape that R
  # gives
  expect_match(line, "pick.version === 1 &&", fixed = TRUE)
  expect_match(
    as.character(mode_script(version = 3L)),
    "pick.version === 3 &&",
    fixed = TRUE
  )
  expect_match(
    line,
    "document.documentElement.setAttribute(\"data-bk-mode\", mode)",
    fixed = TRUE
  )

  # Without a mode of the blockr option, the line goes from the user's pick to
  # the system's preference
  withr::local_options(blockr.dark_mode = NULL)

  expect_false(
    grepl("mode = \"", as.character(mode_script()), fixed = TRUE)
  )
})

test_that("the line in the page's head reads the blockr option as the client", {

  modes <- list(
    list(TRUE, "dark"),
    list(FALSE, "light"),
    list("dark", "dark"),
    list("light", "light"),
    list(" TRUE ", "dark"),
    list("F", "light"),
    list("blue", NULL),
    list(c("dark", "light"), NULL),
    list(NA, NULL)
  )

  for (mode in modes) {
    withr::with_options(
      list(blockr.dark_mode = mode[[1L]]),
      expect_identical(blockr_mode(), mode[[2L]], info = deparse(mode[[1L]]))
    )
  }

  # An environment variable sets a string, which reads as the logical that it
  # holds
  withr::with_envvar(
    c(BLOCKR_DARK_MODE = "true"),
    expect_identical(blockr_mode(), "dark")
  )

  # Where the R option and the environment variable disagree, R reads no mode,
  # and the page follows the user's pick or the system
  withr::with_envvar(
    c(BLOCKR_DARK_MODE = "light"),
    withr::with_options(
      list(blockr.dark_mode = "dark"),
      expect_null(blockr_mode())
    )
  )

  expect_null(blockr_mode())
})

test_that("serve() writes the frontend's theme, then the app's, in the head", {

  # The frontend sets its own popover and spacing in both modes, and the app
  # its own primary color and popover in light mode alone.
  front <- blockr.ui::new_blockr_theme(
    light = list("--bk-color-popover" = "#fafafa", "--bk-spacing" = "0.3rem"),
    dark = list("--bk-color-popover" = "#262626", "--bk-spacing" = "0.3rem")
  )
  theme <- blockr.ui::new_blockr_theme(
    light = list(
      "--bk-color-primary" = "#be2bbb",
      "--bk-color-popover" = "#ffffff"
    )
  )

  local_sheet_frontend(front)

  # The rules of the app's theme come after those of the frontend's, with the
  # same selectors, so that the app's popover wins in light mode.
  rules <- paste0("<style>", format(front), "\n\n", format(theme), "</style>")

  for (x in list(served_board(), local_board_path())) {

    head <- served_head(serve(x, theme = theme))

    expect_match(head, rules, fixed = TRUE)

    # The rules follow the stylesheet of blockr.ui, so that the browser has
    # them as it first paints the page.
    at <- function(text) regexpr(text, head, fixed = TRUE)
    expect_gt(at(rules), at("blockr.ui/js/blockr-ui.css?v="))
  }

  # A block that serve() serves alone has no frontend, so its page holds the
  # app's theme alone.
  head <- served_head(
    serve(new_head_block(), data = list(data = datasets::BOD), theme = theme)
  )

  expect_match(head, paste0("<style>", format(theme), "</style>"), fixed = TRUE)
})

test_that("serve() takes the app's theme from the blockr option `theme`", {

  plugins <- subset(available_plugins(), package == "blockr.core")
  path <- local_board_path()

  apps <- function(...) {
    list(
      serve(served_board(), plugins = plugins, ...),
      serve(path, plugins = plugins, ...),
      serve(new_head_block(), data = list(data = datasets::BOD), ...)
    )
  }

  # Where nothing sets the blockr option, the app's theme has no values, and
  # core's basic frontend keeps every default, so no page holds a theme's
  # rules.
  # Each rule of a theme selects a mode, as `[data-bk-mode="dark"]` does,
  # while the line that sets the page's mode names the attribute in no
  # selector (see `mode_script()`).
  for (app in apps()) {
    expect_no_match(served_head(app), "[data-bk-mode=", fixed = TRUE)
  }

  theme <- blockr.ui::new_blockr_theme(
    light = list("--bk-color-primary" = "#be2bbb"),
    dark = list("--bk-color-primary" = "#d66bd3")
  )

  withr::local_options(blockr.theme = theme)

  for (app in apps()) {
    expect_match(
      served_head(app),
      paste0("<style>", format(theme), "</style>"),
      fixed = TRUE
    )
  }

  # The theme that an app script passes to serve() wins over the option's.
  other <- blockr.ui::new_blockr_theme(light = list("--bk-radius" = "0"))

  for (app in apps(theme = other)) {
    expect_match(
      served_head(app),
      paste0("<style>", format(other), "</style>"),
      fixed = TRUE
    )
  }
})

test_that("each method of serve() refuses a theme that is not one", {

  path <- local_board_path()

  methods <- list(
    function(...) serve(served_board(), ...),
    function(...) serve(path, ...),
    function(...) serve(new_head_block(), data = list(data = 1L), ...)
  )

  expected <- function(what) {
    paste0(
      "The app's theme is expected to be a theme, as ",
      "`blockr.ui::new_blockr_theme()` makes it, and `serve()` got ", what,
      ". An app passes its theme to `serve()` in `theme`"
    )
  }

  for (method in methods) {

    expect_error(
      method(theme = NULL),
      expected("`NULL`"),
      fixed = TRUE,
      class = "serve_theme_invalid"
    )
    expect_error(
      method(theme = list(light = list())),
      expected("an object of class list"),
      fixed = TRUE,
      class = "serve_theme_invalid"
    )
  }

  # The environment variable `BLOCKR_THEME` gives the blockr option a string,
  # which is no theme, so only an R option sets it.
  withr::local_envvar(BLOCKR_THEME = "dark")

  for (method in methods) {
    expect_error(
      method(),
      expected("the string \"dark\""),
      fixed = TRUE,
      class = "serve_theme_invalid"
    )
  }
})

test_that("serve() refuses what a frontend's theme method returns but one", {

  local_sheet_frontend(list(light = list("--bk-spacing" = "0.3rem")))

  for (x in list(served_board(), local_board_path())) {
    expect_error(
      serve(x),
      paste0(
        "The method of `frontend_theme()` for the frontend ",
        "sheet_plugin of blockr.test returns an object of class list, where a ",
        "theme is expected, as `blockr.ui::new_blockr_theme()` makes it."
      ),
      fixed = TRUE,
      class = "frontend_theme_invalid"
    )
  }

  # A block that serve() serves alone has no frontend whose theme R reads.
  expect_s3_class(
    serve(new_head_block(), data = list(data = datasets::BOD)),
    "shiny.appobj"
  )
})

test_that("the page sets the color of each category of block classes", {

  page <- htmltools::renderTags(serve_page())

  # A rule on the page's root sets a variable of core's for each category
  # that `suggested_categories()` lists, the same in both modes.
  rule <- paste0(
    "<style>:root {\n",
    "  --bc-color-category-input: #0072b2;\n",
    "  --bc-color-category-transform: #009e73;\n",
    "  --bc-color-category-structured: #56b4e9;\n",
    "  --bc-color-category-plot: #e69f00;\n",
    "  --bc-color-category-table: #cc79a7;\n",
    "  --bc-color-category-model: #f0e442;\n",
    "  --bc-color-category-output: #d55e00;\n",
    "  --bc-color-category-utility: #cccccc;\n",
    "  --bc-color-category-uncategorized: #999999;\n",
    "}</style>"
  )

  expect_match(page$head, rule, fixed = TRUE)

  # The rule follows core's stylesheet, so that the browser has it as it
  # first paints the page.
  at <- function(text) regexpr(text, page$head, fixed = TRUE)
  expect_gt(at(rule), at("blockr.core/js/blockr-core.css?v="))
})

test_that("serve() writes the colors of the blockr option `category_colors`", {

  path <- local_board_path()

  apps <- function() {
    list(
      serve(served_board()),
      serve(path),
      serve(new_head_block(), data = list(data = datasets::BOD))
    )
  }

  withr::local_options(
    blockr.category_colors = c(input = "#1f77b4", `clinical data` = "#7b3294")
  )

  for (app in apps()) {

    head <- served_head(app)

    expect_match(head, "  --bc-color-category-input: #1f77b4;\n", fixed = TRUE)
    expect_match(head, "  --bc-color-category-plot: #e69f00;\n", fixed = TRUE)
    # The name of a category's variable escapes what a CSS variable's name
    # cannot hold as it is, as the client's `categoryVariable()` does.
    expect_match(
      head,
      "  --bc-color-category-clinical\\20 data: #7b3294;\n",
      fixed = TRUE
    )
  }
})

test_that("each method of serve() refuses colors of categories that are none", {

  path <- local_board_path()

  methods <- list(
    function() serve(served_board()),
    function() serve(path),
    function() serve(new_head_block(), data = list(data = 1L))
  )

  withr::local_options(blockr.category_colors = c("#1f77b4", "#ff7f0e"))

  for (method in methods) {
    expect_error(
      method(),
      "The blockr option `category_colors` is expected to be a character",
      fixed = TRUE,
      class = "category_colors_blockr_option_invalid"
    )
  }
})

test_that("R escapes what a variable's name cannot hold of a category", {

  expect_identical(
    unname(
      category_variable(
        c("input", "data_IO-2", "a b", "Donn\u00e9es/\u00e9co")
      )
    ),
    c(
      "--bc-color-category-input",
      "--bc-color-category-data_IO-2",
      "--bc-color-category-a\\20 b",
      "--bc-color-category-Donn\\e9 es\\2f \\e9 co"
    )
  )
})

test_that("serve() serves the files of both themes' fonts, named in the head", {

  dir <- withr::local_tempdir()
  ui_font <- file.path(dir, "ui-sans.woff2")
  app_font <- file.path(dir, "brand sans.woff2")
  writeBin(as.raw(1:8), ui_font)
  writeBin(as.raw(9:16), app_font)

  # The frontend brings a face of its own, which the app's theme then does not
  # use, while the app brings a face of a variable font, which it uses in both
  # modes.
  front <- blockr.ui::new_blockr_theme(
    fonts = list(list(family = "Ui Sans", file = ui_font))
  )
  theme <- blockr.ui::new_blockr_theme(
    light = list("--bk-font-sans" = "Brand Sans, sans-serif"),
    dark = list("--bk-font-sans" = "Brand Sans, sans-serif"),
    fonts = list(
      list(family = "Brand Sans", file = app_font, weight = "100 900")
    )
  )

  local_sheet_frontend(front)

  head <- served_head(serve(served_board(), theme = theme))

  # R serves each file from no package, in a directory named by its hash, as
  # it serves a module that a script defines.
  url <- function(file) {
    url_path("blockr-modules", file.path(file_hash(file), basename(file)))
  }

  for (file in c(ui_font, app_font)) {
    expect_true(
      file.exists(file.path(served_dir(), utils::URLdecode(url(file))))
    )
  }

  face <- function(family, weight, file) {
    paste0(
      "@font-face {\n",
      "  font-family: \"", family, "\";\n",
      "  font-style: normal;\n",
      "  font-weight: ", weight, ";\n",
      "  font-display: swap;\n",
      "  src: url(\"./", url(file), "\");\n",
      "}"
    )
  }

  # The faces of each theme's fonts come before its rules, the frontend's
  # first, so that the app's face of a font wins over the frontend's.
  expect_match(
    head,
    paste0(
      "<style>",
      face("Ui Sans", "normal", ui_font), "\n\n",
      face("Brand Sans", "100 900", app_font), "\n\n",
      format(theme),
      "</style>"
    ),
    fixed = TRUE
  )

  # The page names each file, so that the browser fetches it as the page
  # loads, in the mode in which it fetches a font.
  for (file in c(ui_font, app_font)) {
    expect_match(
      head,
      paste0(
        "<link rel=\"preload\" href=\"./", url(file),
        "\" as=\"font\" crossorigin/>"
      ),
      fixed = TRUE
    )
  }

  # A block that serve() serves alone serves the fonts of the app's theme.
  head <- served_head(
    serve(new_head_block(), data = list(data = datasets::BOD), theme = theme)
  )

  expect_match(
    head,
    paste0(
      "<style>", face("Brand Sans", "100 900", app_font), "\n\n",
      format(theme), "</style>"
    ),
    fixed = TRUE
  )
  expect_no_match(head, "ui-sans", fixed = TRUE)
})

test_that("serve() refuses a font of a theme that it cannot serve", {

  file <- withr::local_tempfile(fileext = ".woff2")
  writeBin(as.raw(1:8), file)

  fonts <- function(...) {
    blockr.ui::new_blockr_theme(fonts = list(list(...)))
  }

  plugins <- subset(available_plugins(), package == "blockr.core")

  # A font gives its family and its file, and the weight and the style of its
  # face, each as a string.
  for (theme in list(fonts(file = file), fonts(family = "Brand", weight = 400,
                                               file = file))) {
    expect_error(
      serve(served_board(), plugins = plugins, theme = theme),
      paste0(
        "The app's theme gives a font, font 1, that lacks the family, the ",
        "path of its file, the weight or the style of its face as a string."
      ),
      fixed = TRUE,
      class = "theme_font_invalid"
    )
  }

  # R writes the family in quotes, and the weight and the style as they are,
  # so it refuses what would end the string, the rule or the element.
  for (theme in list(fonts(family = "Brand\" Sans", file = file),
                     fonts(family = "Brand", style = "normal}", file = file),
                     fonts(family = "Brand", weight = "</style>",
                           file = file))) {
    expect_error(
      serve(served_board(), plugins = plugins, theme = theme),
      "a family, a weight or a style that holds `\"`, `}` or `<`",
      fixed = TRUE,
      class = "theme_font_invalid"
    )
  }

  # The function `system.file()` gives "" for a file that a package lacks.
  expect_error(
    serve(
      new_head_block(),
      data = list(data = datasets::BOD),
      theme = fonts(family = "Brand", file = "")
    ),
    "The app's theme gives the font Brand the file \"\", which does not exist.",
    fixed = TRUE,
    class = "theme_font_invalid"
  )

  # The errors for a font of the frontend's theme name the frontend.
  missing <- file.path(dirname(file), "missing.woff2")
  local_sheet_frontend(fonts(family = "Ui Sans", file = missing))

  expect_error(
    serve(local_board_path()),
    paste0(
      "The theme of the frontend sheet_plugin of blockr.test gives the font ",
      "Ui Sans the file \"", missing, "\", which does not exist."
    ),
    fixed = TRUE,
    class = "theme_font_invalid"
  )
})

test_that("the page imports the modules of plugins, options and blocks", {

  plugins <- app_plugins(subset(available_plugins(), package == "blockr.core"))
  board <- served_board()
  registry <- app_block_registry()

  modules <- page_modules(encode_message(blockr_ser(board)), registry, plugins)

  expect_setequal(
    chr_xtr(modules, "path"),
    c(
      chr_xtr(lst_xtr(plugins, "module"), "path"),
      chr_xtr(lst_xtr(flat_by_package(app_options()), "module"), "path"),
      "js/board-action-menu.js",
      "js/dataset-block.js",
      "js/head-block.js",
      "js/basic-table.js"
    )
  )
  # The dataset block and the head block share their renderer.
  expect_length(modules, length(unique(chr_xtr(modules, "path"))))
})

test_that("the page imports the module that board_action_menu names", {

  board <- encode_message(blockr_ser(served_board()))
  registry <- app_block_registry()
  paths <- function() chr_xtr(page_modules(board, registry), "path")

  # Core's own menu, unless the app names another module
  expect_true("js/board-action-menu.js" %in% paths())

  controls <- list(package = "blockr.core", id = "controls")

  withr::local_options(blockr.board_action_menu = controls)
  expect_true("js/blockr-core-controls.js" %in% paths())
  expect_false("js/board-action-menu.js" %in% paths())

  # An environment variable names the module by the JSON of its package and
  # its id
  json <- '{"package": "blockr.core", "id": "controls"}'

  withr::with_options(
    list(blockr.board_action_menu = NULL),
    withr::with_envvar(
      c(BLOCKR_BOARD_ACTION_MENU = json),
      expect_true("js/blockr-core-controls.js" %in% paths())
    )
  )

  # The client says why it opens no board where no package offers the module,
  # or where the option names no package and id, as one id alone does
  withr::local_options(
    blockr.board_action_menu = list(package = "mykit", id = "menu")
  )
  expect_false("js/board-action-menu.js" %in% paths())

  for (bad in list(3, "controls", list(id = "controls"))) {
    withr::local_options(blockr.board_action_menu = bad)
    expect_false("js/board-action-menu.js" %in% paths())
    expect_false("js/blockr-core-controls.js" %in% paths())
  }

  # Set twice, as an R option and as an environment variable
  withr::local_options(blockr.board_action_menu = controls)
  withr::local_envvar(
    BLOCKR_BOARD_ACTION_MENU = '{"package": "mykit", "id": "menu"}'
  )
  expect_false("js/blockr-core-controls.js" %in% paths())
})

test_that("a block that serve() serves alone imports no menu module", {

  board <- encode_message(blockr_ser(served_board()))
  registry <- app_block_registry()
  menu <- menu_module()

  # The block shows no menu of board actions, so the page imports no module
  # that draws them
  paths <- chr_xtr(page_modules(board, registry, alone = TRUE), "path")
  expect_false(menu[["path"]] %in% paths)
  all <- chr_xtr(page_modules(board, registry), "path")
  expect_true(menu[["path"]] %in% all)
})

test_that("an app holds the output families that serve() read", {

  local_family_package()

  any_output <- new_output_family(
    function(result, ...) text_output(result, ...),
    "any_output",
    families = TRUE
  )

  dir <- withr::local_tempdir()
  writeLines("export const api = 1;", file.path(dir, "any-block.js"))

  cls <- test_block_class(
    "any_block",
    expr = function() quote(month.name),
    ui = js_module(file.path(dir, "any-block.js"), package = NULL),
    output = any_output
  )

  local_block_class(cls)

  board <- new_board(c(a = block_constructor(cls)()), id = "open_board")
  app <- serve(board)

  # Its sessions read no listing, whatever the packages list by then
  local_mocked_bindings(app_families = function(...) stop("A listing read"))

  reply <- served_replies(app, hello_message())[[1L]]

  expect_identical(
    ref_labels(reply_entry(reply$block_registry, "any_block")$renderers),
    c("table_output of blockr.core", "text_output of blockr.core",
      "plot_output of blockr.core", "probe_output of famprobe")
  )

  # The page imports the renderers of the families that it is given
  modules <- page_modules(
    encode_message(blockr_ser(board)),
    served_registry(app),
    families = list(text_output = text_output)
  )

  expect_true("js/basic-text.js" %in% chr_xtr(modules, "path"))
  expect_false("js/basic-table.js" %in% chr_xtr(modules, "path"))
})

test_that("serve() stops on a board option that no available package lists", {

  # Board options of blockr.test, which lists none of them
  new_nowhere_option <- option_ctor("nowhere")
  new_elsewhere_option <- option_ctor("elsewhere")

  dir <- withr::local_tempdir()
  writeLines("export const api = 1;", file.path(dir, "needy-block.js"))
  writeLines("export default {};", file.path(dir, "inner-output.js"))

  inner_output <- new_output_family(
    function(result, ...) text_output(result, ...),
    "inner_output",
    options = list(new_nowhere_option, new_elsewhere_option),
    renderer = new_renderer(
      "inner_output",
      js_module(file.path(dir, "inner-output.js"), package = NULL)
    )
  )

  outer_output <- new_output_family(
    function(result, ...) inner_output(result, ...),
    "outer_output",
    families = list(inner_output)
  )

  # The class's UI module, its request and the family that its family hands
  # its results to each read one
  cls <- test_block_class(
    "needy_block",
    expr = function() quote(month.name),
    ui = js_module(file.path(dir, "needy-block.js"), package = NULL),
    options = new_nowhere_option,
    requests = list(
      files = new_block_request(
        function(dir) dir,
        options = list(dir = new_elsewhere_option)
      )
    ),
    output = outer_output
  )

  board <- new_board(c(a = block_constructor(cls)()))

  msg <- paste(
    "The UI module of block class needy_block reads the board option",
    "nowhere of blockr.test, which no available package lists.",
    "The request files of block class needy_block reads the board option",
    "elsewhere of blockr.test, which no available package lists.",
    "Output family inner_output reads the board options nowhere of",
    "blockr.test and elsewhere of blockr.test, which no available package",
    "lists."
  )

  # The script registers the class, which then joins every app that it
  # serves, so it registers it only for these apps
  local({
    local_block_class(cls)

    expect_error(
      serve(board),
      msg,
      fixed = TRUE,
      class = "board_options_unknown"
    )

    # So does a block that serve() serves alone
    expect_error(
      serve(block_constructor(cls)()),
      msg,
      fixed = TRUE,
      class = "board_options_unknown"
    )
  })

  # Every class whose family is open reaches the families that the packages
  # list, and the error names such a family once
  any_output <- new_output_family(
    function(result, ...) text_output(result, ...),
    "any_output",
    families = TRUE
  )

  open_class <- function(id) {
    test_block_class(
      id,
      expr = function() quote(month.name),
      ui = js_module(file.path(dir, "needy-block.js"), package = NULL),
      output = any_output
    )
  }

  listed <- app_families

  local_mocked_bindings(
    app_families = function(...) c(listed(), list(inner_output = inner_output))
  )

  open <- new_board(
    c(
      a = block_constructor(open_class("any_block"))(),
      b = block_constructor(open_class("other_block"))()
    )
  )

  open_classes <- lapply(as.list(board_blocks(open)), block_class)

  cnd <- local({
    for (x in open_classes) local_block_class(x)
    expect_error(serve(open), class = "board_options_unknown")
  })

  expect_identical(
    conditionMessage(cnd),
    paste(
      "Output family inner_output reads the board options nowhere of",
      "blockr.test and elsewhere of blockr.test, which no available package",
      "lists."
    )
  )

  # The app serves once a package lists them
  local_listing(
    "blockr.test",
    list(
      options = list(
        nowhere = list(module = "js/nowhere.js"),
        elsewhere = list(module = "js/elsewhere.js")
      )
    )
  )

  local({
    local_block_class(cls)
    expect_s3_class(serve(board), "shiny.appobj")
  })

  local({
    for (x in open_classes) local_block_class(x)
    expect_s3_class(serve(open), "shiny.appobj")
  })
})

test_that("a plugin's board option that no package lists stops the app", {

  local_plugin_classes(Needy = plugin_ctor(function() NULL, "needy_plugin"))
  local_versions(blockr.test = "0.1.0")

  testthat::local_mocked_s3_method(
    "plugin_options",
    "needy_plugin",
    function(x, ...) option_ctor("nowhere")
  )

  expect_error(
    serve(served_board()),
    paste(
      "The plugin of class needy_plugin of blockr.test reads the board option",
      "nowhere of blockr.test, which no available package lists."
    ),
    fixed = TRUE,
    class = "board_options_unknown"
  )

  # An app that runs no such plugin serves
  rows <- subset(available_plugins(), id != "needy_plugin")
  expect_s3_class(serve(served_board(), plugins = rows), "shiny.appobj")
})

test_that("serve() warns of a key of `renderers` that names no family", {

  dir <- withr::local_tempdir()
  writeLines("export const api = 1;", file.path(dir, "own-block.js"))
  writeLines("export default {};", file.path(dir, "own-output.js"))
  writeLines("export default {};", file.path(dir, "slider.js"))

  slider <- new_renderer(
    "slider",
    js_module(file.path(dir, "slider.js"), package = NULL)
  )

  # A typo and the ID of a board option name no output family
  withr::local_options(
    blockr.renderers = list(tabel_output = slider, n_rows = slider)
  )

  expect_warning(
    app <- serve(new_board()),
    paste(
      "R ignores the keys tabel_output and n_rows of the blockr option",
      "`renderers`, since they name no output family of the app that gives",
      "a renderer."
    ),
    fixed = TRUE,
    class = "renderers_blockr_option_ignored"
  )

  # The app serves, and draws with the renderers that it would draw with
  # anyway
  expect_s3_class(app, "shiny.appobj")
  expect_identical(
    renderer_id(family_renderers(table_output)[["table_output"]]),
    list(package = "blockr.core", id = "table_output")
  )

  # A family that a block class of the app reaches counts, though no package
  # lists it, but not a family that gives no renderer
  own_output <- new_output_family(
    function(result, ...) {
      new_block_output(list(text = format(result)), "own_output")
    },
    "own_output",
    renderer = new_renderer(
      "own_output",
      js_module(file.path(dir, "own-output.js"), package = NULL)
    )
  )

  outer_output <- new_output_family(
    function(result, ...) own_output(result, ...),
    "outer_output",
    families = list(own_output)
  )

  cls <- test_block_class(
    "own_block",
    expr = function() quote(month.name),
    ui = js_module(file.path(dir, "own-block.js"), package = NULL),
    output = outer_output
  )

  board <- new_board(c(a = block_constructor(cls)()))

  withr::local_options(
    blockr.renderers = list(
      own_output = slider,
      plot_output = slider,
      outer_output = slider
    )
  )

  # The script registers the class, which then joins every app that it
  # serves, so it registers it only for these apps
  local({
    local_block_class(cls)

    expect_warning(
      serve(board),
      paste(
        "R ignores the key outer_output of the blockr option `renderers`,",
        "since it names no output family of the app that gives a renderer."
      ),
      fixed = TRUE,
      class = "renderers_blockr_option_ignored"
    )

    # An app serves without a warning where each key names such a family
    withr::local_options(
      blockr.renderers = list(own_output = slider, plot_output = slider)
    )

    expect_no_warning(serve(board))
  })

  # A block that serve() serves alone reaches its own class's families, beside
  # those that the available packages list, as plot_output
  expect_warning(
    serve(new_dataset_block()),
    paste(
      "R ignores the keys own_output and outer_output of the blockr option",
      "`renderers`, since they name no output family of the app that gives",
      "a renderer."
    ),
    fixed = TRUE,
    class = "renderers_blockr_option_ignored"
  )
})

test_that("the page names the files that it imports, which R serves at once", {

  # A module of its own content, which R serves nowhere yet.
  dir <- withr::local_tempdir()
  file <- file.path(dir, "my-block.js")
  writeLines(paste0("export const dir = ", deparse(dir), ";"), file)
  writeLines(".my-block {}", file.path(dir, "my-block.css"))

  module <- js_module(file, package = NULL)
  missing <- js_module("js/missing-block.js", package = "blockr.core")

  copy <- file.path(
    served_dir(), "blockr-modules", file_hash(file), "my-block.js"
  )
  expect_false(file.exists(copy))

  page <- htmltools::renderTags(serve_page(modules = list(module, missing)))

  # R serves the module as the page names it, before any reply to `hello`.
  expect_true(file.exists(copy))

  # The start of the tag that preloads the URL given, up to where the URL ends.
  tag_start <- function(url, rel = "modulepreload") {
    paste0("<link rel=\"", rel, "\" href=\"./", url)
  }

  served <- served_module(module)

  expect_match(
    page$head,
    tag_start("blockr.core/js/blockr-core.js?v="),
    fixed = TRUE
  )
  expect_match(
    page$head,
    tag_start(paste0(served[["module"]], "\"")),
    fixed = TRUE
  )
  expect_match(
    page$head,
    tag_start(paste0(served[["css"]], "\" as=\"style\""), "preload"),
    fixed = TRUE
  )

  # A module whose file R cannot find gets no tag.
  expect_no_match(page$head, "missing-block", fixed = TRUE)
})

test_that("a page whose modules lack a stylesheet does not preload itself", {

  # A module of its own content, with no stylesheet beside it.
  dir <- withr::local_tempdir()
  file <- file.path(dir, "my-block.js")
  writeLines(paste0("export const dir = ", deparse(dir), ";"), file)

  module <- js_module(file, package = NULL)
  page <- htmltools::renderTags(serve_page(modules = list(module)))

  expect_match(
    page$head,
    paste0("<link rel=\"modulepreload\" href=\"./", served_url(module), "\""),
    fixed = TRUE
  )

  # The page does not preload itself, at `./`.
  # The browser would fetch it a second time, as a stylesheet.
  expect_no_match(page$head, "href=\"./\"", fixed = TRUE)
})

test_that("the page names what the runtime and the modules import up front", {

  # A package whose module imports its vendor file and core's controls, and
  # whose stylesheet imports a stylesheet of its vendor file, as its build
  # lists them in the preload.json beside them.
  dir <- withr::local_tempdir()
  js <- file.path(dir, "js")
  dir.create(js)
  writeLines("export const fake = 1;", file.path(js, "fake.js"))
  writeLines(".fake {}", file.path(js, "fake.css"))
  writeLines("export const vendor = 1;", file.path(js, "vendor-1a2b3c4d.js"))
  writeLines(".vendor {}", file.path(js, "vendor-5e6f7a8b.css"))
  writeLines(
    paste0(
      "{\"fake.js\": [\"./vendor-1a2b3c4d.js\", \"@blockr/core/controls\"], ",
      "\"fake.css\": [\"./vendor-5e6f7a8b.css\"]}"
    ),
    file.path(js, "preload.json")
  )

  real <- pkg_file
  local_mocked_bindings(
    pkg_file = function(..., pkg = parent.frame()) {
      if (!identical(pkg, "blockr.fake")) {
        return(real(..., pkg = pkg))
      }
      path <- file.path(dir, ...)
      if (file.exists(path)) path else ""
    }
  )

  module <- js_module("js/fake.js", package = "blockr.fake")
  page <- htmltools::renderTags(serve_page(modules = list(module)))

  # The start of the tag that preloads the URL given, up to where the URL ends.
  tag_start <- function(url, rel = "modulepreload") {
    paste0("<link rel=\"", rel, "\" href=\"./", url)
  }

  # An import by name comes at the URL that the import map gives it.
  map <- sub(".*<script type=\"importmap\">(.*)</script>.*", "\\1",
             page$dependencies[[1L]]$head)
  imports <- yyjsonr::read_json_str(map)[["imports"]]
  by_name <- function(name) {
    tag_start(paste0(sub("^[.]/", "", imports[[name]]), "\""))
  }

  # The runtime imports OpenTelemetry's API and core's vendor file up front,
  # as core's build lists them in the preload.json beside the runtime.
  # These keep their priority, since the page needs them before Shiny
  # connects.
  runtime <- yyjsonr::read_json_file(
    real("js", "preload.json", pkg = "blockr.core")
  )[["blockr-core.js"]]
  vendor <- sub("^[.]/", "", grep("^[.]/vendor-", runtime, value = TRUE))

  expect_length(vendor, 1L)
  expect_match(
    page$head,
    paste0(by_name("@opentelemetry/api"), "/>"),
    fixed = TRUE
  )
  expect_match(
    page$head,
    tag_start(paste0("blockr.core/js/", vendor, "\"/>")),
    fixed = TRUE
  )

  # The package's module imports the controls and its vendor file.
  # They come at a low priority, since the page needs them only once R has
  # answered.
  # The controls import React, blockr.ui's components and core's binding,
  # which come at a low priority too, since the runtime imports none of them.
  # So do the files that React's entry point imports, as blockr.ui's build
  # lists them in the preload.json beside it.
  # They come without a hash.
  # The test finds them as core does.
  # So the test does not depend on the names or the number of the files that
  # blockr.ui's build writes for React.
  # The runtime loads each UI that it draws as it first draws it, so no file
  # on the page imports core's React SDK up front.
  ui_js <- system.file("js", package = "blockr.ui")
  entry <- yyjsonr::read_json_file(
    file.path(ui_js, "import-map.json")
  )[["imports"]][["react"]]
  listed <- yyjsonr::read_json_file(file.path(ui_js, "preload.json"))[[entry]]
  react <- sub("^[.]/", "", grep("^[.]/", unlist(listed), value = TRUE))

  low <- " fetchpriority=\"low\"/>"
  for (name in c("@blockr/core/controls", "react", "@blockr/ui",
                 "@blockr/core/binding")) {
    expect_match(page$head, paste0(by_name(name), low), fixed = TRUE)
  }
  for (file in react) {
    expect_match(
      page$head,
      tag_start(paste0("blockr.ui/js/", file, "\"", low)),
      fixed = TRUE
    )
  }
  expect_no_match(page$head, by_name("@blockr/core/react"), fixed = TRUE)
  expect_match(page$head, tag_start("blockr.fake/js/fake.js?v="), fixed = TRUE)
  expect_match(
    page$head,
    tag_start(paste0("blockr.fake/js/vendor-1a2b3c4d.js\"", low)),
    fixed = TRUE
  )

  # Its stylesheet imports its vendor file's stylesheet.
  expect_match(
    page$head,
    tag_start("blockr.fake/js/fake.css?v=", "preload"),
    fixed = TRUE
  )
  expect_match(
    page$head,
    tag_start("blockr.fake/js/vendor-5e6f7a8b.css\" as=\"style\"", "preload"),
    fixed = TRUE
  )

  # The runtime loads the OpenTelemetry module only as it imports it.
  expect_no_match(page$head, "blockr-core-otel.js", fixed = TRUE)
})

test_that("in Shiny's test mode, the page puts out blockrTest", {

  # Outside test mode, the page loads nothing for end-to-end tests.
  page <- htmltools::renderTags(serve_page())$html

  expect_no_match(page, "blockrTest", fixed = TRUE)

  old <- shiny::getShinyOption("testmode")
  shiny::shinyOptions(testmode = TRUE)
  withr::defer(shiny::shinyOptions(testmode = old))

  page <- htmltools::renderTags(serve_page())$html

  expect_match(
    page,
    "import { blockrTest } from \"./blockr.core/js/blockr-test.js?v=",
    fixed = TRUE
  )
  expect_match(
    page,
    paste0(
      "const started = startPage({ el: ",
      "document.getElementById(\"blockr-page\") });\n",
      "window.blockrTest = blockrTest(() => started.core());\n"
    ),
    fixed = TRUE
  )
  expect_match(
    htmltools::renderTags(serve_page(alone = TRUE))$html,
    "\"blockr-page\"), alone: true });\nwindow.blockrTest = ",
    fixed = TRUE
  )
})

test_that("the app exports the latest result of each block for e2e tests", {

  # The recipe of the sample board's dataset block a with the dataset given.
  dataset_recipe <- function(dataset) {
    utils::modifyList(sample_recipe("a"), list(state = list(dataset = dataset)))
  }

  app <- serve(served_board())

  exports <- served_exports(
    app,
    hello_message(),
    list(
      evaluate_request("2", "a", 1L, sample_recipe("a")),
      evaluate_request("3", "a", 2L, dataset_recipe("mtcars")),
      evaluate_request(
        "4",
        "b",
        1L,
        sample_recipe("b", list(recipe_input("a", 2L, "data")))
      )
    )
  )

  # The result of the latest evaluation of a, its second.
  expect_identical(
    exports$result,
    list(a = datasets::mtcars, b = utils::head(datasets::mtcars))
  )

  # R holds no result of a block whose latest evaluation failed, so the
  # export leaves the block out.
  withr::local_options(
    blockr.logger = "condition",
    blockr.log_level = "error",
    width = 500L
  )
  local_reset_logging()

  expect_warning(
    exports <- served_exports(
      app,
      hello_message(),
      list(
        evaluate_request("2", "a", 1L, sample_recipe("a")),
        evaluate_request("3", "a", 2L, dataset_recipe("no_such_dataset"))
      )
    ),
    "Block a at revision 2: 'no_such_dataset' is not an exported object"
  )

  expect_named(exports$result, character())
})

test_that("the app of a block served alone exports the block's result", {

  app <- serve(new_head_block(), data = list(data = datasets::mtcars))
  block <- names(served_replies(app, hello_message())[[1L]]$board$board$blocks)

  # Before R holds a result of the block, there is none to export.
  expect_null(served_exports(app, hello_message())$result)

  exports <- served_exports(
    app,
    hello_message(),
    list(
      evaluate_request(
        "2",
        block,
        1L,
        sample_recipe("b", list(list(input = "data")))
      )
    )
  )

  expect_identical(exports$result, utils::head(datasets::mtcars))
})
