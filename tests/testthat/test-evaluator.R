test_that("R answers the handshake as the fixture hello-declared has it", {

  dir <- withr::local_tempdir()
  write_declared_files(dir)

  local_empty_declarations()
  local_declared_package(dir)
  register_script_blocks(dir)
  local_fixture_renderer_urls()

  module <- function(path) js_module(path, package = "blockr.test")

  withr::local_options(
    blockr.renderers = list(
      table_output = new_renderer("table", module("js/table.js"))
    )
  )

  # The script passes `serve()` a title, which blockr.test's frontend takes
  plugins <- app_plugins(available_plugins())

  session <- local_evaluator(
    proto_declared_board(),
    plugins = plugins,
    frontend = frontend_reply(title = "Trials", plugins = plugins),
    hello = FALSE
  )

  expect_fixture_replies(session, "hello-declared")
})

test_that("R sends the JSON board that serve() was given as it is", {

  file <- structure("{\"format\":1,\"board\":{}}", class = "json")
  session <- local_evaluator(board = file, hello = FALSE)

  session$receive(hello_message())
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$board, file)
  expect_false("file" %in% names(reply))
  expect_null(reply$bound)
  expect_identical(reply$lock, list(board = FALSE, load = FALSE))
})

test_that("R names the inputs it binds itself for a block served alone", {

  session <- local_evaluator(data = list(data = datasets::iris), hello = FALSE)

  session$receive(hello_message())
  session$run()

  expect_identical(last_reply(session)$bound, I("data"))

  session$sent <- list()

  session$receive(
    list(
      evaluate_request(
        "2",
        "b",
        1L,
        list(
          registry_id = pkg_id("blockr.core", "head_block"),
          state = list(n = 6L, direction = "head"),
          inputs = list(list(input = "data"))
        )
      ),
      list(
        id = "3",
        kind = "request",
        type = "block_class",
        registry_id = pkg_id("blockr.core", "head_block"),
        block = "b",
        name = "n_max",
        args = obj(),
        reads = list(list(input = "data"))
      )
    )
  )

  session$run()

  expect_identical(session$sent[[1L]][[1L]]$summary, "<data.frame> [6 × 5]")
  expect_identical(unclass(session$sent[[2L]][[1L]]$value), "[150]")
})

test_that("an evaluator sends one opening board and binds named data", {

  expect_error(new_evaluator(), class = "evaluator_board_invalid")
  expect_error(new_evaluator(NULL), class = "evaluator_board_invalid")

  expect_error(
    new_evaluator(board = obj(), data = list(datasets::iris)),
    class = "evaluator_data_invalid"
  )
})

test_that("R names the capabilities cancel and progress, not interrupt", {

  session <- local_evaluator(hello = FALSE)

  session$receive(hello_message(capabilities = list()))
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$capabilities, I(c("cancel", "progress")))
  expect_identical(reply$protocol, protocol_version())
})

test_that("R ignores every message before the session's hello", {

  session <- local_evaluator(hello = FALSE)

  session$receive(
    list(
      evaluate_request("11", "a", 2L, sample_recipe("a")),
      list(kind = "forget", blocks = "a"),
      list(id = "12", kind = "nonsense")
    )
  )

  session$run()

  expect_length(session$sent, 0L)

  # A hello without id is one that R cannot answer, which starts nothing.
  session$receive(list(list(kind = "hello", protocol = "1.0",
                            capabilities = list())))
  session$run()

  session$receive(list(evaluate_request("13", "a", 2L, sample_recipe("a"))))
  session$run()

  expect_length(session$sent, 0L)
})

test_that("a later hello starts the session afresh, forgetting every block", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  session$receive(
    list(
      evaluate_request(
        "12", "b", 3L, sample_recipe("b", list(recipe_input("a", 2L, "data")))
      )
    )
  )

  session$receive(hello_message("13"))
  session$run()

  expect_length(session$sent, 2L)
  expect_identical(
    session$sent[[1L]],
    list(list(id = "12", status = "cancelled"))
  )
  expect_identical(session$sent[[2L]][[1L]]$id, "13")
  expect_identical(session$sent[[2L]][[1L]]$status, "ok")

  session$sent <- list()

  session$receive(list(output_request("14", "a", 2L)))
  session$run()

  expect_identical(
    last_reply(session),
    list(id = "14", status = "missing",
         missing = list(list(block = "a", revision = 2L)))
  )
})

test_that("R evaluates a block from its recipe, as the fixture has it", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "evaluate")
})

test_that("R reports the conditions an evaluation raises with their phases", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  expect_fixture_replies(session, "evaluate-warning")

  # The fixture holds the class simpleError for the column that is not found,
  # as R 4.6 and earlier give it.
  # R-devel gives that error the class objectNotFoundError.
  not_found <- tryCatch(
    eval(quote(Sepal.Widht > 4), datasets::iris),
    error = identity
  )

  expect_fixture_replies(
    session,
    "evaluate-error",
    r = function(x) {
      x[[1L]][[1L]][["conditions"]][[1L]][["class"]] <- class(not_found)
      x
    }
  )
})

test_that("R binds a variadic block's inputs in link order", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(session, "d", 6L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "evaluate-variadic")
})

test_that("R replies invalid where the state cannot run", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "evaluate-invalid")

  # Why the block is invalid is no condition, so R logs nothing at info.
  expect_identical(session$logged, list())
})

test_that("R logs why a block is invalid or waiting at debug", {

  local_write_block()

  session <- local_evaluator()

  withr::local_options(blockr.log_level = "debug")
  reset_logging()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )

  # The waiting block reads c, whose result R drops once c is invalid.
  expect_fixture_replies(session, "evaluate-waiting")
  expect_fixture_replies(session, "evaluate-invalid")

  reasons <- Filter(
    function(line) grepl(" is (invalid|waiting): ", line[["message"]]),
    session$logged
  )

  expect_identical(chr_xtr(reasons, "level"), c("debug", "debug"))
  expect_identical(
    chr_xtr(reasons, "message"),
    c(
      "Block w at revision 12 is waiting: Save to write the file.",
      "Block c at revision 9 is invalid: Choose at least one column to join by."
    )
  )
  expect_identical(
    reasons[[1L]][["attributes"]],
    list(blockr.block.id = "w", blockr.block.revision = 12L)
  )
})

test_that("R passes the parameters of a one-time evaluation to block_eval()", {

  local_write_block()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )

  expect_fixture_replies(session, "evaluate-params")

  req <- decode_message(protocol_fixture("evaluate-params"))$client
  req[[1L]]$params <- NULL
  req[[1L]]$id <- "31"

  session$receive(req)
  session$run()

  expect_identical(last_reply(session)$status, "waiting")
})

test_that("R replies waiting where a block runs only once asked", {

  local_write_block()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )

  expect_fixture_replies(session, "evaluate-waiting")
  expect_identical(session$logged, list())
})

test_that("R replies missing to a revision it does not hold", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 5L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "evaluate-missing")
})

test_that("R runs several requests in one message in the order they arrive", {

  local_fixture_renderer_urls()

  session <- local_evaluator()

  expect_fixture_replies(session, "several-requests")
})

test_that("an evaluation that fails leaves R no result of its block", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "d", 6L, list(recipe_input("a", 2L, "data")))

  failing <- sample_recipe("d", list(recipe_input("a", 2L, "data")))
  failing$state$subset <- "Sepal.Widht > 4"

  session$receive(
    list(
      evaluate_request("20", "d", 8L, failing),
      output_request("21", "d", 6L)
    )
  )

  session$run()

  expect_identical(session$sent[[1L]][[1L]]$status, "error")
  expect_identical(session$sent[[2L]][[1L]]$status, "missing")
})

test_that("a summary that is no string replies ok, and R keeps the result", {

  cls <- test_block_class(
    "odd_block",
    expr = function() quote(structure(1, class = "odd_result")),
    ui = js_module("odd-block.js", package = NULL)
  )

  local_block_class(cls)

  testthat::local_mocked_s3_method(
    "result_summary",
    "odd_result",
    function(result) c("a", "b")
  )

  session <- local_evaluator()

  session$receive(
    list(
      evaluate_request(
        "2", "k", 1L,
        list(
          registry_id = pkg_id(NULL, "odd_block"),
          state = obj(),
          inputs = list()
        )
      ),
      output_request("3", "k", 1L)
    )
  )

  session$run()

  reply <- session$sent[[1L]][[1L]]

  expect_identical(reply$status, "ok")
  expect_null(reply$summary)
  expect_true("summary" %in% names(reply))
  expect_identical(reply$conditions[[1L]]$phase, "result_summary")
  expect_identical(condition_class(reply), "result_summary_invalid")

  expect_identical(session$sent[[2L]][[1L]]$status, "ok")
})

test_that("R replies error where it cannot evaluate a recipe", {

  session <- local_evaluator()

  session$receive(
    list(
      evaluate_request(
        "2", "z", 1L,
        list(
          registry_id = pkg_id("nopkg", "no_block"),
          state = obj(),
          inputs = list()
        )
      )
    )
  )

  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(reply$block, "z")
  expect_identical(reply$revision, 1L)
  expect_null(reply$summary)
  expect_true("summary" %in% names(reply))
  expect_identical(reply$stdout, "")
  expect_null(reply$conditions[[1L]]$phase)
  expect_identical(
    condition_class(reply),
    "registry_id_unknown"
  )
})

test_that("R sends every condition and all output of an evaluation", {

  session <- local_evaluator()

  loud <- list(
    registry_id = pkg_id("blockr.core", "static_block"),
    state = list(
      expression = paste(
        "{ cat('out\\n'); cat('err\\n', file = stderr());",
        "for (i in 1:7) warning('w', i); message('m'); 1 }"
      )
    ),
    inputs = list()
  )

  sinks <- sink.number()
  messages <- sink.number(type = "message")

  session$receive(list(evaluate_request("2", "s", 1L, loud)))
  session$run()

  expect_identical(sink.number(), sinks)
  expect_identical(sink.number(type = "message"), messages)

  reply <- last_reply(session)

  expect_identical(reply$status, "ok")
  expect_identical(reply$stdout, "out")
  expect_identical(reply$stderr, "err")

  severity <- chr_xtr(reply$conditions, "severity")

  expect_identical(sum(severity == "warning"), 7L)
  expect_identical(sum(severity == "message"), 1L)
  expect_false("omitted" %in% names(reply))
  expect_identical(reply$conditions[[1L]]$message, "w1")

  expect_identical(utf8_text("\xff"), "?")
})

test_that("R logs every condition that it sends, naming what it concerns", {

  cls <- test_block_class(
    "list_block",
    expr = function() quote(list(1, 2)),
    ui = js_module("list-block.js", package = NULL),
    output = table_output
  )

  local_block_class(cls)

  session <- local_evaluator()

  hold_result(
    session, "k", 14L,
    recipe = list(
      registry_id = pkg_id(NULL, "list_block"),
      state = obj(),
      inputs = list()
    )
  )

  noisy <- list(
    registry_id = pkg_id("blockr.core", "static_block"),
    state = list(expression = "{ message('m'); warning('w'); stop('e') }"),
    inputs = list()
  )

  session$receive(
    list(
      evaluate_request("2", "s", 1L, noisy),
      list(id = "3", kind = "nonsense"),
      list(
        id = "4",
        kind = "request",
        type = "plugin",
        plugin = pkg_id("blockr.notes", "notes_plugin"),
        name = "x",
        args = obj(),
        reads = list()
      ),
      output_request("5", "k", 14L)
    )
  )

  session$run()

  logged <- session$logged

  expect_identical(
    chr_xtr(logged, "level"),
    c("error", "info", "warn", "error", "error", "error")
  )

  messages <- chr_xtr(logged, "message")

  expect_identical(
    messages[1:4],
    c(
      "Request 3: R reads no request of kind \"nonsense\".",
      "Block s at revision 1: m",
      "Block s at revision 1: w",
      "Block s at revision 1: e"
    )
  )

  expect_identical(
    messages[[5L]],
    paste(
      "Request x of plugin class notes_plugin of blockr.notes:",
      "The app runs no plugin of class notes_plugin of blockr.notes, so R has",
      "no request x of it."
    )
  )

  expect_match(messages[[6L]], "^Block k at revision 14: .*table_output")

  expect_identical(
    lst_xtr(logged, "attributes"),
    c(
      list(list()),
      rep(
        list(list(blockr.block.id = "s", blockr.block.revision = 1L)),
        3L
      ),
      list(list()),
      list(list(blockr.block.id = "k", blockr.block.revision = 14L))
    )
  )
})

test_that("R makes a block's output, as the fixtures of outputs have it", {

  local_fixture_renderer_urls()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )
  hold_result(session, "f", 5L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "output")
  expect_fixture_replies(session, "output-plot")
})

test_that("an output that fails replies error with the phase output", {

  cls <- test_block_class(
    "list_block",
    expr = function() quote(list(1, 2)),
    ui = js_module("list-block.js", package = NULL),
    output = table_output
  )

  local_block_class(cls)

  session <- local_evaluator()

  hold_result(
    session, "k", 14L,
    recipe = list(
      registry_id = pkg_id(NULL, "list_block"),
      state = obj(),
      inputs = list()
    )
  )

  expect_fixture_replies(session, "output-error")
})

test_that("an output that warns replies ok with the warning, which R logs", {

  # A coercion that wraps the table family's joins that family
  cls <- test_block_class(
    "count_block",
    expr = function() quote(data.frame(n = c("3", "n/a"))),
    ui = js_module("count-block.js", package = NULL),
    output = new_output_family(
      function(result, ...) {
        result$n <- as.integer(result$n)
        table_output(result, ...)
      },
      "count_output",
      families = table_output
    )
  )

  local_block_class(cls)
  local_fixture_renderer_urls()

  session <- local_evaluator()

  hold_result(
    session, "n", 3L,
    recipe = list(
      registry_id = pkg_id(NULL, "count_block"),
      state = obj(),
      inputs = list()
    )
  )

  expect_fixture_replies(session, "output-warning")

  expect_identical(chr_xtr(session$logged, "level"), "warn")
  expect_identical(
    chr_xtr(session$logged, "message"),
    "Block n at revision 3: NAs introduced by coercion"
  )
  expect_identical(
    lst_xtr(session$logged, "attributes"),
    list(list(blockr.block.id = "n", blockr.block.revision = 3L))
  )
})

test_that("R draws an open family's outputs by the families the app read", {

  any_output <- new_output_family(
    function(result, ...) {
      if (is.data.frame(result)) {
        return(table_output(result, ...))
      }
      text_output(result, ...)
    },
    "any_output",
    families = TRUE
  )

  for (cls in list(
    test_block_class(
      "table_any_block",
      expr = function() quote(datasets::BOD),
      ui = js_module("any-block.js", package = NULL),
      output = any_output
    ),
    test_block_class(
      "text_any_block",
      expr = function() quote(month.name),
      ui = js_module("any-block.js", package = NULL),
      output = any_output
    )
  )) {
    local_block_class(cls)
  }

  session <- local_evaluator(
    families = list(table_output = table_output),
    hello = FALSE
  )

  # The evaluator reads no listing after it starts, whatever the packages
  # list by then
  local_mocked_bindings(app_families = function(...) stop("A listing read"))

  session$receive(hello_message())
  session$run()

  entry <- reply_entry(last_reply(session)$block_registry, "table_any_block")

  expect_identical(ref_labels(entry$renderers), "table_output of blockr.core")
  expect_identical(
    chr_ply(entry$output_options, pkg_id_label),
    "n_rows of blockr.core"
  )

  hold_result(
    session, "t", 1L,
    recipe = list(registry_id = pkg_id(NULL, "table_any_block"), state = obj(),
                  inputs = list())
  )

  session$receive(
    list(output_request("2", "t", 1L, options = core_options(n_rows = 2L)))
  )
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "ok")
  expect_identical(
    reply$output$renderer[c("package", "id")],
    list(package = "blockr.core", id = "table_output")
  )

  # A text output, which no family that the app read draws, fails
  hold_result(
    session, "x", 1L,
    recipe = list(registry_id = pkg_id(NULL, "text_any_block"), state = obj(),
                  inputs = list())
  )

  session$receive(list(output_request("3", "x", 1L)))
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_match(
    reply$conditions[[1L]]$message,
    "neither it nor a family that the available packages list draws",
    fixed = TRUE
  )
})

test_that("R shows a result as text where its class names no output", {

  session <- local_evaluator()

  hold_result(
    session, "u", 1L,
    recipe = list(
      registry_id = pkg_id("blockr.core", "upload_block"),
      state = list(file_path = "sales.csv"),
      inputs = list()
    )
  )

  session$receive(list(output_request("2", "u", 1L)))
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "ok")
  expect_identical(
    reply$output$renderer[c("package", "id")],
    list(package = "blockr.core", id = "text_output")
  )
  expect_identical(reply$output$text, "[1] \"sales.csv\"")
})

test_that("R answers a block class's request, as the fixtures have it", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  expect_fixture_replies(session, "request")

  withr::local_options(useFancyQuotes = TRUE)
  skip_if_not(l10n_info()[["UTF-8"]])

  expect_fixture_replies(session, "request-error")
})

test_that("a request that succeeds replies ok with what its function raised", {

  cls <- test_block_class(
    "count_block",
    expr = function() quote(data.frame(n = c("3", "n/a"))),
    ui = js_module("count-block.js", package = NULL),
    requests = list(
      counts = function() {
        message("Counting.")
        as.integer(c("3", "n/a"))
      }
    )
  )

  local_block_class(cls)

  session <- local_evaluator()

  session$receive(
    list(
      list(
        id = "2",
        kind = "request",
        type = "block_class",
        registry_id = pkg_id(NULL, "count_block"),
        block = "n",
        name = "counts",
        args = obj(),
        reads = list()
      )
    )
  )

  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "ok")
  expect_identical(
    chr_xtr(reply$conditions, "severity"),
    c("message", "warning")
  )
  expect_identical(chr_xtr(reply$conditions, "phase"), c("request", "request"))
  expect_identical(
    chr_xtr(reply$conditions, "message"),
    c("Counting.", "NAs introduced by coercion")
  )

  expect_identical(chr_xtr(session$logged, "level"), c("info", "warn"))
  expect_identical(
    chr_xtr(session$logged, "message"),
    paste0(
      "Request counts of block class count_block: ",
      c("Counting.", "NAs introduced by coercion")
    )
  )
})

test_that("an action receives the request's body in file", {

  dir <- withr::local_tempdir()
  withr::local_dir(dir)

  testthat::local_mocked_bindings(
    upload_folder = function() "uploads/3f9a2c"
  )

  session <- local_evaluator()

  expect_fixture_replies(
    session,
    "request-action",
    function(msg) {
      msg[[1L]] <- received_body(
        msg[[1L]],
        charToRaw("a,b\n1,2\n"),
        file.path(dir, "body")
      )
      msg
    }
  )

  expect_identical(
    readLines(file.path(dir, "uploads", "3f9a2c", "sales.csv")),
    c("a,b", "1,2")
  )
})

test_that("R refuses a body for a request that names no argument for one", {

  dir <- withr::local_tempdir()

  cls <- test_block_class(
    "peek_block",
    expr = function() quote(NULL),
    ui = js_module("peek-block.js", package = NULL),
    requests = list(
      peek = new_block_request(
        function(file = NULL) is.null(file),
        action = TRUE
      )
    )
  )

  local_block_class(cls)

  session <- local_evaluator()

  req <- list(
    list(
      id = "2",
      kind = "request",
      type = "block_class",
      registry_id = pkg_id(NULL, "peek_block"),
      block = "p",
      name = "peek",
      args = obj(),
      reads = list(),
      body = list(type = "text/csv", name = "sales.csv")
    )
  )
  req[[1L]] <- received_body(req[[1L]], charToRaw("a,b\n"), file.path(dir, "b"))

  session$receive(req)
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(condition_class(reply), "block_request_args_invalid")
})

test_that("R answers a board option's request by its package and its ID", {

  local_request_types()

  session <- local_evaluator()

  expect_fixture_replies(session, "request-option")
})

test_that("R answers a board option's request with the function it holds", {

  local_installed_package()

  # The evaluator reads the board options of the available packages as it
  # starts, with their requests, which loads optprobe, as serve() does as it
  # builds an app
  session <- local_evaluator()

  # Whatever the process that runs the app has loaded, R answers with the
  # function that the app holds, as here, where the test unloads optprobe
  unloadNamespace("optprobe")

  session$receive(
    list(
      list(id = "2", kind = "request", type = "option",
           option = pkg_id("optprobe", "probe_gap"), name = "ping",
           args = obj())
    )
  )
  session$run()

  reply <- session$sent[[1L]][[1L]]

  expect_identical(reply$status, "ok")
  expect_identical(reply$value, encode_answer("pong"))

  # R loads no package for it
  expect_false(isNamespaceLoaded("optprobe"))
})

test_that("R answers a plugin's request with the function it holds", {

  local_plugin_classes(
    Notes = plugin_ctor(function() NULL, "notes_plugin", "blockr.notes"),
    Code = plugin_ctor(function() NULL, "code_plugin", "blockr.code")
  )
  local_versions(blockr.notes = "0.1.0")

  for (cls in c("notes_plugin", "code_plugin")) {
    testthat::local_mocked_s3_method(
      "plugin_requests",
      cls,
      function(x, ...) list(ping = function() "pong")
    )
  }

  # The app runs the notes plugin, and not the code plugin
  session <- local_evaluator(
    plugins = app_plugins(subset(available_plugins(), id != "code_plugin"))
  )

  ping <- function(id, plugin) {
    list(id = id, kind = "request", type = "plugin", plugin = plugin,
         name = "ping", args = obj(), reads = list())
  }

  # R refuses a request of a plugin class that the app does not run, which an
  # available package lists all the same
  session$receive(list(ping("2", pkg_id("blockr.code", "code_plugin"))))
  session$run()

  expect_identical(
    condition_class(last_reply(session)),
    "plugin_request_unknown"
  )

  # Whatever plugin classes the process that runs the app finds, R answers
  # with the function that the app holds, as here, where it finds none
  testthat::local_mocked_bindings(available_plugin_classes = function() list())

  session$receive(list(ping("3", pkg_id("blockr.notes", "notes_plugin"))))
  session$run()

  expect_identical(last_reply(session)$status, "ok")
  expect_identical(last_reply(session)$value, encode_answer("pong"))
})

test_that("R answers a plugin's request by the ID of the plugin's class", {

  local_request_types()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))

  expect_fixture_replies(session, "request-plugin")
})

test_that("a request's function sends progress notes while it runs", {

  local_request_types()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )

  expect_fixture_replies(session, "request-progress")

  # Without the capability progress, R sends no notes.
  quiet <- local_evaluator(hello = FALSE)

  quiet$receive(hello_message(capabilities = "cancel"))
  quiet$run()

  hold_result(quiet, "a", 2L)
  hold_result(quiet, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(
    quiet, "c", 4L,
    list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
  )

  quiet$sent <- list()
  quiet$receive(decode_message(protocol_fixture("request-progress"))$client)
  quiet$run()

  expect_length(quiet$sent, 1L)
  expect_identical(last_reply(quiet)$status, "ok")

  # Outside a request, R sends nothing.
  expect_false(report_progress(0.5))

  expect_error(report_progress(2), class = "request_progress_invalid")
  expect_error(
    report_progress(message = 1),
    class = "request_progress_invalid"
  )
})

test_that("R answers the requests of an output class and of a renderer", {

  local_chart_output()
  local_labelled_block()
  local_labelled_table()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(
    session, "h", 9L,
    recipe = list(
      registry_id = pkg_id(NULL, "chart_block"),
      state = obj(),
      inputs = list(recipe_input("a", 2L, "data"))
    )
  )

  make_output(session, "h", 9L)

  dir <- withr::local_tempdir()

  expect_fixture_replies(
    session,
    "request-output",
    function(msg) {
      msg[[1L]] <- received_body(
        msg[[1L]],
        as.raw(1:4),
        file.path(dir, "body")
      )
      msg
    }
  )

  hold_result(
    session, "a", 3L,
    recipe = list(
      registry_id = pkg_id(NULL, "adsl_block"),
      state = obj(),
      inputs = list()
    )
  )

  make_output(session, "a", 3L, core_options(n_rows = 50L))

  expect_fixture_replies(session, "request-renderer")
})

test_that("R resolves an output's request by an output it made", {

  local_chart_output()

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(
    session, "h", 9L,
    recipe = list(
      registry_id = pkg_id(NULL, "chart_block"),
      state = obj(),
      inputs = list(recipe_input("a", 2L, "data"))
    )
  )

  req <- decode_message(protocol_fixture("request-output"))$client

  session$receive(req)
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(
    condition_class(reply),
    "output_request_unresolved"
  )
  expect_null(reply$conditions[[1L]]$phase)
})

test_that("R answers an output's requests by those given for the output", {

  local_chart_output()

  # The chart's requests read the output that they were given for
  local_output_class(
    "chart_output",
    requests = function(x, ...) list(title = function() x$title)
  )

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(
    session, "h", 9L,
    recipe = list(
      registry_id = pkg_id(NULL, "chart_block"),
      state = obj(),
      inputs = list(recipe_input("a", 2L, "data"))
    )
  )

  make_output(session, "h", 9L)

  session$receive(
    list(
      list(
        id = "2",
        kind = "request",
        type = "output_class",
        output = list(block = "h", revision = 9L),
        name = "title",
        args = obj(),
        options = obj(),
        params = obj()
      )
    )
  )

  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "ok")
  expect_identical(reply$value, encode_answer("Sepals"))
})

test_that("an output fails where its class gives no named list of requests", {

  local_chart_output()
  local_output_class("chart_output", requests = list(1))

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(
    session, "h", 9L,
    recipe = list(
      registry_id = pkg_id(NULL, "chart_block"),
      state = obj(),
      inputs = list(recipe_input("a", 2L, "data"))
    )
  )

  session$receive(list(output_request("2", "h", 9L)))
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(condition_class(reply), "output_class_requests_invalid")
  expect_identical(reply$conditions[[1L]]$phase, "output")
})

test_that("a request names its failures by phase, and lacking results", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  request <- function(id, name, args = obj(), reads = list()) {
    list(
      id = id,
      kind = "request",
      type = "block_class",
      registry_id = pkg_id("blockr.core", "head_block"),
      block = "b",
      name = name,
      args = args,
      reads = reads
    )
  }

  session$receive(
    list(
      request("2", "nonsense", reads = list(recipe_input("a", 2L, "data"))),
      request("3", "n_max", reads = list(recipe_input("a", 7L, "data"))),
      request("4", "n_max", args = list(n = 1L),
              reads = list(recipe_input("a", 2L, "data")))
    )
  )

  session$run()

  unknown <- session$sent[[1L]][[1L]]

  expect_identical(unknown$status, "error")
  expect_null(unknown$conditions[[1L]]$phase)
  expect_identical(condition_class(unknown), "block_request_unknown")

  expect_identical(
    session$sent[[2L]][[1L]],
    list(id = "3", status = "missing",
         missing = list(list(block = "a", revision = 7L)))
  )

  expect_identical(
    condition_class(session$sent[[3L]][[1L]]),
    "block_request_args_invalid"
  )
})

test_that("R runs one request at a time, between them handling messages", {

  session <- local_evaluator()

  session$receive(
    list(
      evaluate_request("11", "a", 2L, sample_recipe("a")),
      evaluate_request(
        "12", "b", 3L, sample_recipe("b", list(recipe_input("a", 2L, "data")))
      )
    )
  )

  # R runs the evaluation of a,
  # and returns to its event loop before it starts the next.
  later::run_now(all = FALSE)

  session$receive(list(list(kind = "cancel", request = "12")))
  session$run()

  expect_identical(
    session$sent[[1L]],
    list(list(id = "12", status = "cancelled"))
  )
  expect_identical(session$sent[[2L]][[1L]]$id, "11")
  expect_length(session$sent, 2L)
})

test_that("a cancel drops a request that has not started", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))

  session$receive(
    list(
      evaluate_request(
        "17", "c", 4L,
        sample_recipe(
          "c",
          list(recipe_input("a", 2L, "x"), recipe_input("b", 3L, "y"))
        )
      )
    )
  )

  expect_fixture_replies(session, "cancel")

  # Where the client names no capability cancel, R ignores a cancel.
  quiet <- local_evaluator(hello = FALSE)

  quiet$receive(hello_message(capabilities = "progress"))
  quiet$receive(list(evaluate_request("2", "a", 2L, sample_recipe("a"))))
  quiet$receive(list(list(kind = "cancel", request = "2")))
  quiet$run()

  expect_identical(last_reply(quiet)$status, "ok")
})

test_that("a forget drops results and the queued requests that read them", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  hold_result(session, "b", 3L, list(recipe_input("a", 2L, "data")))
  hold_result(session, "d", 6L, list(recipe_input("a", 2L, "data")))
  hold_result(
    session, "e", 7L,
    list(recipe_input("b", 3L, ""), recipe_input("d", 6L, ""))
  )

  session$receive(list(output_request("34", "e", 7L)))

  expect_fixture_replies(session, "forget")

  session$sent <- list()

  session$receive(
    list(
      output_request("35", "d", 6L),
      output_request("36", "b", 3L, core_options(n_rows = 50L))
    )
  )
  session$run()

  expect_identical(session$sent[[1L]][[1L]]$status, "missing")
  expect_identical(session$sent[[2L]][[1L]]$status, "ok")
})

test_that("R reads no open, since the client opens every board itself", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  session$receive(list(list(id = "2", kind = "open")))
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(condition_class(reply), "protocol_request_invalid")
  expect_true(exists("a", envir = session$evaluator$results))
})

test_that("R reads blockr options, as the fixture blockr-options has it", {

  withr::local_options(
    blockr.evaluation_queue = 3L,
    blockr.background_evaluation_delay = NULL,
    blockr.gate_visibility = NULL,
    blockr.rand_id = NULL
  )

  withr::local_envvar(
    BLOCKR_BACKGROUND_EVALUATION_DELAY = "30",
    BLOCKR_GATE_VISIBILITY = NA,
    BLOCKR_EVALUATION_QUEUE = NA,
    BLOCKR_RAND_ID = NA
  )

  session <- local_evaluator()

  expect_fixture_replies(session, "blockr-options")

  session$receive(list(list(id = "4", kind = "blockr_options", names = list())))
  session$run()

  expect_identical(
    last_reply(session),
    list(id = "4", status = "ok", values = set_names(list(), character()))
  )
})

test_that("R writes a blockr option as yyjsonr does, or fails naming it", {

  withr::local_options(blockr.release = as.Date("2026-11-09"))

  session <- local_evaluator()

  # R reads the blockr option `renderers` to build its reply to the hello.
  # A value that is no list of renderers makes that reply an error,
  # so the test sets one only once the session has started.
  withr::local_options(blockr.renderers = list(table_output = function() NULL))

  session$receive(
    list(list(id = "2", kind = "blockr_options", names = "release"))
  )
  session$run()

  expect_identical(
    sent_json(session),
    list(
      list(list(id = "2", status = "ok", values = list(release = "2026-11-09")))
    )
  )

  session$receive(
    list(
      list(
        id = "3",
        kind = "blockr_options",
        names = c("release", "renderers")
      )
    )
  )
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(condition_class(reply), "blockr_option_unwritable")
  expect_match(
    reply$conditions[[1L]]$message,
    "R cannot write blockr option renderers as JSON:",
    fixed = TRUE
  )
})

test_that("R replies error for a blockr option it cannot read", {

  withr::local_options(blockr.evaluation_queue = 3L)
  withr::local_envvar(BLOCKR_EVALUATION_QUEUE = "3")

  session <- local_evaluator()

  session$receive(
    list(
      list(
        id = "2",
        kind = "blockr_options",
        names = c("evaluation_queue", "gate_visibility")
      )
    )
  )
  session$run()

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(condition_class(reply), "conflicing_blockr_option")
  expect_match(
    reply$conditions[[1L]]$message,
    "Conflicting options set for evaluation_queue",
    fixed = TRUE
  )
})

test_that("R replies error to a request it cannot read", {

  session <- local_evaluator()

  session$receive(
    list(
      list(id = "2", kind = "nonsense"),
      list(id = "3", kind = "evaluate", block = "a"),
      list(id = "4", kind = "request", name = "x", option = "a",
           output = obj()),
      list(id = "5", kind = "output", block = "a", revision = 1L, info = "x"),
      list(kind = "evaluate", block = "a", revision = 1L),
      "nonsense",
      list(kind = "forget"),
      list(kind = "cancel")
    )
  )

  session$run()

  ids <- chr_ply(session$sent, function(x) x[[1L]]$id)

  expect_identical(ids, c("2", "3", "4", "5"))

  for (msg in session$sent) {
    expect_identical(msg[[1L]]$status, "error")
    expect_identical(
      condition_class(msg[[1L]]),
      "protocol_request_invalid"
    )
  }
})

test_that("R replies error where answering a request fails in R", {

  session <- local_evaluator()

  testthat::local_mocked_bindings(
    answer_request = function(ev, job) stop("R failed.")
  )

  session$receive(list(list(id = "2", kind = "blockr_options", names = "a")))
  session$run()

  failed <- logged_like(session, "R failed to answer request 2")

  expect_identical(chr_xtr(failed, "level"), "error")
  expect_match(
    chr_xtr(failed, "message"),
    "R failed to answer request 2: R failed.",
    fixed = TRUE
  )

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(reply$conditions[[1L]]$message, "R failed.")
  expect_null(reply$conditions[[1L]]$phase)
})

test_that("R replies error where it cannot send a reply", {

  sent <- list()
  failed <- FALSE

  send <- function(message) {
    if (!failed) {
      failed <<- TRUE
      stop("Cannot write the reply.")
    }
    sent[[length(sent) + 1L]] <<- message
  }

  withr::local_options(
    blockr.logger = "condition",
    blockr.log_level = "error",
    width = 500L
  )
  local_reset_logging()

  ev <- new_evaluator(board = obj())
  receive_requests(ev, hello_message(), function(message) NULL)
  receive_requests(
    ev,
    list(list(id = "2", kind = "blockr_options", names = "a")),
    send
  )

  expect_warning(run_later(), "R failed to send its reply to 2")

  expect_length(sent, 1L)
  expect_identical(sent[[1L]][[1L]]$status, "error")
  expect_identical(
    sent[[1L]][[1L]]$conditions[[1L]]$message,
    "Cannot write the reply."
  )
})

test_that("R replies error in place of a reply too large to send", {

  session <- local_evaluator()
  hold_result(session, "a", 1L)

  session$send <- function(message) {
    if (identical(message[[1L]][["status"]], "ok")) {
      blockr_abort(
        "R's message of 9 bytes is larger than the 8 bytes allowed.",
        class = "protocol_message_too_large"
      )
    }
    session$sent[[length(session$sent) + 1L]] <- message
  }

  session$receive(list(evaluate_request("21", "a", 2L, sample_recipe("a"))))
  session$run()

  expect_identical(
    chr_xtr(logged_like(session, "R failed to send its reply to 21"), "level"),
    "warn"
  )

  reply <- last_reply(session)

  expect_identical(reply$status, "error")
  expect_identical(
    reply[c("block", "revision")],
    list(block = "a", revision = 2L)
  )
  expect_named(
    reply,
    c("id", "status", "block", "revision", "summary", "reason", "conditions",
      "stdout", "stderr")
  )
  expect_identical(
    reply$conditions[[1L]]$message,
    "R's message of 9 bytes is larger than the 8 bytes allowed."
  )
  expect_false("a" %in% ls(session$evaluator$results))

  # Logged as a warning, which a log level of error leaves out.
  withr::local_options(blockr.log_level = "error")
  local_reset_logging()

  session$receive(list(evaluate_request("22", "a", 3L, sample_recipe("a"))))
  session$run()

  expect_length(logged_like(session, "R failed to send its reply to 22"), 0L)
  expect_identical(last_reply(session)$status, "error")
})

test_that("the Shiny transport carries the evaluator's replies and bodies", {

  withr::local_options(blockr.log_level = "error")
  local_reset_logging()

  ev <- new_evaluator(board = list(blocks = list()))

  session <- with_transport(
    function(message, send) receive_requests(ev, message, send),
    {
      hello <- paste0(
        "[{\"id\": \"1\", \"kind\": \"hello\", \"protocol\": \"1.0\", ",
        "\"capabilities\": [\"cancel\", \"progress\"]}]"
      )

      evaluate <- paste0(
        "[{\"id\": \"2\", \"kind\": \"evaluate\", \"block\": \"a\", ",
        "\"revision\": 1, \"recipe\": {\"registry_id\": {\"package\": ",
        "\"blockr.core\", \"id\": \"dataset_block\"}, \"state\": ",
        "{\"dataset\": \"iris\", ",
        "\"package\": \"datasets\"}, \"inputs\": []}}, ",
        "{\"id\": \"3\", \"kind\": \"evaluate\", \"block\": \"f\", ",
        "\"revision\": 1, \"recipe\": {\"registry_id\": {\"package\": ",
        "\"blockr.core\", \"id\": \"scatter_block\"}, \"state\": ",
        "{\"x\": \"Sepal.Length\", ",
        "\"y\": \"Sepal.Width\"}, \"inputs\": [{\"input\": \"data\", ",
        "\"block\": \"a\", \"revision\": 1}]}}, ",
        "{\"id\": \"4\", \"kind\": \"output\", \"block\": \"f\", ",
        "\"revision\": 1, \"options\": {}, \"info\": {\"width\": 640, ",
        "\"height\": 400, \"pixel_ratio\": 1, \"bg\": \"#ffffff\", ",
        "\"fg\": \"#000000\", \"accent\": \"#0000ff\", \"font\": \"\"}, ",
        "\"params\": {}}]"
      )

      session$setInputs(blockr = hello)
      run_later()

      session$setInputs(blockr = evaluate)
      run_later()
    }
  )

  sent <- lapply(transport_sent(session), read_json_strictly)

  # The message that starts the session, the reply to hello,
  # and one message for each reply.
  expect_length(sent, 5L)
  expect_identical(sent[[2L]][[1L]]$id, "1")
  expect_identical(sent[[3L]][[1L]]$status, "ok")
  expect_identical(sent[[4L]][[1L]]$summary, "<captured_plot>")

  plot <- sent[[5L]][[1L]]

  expect_identical(plot$status, "ok")
  expect_identical(
    plot$output$renderer[c("package", "id")],
    list(package = "blockr.core", id = "plot_output")
  )
  expect_identical(plot$body$type, "image/png")
  expect_true(nzchar(plot$body$data))
})

test_that("the page hears why R sent no reply too large for a message", {

  withr::local_options(
    blockr.log_level = "error",
    blockr.max_message_size = 40000
  )
  local_reset_logging()

  ev <- new_evaluator(board = list(blocks = list()))

  loud <- list(
    registry_id = pkg_id("blockr.core", "static_block"),
    state = list(expression = "{ cat(strrep('x', 50000)); 1 }"),
    inputs = list()
  )

  session <- with_transport(
    function(message, send) receive_requests(ev, message, send),
    {
      session$setInputs(blockr = unclass(encode_message(hello_message())))
      run_later()

      session$setInputs(
        blockr = unclass(
          encode_message(list(evaluate_request("2", "s", 1L, loud)))
        )
      )
      run_later()
    }
  )

  sent <- lapply(transport_sent(session), read_json_strictly)
  reply <- sent[[length(sent)]][[1L]]

  expect_identical(sent[[2L]][[1L]]$status, "ok")
  expect_identical(reply[c("id", "status", "block")], list(
    id = "2",
    status = "error",
    block = "s"
  ))
  expect_match(
    reply$conditions[[1L]]$message,
    paste(
      "is larger than the 40,000 bytes that the blockr option",
      "`max_message_size` allows."
    ),
    fixed = TRUE
  )
  expect_false("s" %in% ls(ev$results))
})

test_that("R calls a plugin's request with its args, reads and body", {

  got <- NULL

  local_plugin_classes(
    Notes = plugin_ctor(function() NULL, "notes_plugin", "blockr.notes")
  )
  local_versions(blockr.notes = "0.1.0")

  testthat::local_mocked_s3_method(
    "plugin_requests",
    "notes_plugin",
    function(x, ...) {
      list(
        save = function(text, reads, file) {
          got <<- list(x = x, reads = reads, file = file)
          toupper(text)
        },
        count = function(...) length(list(...))
      )
    }
  )

  session <- local_evaluator()

  hold_result(session, "a", 2L)
  make_output(session, "a", 2L, core_options(n_rows = 50L))

  dir <- withr::local_tempdir()

  save <- received_body(
    list(
      id = "2",
      kind = "request",
      type = "plugin",
      plugin = pkg_id("blockr.notes", "notes_plugin"),
      name = "save",
      args = list(text = "hello"),
      reads = list(list(block = "a", revision = 2L)),
      body = list(type = "text/plain", name = "notes.txt")
    ),
    charToRaw("Notes"),
    file.path(dir, "body")
  )

  session$receive(list(save))
  session$run()

  expect_identical(unclass(last_reply(session)$value), "[\"HELLO\"]")
  expect_s3_class(got$x, c("notes_plugin", "plugin"), exact = TRUE)
  expect_named(got$reads, "a")
  expect_named(got$reads$a, c("result", "expr"))
  expect_identical(got$reads$a$expr, quote(datasets::iris))
  expect_identical(nrow(got$reads$a$result), 150L)
  expect_identical(got$file$name, "notes.txt")
  expect_identical(readLines(got$file$datapath, warn = FALSE), "Notes")

  session$sent <- list()

  # A function that takes `...` gets the args alone, since R binds what it
  # passes itself only to the arguments that the function names, and the
  # client passes none of those.
  session$receive(
    list(
      list(
        id = "3",
        kind = "request",
        type = "plugin",
        plugin = pkg_id("blockr.notes", "notes_plugin"),
        name = "count",
        args = list(a = 1L, b = 2L),
        reads = list(list(block = "a", revision = 2L))
      ),
      list(
        id = "4",
        kind = "request",
        type = "plugin",
        plugin = pkg_id("blockr.notes", "notes_plugin"),
        name = "save",
        args = list(text = "hello", reads = list())
      )
    )
  )
  session$run()

  replies <- lapply(session$sent, `[[`, 1L)

  expect_identical(chr_xtr(replies, "id"), c("3", "4"))
  expect_identical(unclass(replies[[1L]]$value), "[2]")
  expect_identical(replies[[2L]]$status, "error")
  expect_identical(
    condition_class(replies[[2L]]),
    "plugin_request_args_invalid"
  )
})

test_that("R runs a plugin's request inside the session it was made in", {

  found <- NULL

  local_plugin_classes(
    Notes = plugin_ctor(function() NULL, "notes_plugin", "blockr.notes")
  )
  local_versions(blockr.notes = "0.1.0")

  testthat::local_mocked_s3_method(
    "plugin_requests",
    "notes_plugin",
    function(x, ...) {
      list(
        token = function() {
          found <<- get_session()
          found$request$HTTP_POSIT_CONNECT_USER_SESSION_TOKEN
        }
      )
    }
  )

  # The request that opened the session carries the visitor's session token,
  # as Posit Connect sends it
  shiny_session <- transport_session(
    list(HTTP_POSIT_CONNECT_USER_SESSION_TOKEN = "token-1")
  )

  session <- local_evaluator(shiny_session = shiny_session)

  token <- list(id = "2", kind = "request", type = "plugin",
                plugin = pkg_id("blockr.notes", "notes_plugin"),
                name = "token", args = obj())

  # R runs the request from its event loop, outside the session, as in an app
  session$receive(list(token))
  session$run()

  expect_identical(found, shiny_session)
  expect_identical(unclass(last_reply(session)$value), "[\"token-1\"]")
  expect_null(get_session())

  # An evaluation runs outside the session
  check <- list(
    registry_id = pkg_id("blockr.core", "static_block"),
    state = list(expression = "is.null(blockr.core::get_session())"),
    inputs = list()
  )

  session$receive(list(evaluate_request("3", "s", 1L, check)))
  session$run()

  expect_identical(last_reply(session)$status, "ok")
  expect_true(session$evaluator$results[["s"]][["result"]])

  # An evaluator made outside a session runs the request outside one
  found <- "not run"
  plain <- local_evaluator()

  plain$receive(list(token))
  plain$run()

  expect_identical(last_reply(plain)$status, "ok")
  expect_null(found)
})

test_that("R checks what a request of any type reads, and forgets it", {

  local_request_types()

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  code <- function(id, revision) {
    list(
      id = id,
      kind = "request",
      type = "plugin",
      plugin = pkg_id("blockr.code", "code_plugin"),
      name = "script",
      reads = list(list(block = "a", revision = revision))
    )
  }

  session$receive(list(code("2", 7L)))
  session$run()

  expect_identical(
    last_reply(session),
    list(id = "2", status = "missing",
         missing = list(list(block = "a", revision = 7L)))
  )

  session$sent <- list()

  session$receive(list(code("3", 2L)))
  session$receive(list(list(kind = "forget", blocks = "a")))
  session$run()

  expect_identical(
    session$sent,
    list(list(list(id = "3", status = "cancelled")))
  )
})

test_that("R replies error to a type that is not core's", {

  session <- local_evaluator()

  plugin <- function(id, class) {
    list(id = id, kind = "request", type = "plugin", plugin = class,
         name = "x", args = obj())
  }

  session$receive(
    list(
      plugin("2", pkg_id("blockr.notes", "notes_plugin")),
      list(id = "3", kind = "request", type = "option",
           option = pkg_id("blockr.io", "data_dir"), name = "list_dir",
           args = obj()),
      list(id = "4", kind = "request", type = "code", name = "x"),
      list(id = "5", kind = "request", name = "x", registry_id = "a"),
      # A plugin's class named by one string, as R named it before, by a
      # class of core's own, by an id that does not end in `_plugin`, or
      # without a package
      plugin("6", "blockr.notes-notes_plugin"),
      plugin("7", pkg_id("blockr.notes", "frontend_plugin")),
      plugin("8", pkg_id("blockr.notes", "notes")),
      plugin("9", pkg_id(NULL, "notes_plugin")),
      # A board option named by its id alone, as R named it before
      list(id = "10", kind = "request", type = "option", option = "data_dir",
           name = "list_dir", args = obj())
    )
  )

  session$run()

  replies <- lapply(session$sent, `[[`, 1L)

  # R refuses at once what it cannot read, and in turn what no package gives.
  expect_identical(
    chr_xtr(replies, "id"),
    c("4", "5", "6", "7", "8", "9", "10", "2", "3")
  )
  expect_identical(
    chr_ply(replies, condition_class),
    c(rep("protocol_request_invalid", 7L), "plugin_request_unknown",
      "option_request_unknown")
  )
  expect_null(replies[[8L]]$conditions[[1L]]$phase)
})

test_that("an evaluator is an object of the class session_evaluator", {

  session <- local_evaluator()

  hold_result(session, "a", 2L)

  ev <- session$evaluator

  expect_s3_class(ev, c("session_evaluator", "evaluator"), exact = TRUE)
  expect_identical(evaluator_capabilities(ev), c("cancel", "progress"))

  expect_identical(
    format(ev),
    c("<session_evaluator>", "Session: started", "Results: 1",
      "Queued requests: 0")
  )

  expect_output(print(ev), "<session_evaluator>")

  drop_results(ev, "a")

  expect_identical(format(ev)[3L], "Results: 0")
  expect_null(stop_request(ev, list(id = "1")))
})

test_that("an evaluator that names interrupt stops a request that started", {

  stopped <- list()

  testthat::local_mocked_s3_method(
    "evaluator_capabilities",
    "test_evaluator",
    function(x) c("cancel", "interrupt", "progress")
  )

  testthat::local_mocked_s3_method(
    "stop_request",
    "test_evaluator",
    function(x, job) stopped[[length(stopped) + 1L]] <<- job[["id"]]
  )

  session <- local_evaluator(hello = FALSE)

  class(session$evaluator) <- c("test_evaluator", class(session$evaluator))

  session$receive(hello_message())
  session$run()

  expect_identical(
    last_reply(session)$capabilities,
    I(c("cancel", "interrupt", "progress"))
  )

  session$receive(list(evaluate_request("11", "a", 2L, sample_recipe("a"))))

  # R starts the evaluation of a, whose reply is still to go out when the
  # cancel arrives.
  later::run_now(all = FALSE)

  session$receive(list(list(kind = "cancel", request = "11")))
  session$run()

  expect_identical(stopped, list("11"))
})
