# A session of the evaluator, which a test drives as the Shiny transport does:
# `receive()` hands it a message, as JSON or decoded,
# `run()` has R run what it queued, as its event loop does,
# and `sent` holds the messages that R sent,
# in their order, each a list of replies and progress notes.
# The session's `logged` holds the lines that R logs from info up, in their
# order, each with its level, its message, its attributes and the session that
# `otel_logger()` would name in its record.
# R writes none of them out.
# The session starts with the client's hello, unless `hello` is `FALSE`.
# Where R's reply to that hello is not `ok`, the test stops there,
# with the message of each condition that the reply carries.
# Its lock is what `lock_board()` reads of the board unless given, as `serve()`
# reads it, and so are the app's plugins, which are the plugins of every class
# that an available package lists, or none for a block served alone.
# What the app's frontend reads of the arguments of `serve()` is likewise what
# `serve()` sends where the script passes it none, or nothing for a block
# served alone.
# The evaluator knows its session by `session_id`, as by Shiny's token of the
# session, and knows none unless given.
# R makes it inside the Shiny session `shiny_session`, where given, as
# `serve()`'s server function makes it inside the session, while the test
# hands it messages and runs its queue outside the session, as R's event loop
# does in an app.
# It holds the output families that the available packages list, as `serve()`
# reads them, unless `families` gives others.
local_evaluator <- function(board = list(blocks = list()), data = list(),
                            lock = lock_board(board, data),
                            plugins = default_app_plugins(data),
                            frontend = default_frontend(plugins),
                            hello = TRUE, session_id = NULL,
                            shiny_session = NULL,
                            families = app_families(),
                            frame = parent.frame()) {

  session <- new.env()
  session$sent <- list()
  session$logged <- list()

  withr::local_options(blockr.log_level = "info", .local_envir = frame)

  reset_logging()
  withr::defer(reset_logging(), envir = frame)

  testthat::local_mocked_bindings(
    get_logger = function() {
      function(msg, level, pkg, asis, attributes) {
        session$logged[[length(session$logged) + 1L]] <- list(
          level = as.character(level),
          message = msg,
          attributes = attributes,
          session = logged_session$id
        )
        invisible()
      }
    },
    .env = frame
  )

  session$evaluator <- with_session(
    shiny_session,
    new_evaluator(
      board = board,
      data = data,
      lock = lock,
      plugins = plugins,
      frontend = frontend,
      families = families,
      session_id = session_id
    )
  )

  session$send <- function(message) {
    session$sent[[length(session$sent) + 1L]] <- message
  }

  session$receive <- function(message) {

    if (is.character(message)) {
      message <- decode_message(message)
    }

    receive_requests(session$evaluator, message, session$send)

    invisible(session)
  }

  session$run <- function() {
    run_later()
    invisible(session)
  }

  if (hello) {

    session$receive(hello_message())
    session$run()

    reply <- last_reply(session)

    if (!identical(reply[["status"]], "ok")) {
      stop(
        "R replied ", reply[["status"]], " to the session's hello: ",
        paste(chr_xtr(reply[["conditions"]], "message"), collapse = " ")
      )
    }

    session$sent <- list()
    session$logged <- list()
  }

  session
}

# The app's plugins as `serve()` works them out where its script names none:
# those of every class that an available package lists, or none for a block
# that it serves alone, with the data that R binds to its inputs.
default_app_plugins <- function(data = list()) {
  if (length(data)) list() else app_plugins(available_plugins())
}

# What the app's frontend reads where the script passes `serve()` no argument
# for it, as `serve()` works it out, or nothing where the app runs no plugin,
# as for a block that `serve()` serves alone.
default_frontend <- function(plugins) {

  if (!length(plugins)) {
    return(as_json_object(list()))
  }

  frontend_reply(plugins = plugins)
}

hello_message <- function(id = "1",
                          capabilities = c("cancel", "interrupt", "progress")) {
  list(
    list(
      id = id,
      kind = "hello",
      protocol = protocol_version(),
      capabilities = capabilities
    )
  )
}

# Runs the callbacks that R's event loop holds, until it holds none.
run_later <- function(max = 1000L) {

  for (i in seq_len(max)) {

    if (later::loop_empty()) {
      return(invisible())
    }

    later::run_now()
  }

  stop("R's event loop still holds callbacks after ", max, " runs.")
}

# The recipe of a block of the sample board of the protocol's fixtures,
# with the inputs given.
sample_recipe <- function(block, inputs = list()) {

  recipes <- list(
    a = list(
      pkg_id("blockr.core", "dataset_block"),
      list(dataset = "iris", package = "datasets")
    ),
    b = list(
      pkg_id("blockr.core", "head_block"),
      list(n = 6L, direction = "head")
    ),
    c = list(
      pkg_id("blockr.core", "merge_block"),
      list(by = "Species", all_x = FALSE, all_y = FALSE)
    ),
    d = list(
      pkg_id("blockr.core", "subset_block"),
      list(subset = "log(Sepal.Width - 3) > 0", select = "")
    ),
    e = list(pkg_id("blockr.core", "rbind_block"), as_json_object(list())),
    f = list(
      pkg_id("blockr.core", "scatter_block"),
      list(x = "Sepal.Length", y = "Sepal.Width")
    )
  )

  list(
    registry_id = recipes[[block]][[1L]],
    state = recipes[[block]][[2L]],
    inputs = inputs
  )
}

# A recipe's input, by the input it feeds, with the upstream result it binds.
# A block class's request names each result that it reads the same way.
recipe_input <- function(block, revision, input) {
  list(input = input, block = block, revision = revision)
}

# An evaluation, which carries the block's lock where `locked` is `TRUE` or
# `FALSE`, and none otherwise, which R reads as null, as a decoded `null` reads.
evaluate_request <- function(id, block, revision, recipe, params = NULL,
                             locked = NULL) {
  c(
    list(
      id = id,
      kind = "evaluate",
      block = block,
      revision = revision
    ),
    if (not_null(locked)) list(locked = locked),
    list(recipe = recipe),
    if (not_null(params)) list(params = params)
  )
}

output_request <- function(id, block, revision,
                           options = as_json_object(list()),
                           params = as_json_object(list())) {
  list(
    id = id,
    kind = "output",
    block = block,
    revision = revision,
    options = options,
    info = list(
      width = 640L,
      height = 400L,
      pixel_ratio = 2L,
      bg = "#ffffff",
      fg = "#212529",
      accent = "#0d6efd",
      font = "Inter"
    ),
    params = params
  )
}

# Has R hold the result of a block at a revision, from the recipe given,
# or from the block's on the sample board, and forgets what R sent for it.
hold_result <- function(session, block, revision, inputs = list(),
                        recipe = sample_recipe(block, inputs)) {

  session$receive(
    list(
      evaluate_request(
        paste0("hold-", block, "-", revision),
        block,
        revision,
        recipe
      )
    )
  )

  session$run()

  status <- session$sent[[length(session$sent)]][[1L]][["status"]]
  session$sent <- list()

  stopifnot(identical(status, "ok"))

  invisible(session)
}

# Has R make an output of a block that it holds,
# so that it keeps what it needs of the output to answer the output's
# requests, and forgets what R sent for it.
make_output <- function(session, block, revision,
                        options = as_json_object(list())) {

  session$receive(
    list(output_request(paste0("out-", block), block, revision, options))
  )

  session$run()

  status <- session$sent[[length(session$sent)]][[1L]][["status"]]
  session$sent <- list()

  stopifnot(identical(status, "ok"))

  invisible(session)
}

# The reply that R last sent, as R values.
last_reply <- function(session) {
  msg <- session$sent[[length(session$sent)]]
  msg[[length(msg)]]
}

# A request's body as the transport hands it to the evaluator:
# the file at `path` that R wrote its bytes to, with its name, size and type.
received_body <- function(req, bytes, path) {

  writeBin(bytes, path)

  req[["body"]] <- c(
    if (not_null(req[["body"]][["name"]])) list(name = req[["body"]][["name"]]),
    list(size = length(bytes), type = req[["body"]][["type"]], datapath = path)
  )

  req
}

# The MIME type of a PowerPoint file,
# which the stand-ins' downloads answer with.
pptx_type <- paste0(
  "application/",
  "vnd.openxmlformats-officedocument.presentationml.presentation"
)

# Registers a block class under the registry id that the class gives, as a
# package or an app script does, for the duration of `frame`.
local_block_class <- function(cls, frame = parent.frame()) {

  id <- cls[["id"]]
  entry <- register_block(block_constructor(cls), id, paste("A", id))

  withr::defer(
    unregister_blocks(pkg_id(entry[["package"]], entry[["id"]])),
    envir = frame
  )

  invisible(entry)
}

# The write block of blockr.io,
# whose block expression is its input's result here,
# and which writes in manual mode only when its save button passes `save`,
# as its block_eval() method has it.
write_block_class <- test_block_class(
  "write_block",
  inputs = "...",
  expr = function(directory = "", filename = "", format = "csv",
                  auto_write = FALSE, args = list()) {
    bbquote(identity(...))
  },
  ui = js_module("write-block.js", package = NULL),
  package = "blockr.io"
)

# Registers the write block of blockr.io, with its block_eval() method,
# for the duration of `frame`.
# R's reply to a hello names the version of each package that a block class
# comes from.
# So blockr.io is at the version 0.1.0, whatever the library holds.
# Linting skips the call of local_versions(), a helper of another file, which
# lintr does not see.
local_write_block <- function(frame = parent.frame()) {

  testthat::local_mocked_s3_method(
    "block_eval",
    "write_block",
    function(x, expr, env, save = FALSE, ...) {
      if (!isTRUE(x$auto_write) && !isTRUE(save)) {
        blockr_waiting("Save to write the file.")
      }
      NextMethod()
    },
    frame = frame
  )

  local_versions( # nolint: object_usage_linter.
    blockr.io = "0.1.0",
    frame = frame
  )

  local_block_class(write_block_class, frame)
}

# The output family of charts, whose renderer comes from blockr.viz, and a
# block class whose outputs are charts.
chart_output <- new_output_family(
  function(result, options, info, params) {
    new_block_output(list(title = "Sepals"), "chart_output")
  },
  "chart_output",
  renderer = new_renderer(
    "chart_output",
    js_module("js/chart.js", package = "blockr.viz")
  )
)

chart_block_class <- test_block_class(
  "chart_block",
  inputs = "data",
  expr = function() bbquote(.(data)),
  ui = js_module("chart-block.js", package = NULL),
  output = chart_output
)

# An output class of blockr.viz for charts,
# with a download of the chart, and a block class whose outputs are charts,
# for the duration of `frame`.
# R's reply to a hello names the version of each package that a renderer of a
# block class's outputs comes from, as the chart renderer comes from
# blockr.viz.
# So blockr.viz is at the version 0.1.0, which no library holds.
# Linting skips the call of local_versions(), a helper of another file, which
# lintr does not see.
local_chart_output <- function(frame = parent.frame()) {

  local_versions( # nolint: object_usage_linter.
    blockr.viz = "0.1.0",
    frame = frame
  )

  local_output_class(
    "chart_output",
    schema = list(
      type = "object",
      properties = list(title = list(type = "string"))
    ),
    requests = list(
      download = function(result, format, file) {
        stopifnot(identical(file[["type"]], "image/png"))
        new_reply_body(
          charToRaw(format),
          pptx_type,
          name = paste0("chart.", format)
        )
      }
    ),
    frame = frame
  )

  local_block_class(chart_block_class, frame)
}

# A block class whose result is a table with labelled columns,
# as an ADaM table has them.
adsl_block_class <- test_block_class(
  "adsl_block",
  expr = function() {
    paste(
      "local({",
      "  d <- data.frame(USUBJID = \"01-701-1015\", AGE = 63L)",
      "  attr(d$USUBJID, \"label\") <- \"Unique Subject Identifier\"",
      "  attr(d$AGE, \"label\") <- \"Age\"",
      "  d",
      "})",
      sep = "\n"
    )
  },
  ui = js_module("adsl-block.js", package = NULL),
  output = table_output
)

# Registers the block class of labelled tables for the duration of `frame`.
local_labelled_block <- function(frame = parent.frame()) {
  local_block_class(adsl_block_class, frame)
}

# A renderer of table outputs that a package, mypkg, offers, with a request of
# its own for the labels of a table's columns, which the app names for table
# outputs for the duration of `frame`.
# R's reply to a hello names the version of each package that a renderer of a
# block class's outputs comes from.
# So mypkg is at the version 0.1.0, though the library holds none.
# Linting skips the call of local_versions(), a helper of another file, which
# lintr does not see.
local_labelled_table <- function(frame = parent.frame()) {

  local_versions( # nolint: object_usage_linter.
    mypkg = "0.1.0",
    frame = frame
  )

  withr::local_options(
    blockr.renderers = list(
      table_output = new_renderer(
        "labelled_table",
        js_module("js/labelled-table.js", package = "mypkg"),
        requests = list(
          labels = function(result) lapply(result, attr, "label", exact = TRUE)
        )
      )
    ),
    .local_envir = frame
  )
}

# An output class, with the methods that give its schema and its requests,
# where they are given, for the duration of `frame`.
# A function given is the method itself, as one that calls `NextMethod()`, and
# anything else is what the method returns.
local_output_class <- function(class, schema = NULL, requests = NULL,
                               frame = parent.frame()) {

  method <- function(value) {
    if (is.function(value)) value else function(x, ...) value
  }

  methods <- lapply(
    Filter(
      not_null,
      list(output_schema = schema, output_requests = requests)
    ),
    method
  )

  table <- get(".__S3MethodsTable__.", envir = asNamespace("blockr.core"))

  for (generic in names(methods)) {
    registerS3method(generic, class, methods[[generic]],
                     envir = asNamespace("blockr.core"))
  }

  keys <- paste0(names(methods), ".", class)

  withr::defer(
    rm(list = intersect(keys, ls(table, all.names = TRUE)), envir = table),
    envir = frame
  )

  invisible()
}

# The script of the blocks that a request reads, as a code export would write
# it, from each block's id and block expression.
code_script <- function(reads) {
  paste(names(reads), "<-", chr_ply(reads, function(x) deparse1(x[["expr"]])))
}

# An export of a report to a file of the format given, which reports its
# progress.
report_export <- function(reads, format) {

  report_progress(0.3, "Rendering the report")
  report_progress(0.8, "Converting to PowerPoint")

  new_reply_body(charToRaw(format), pptx_type, name = paste0("report.", format))
}

# The requests that packages give, for the duration of `frame`:
# blockr.io gives the requests of its board option data_dir,
# blockr.code's plugin class gives the request script, for the script of the
# blocks it reads, and blockr.md's gives the request export, which reports
# progress. The packages list their board option and plugin classes, since the
# app holds the requests of those alone.
# R's reply to a hello names the version of each package that the app's
# plugins and board options come from.
# So blockr.code, blockr.io and blockr.md are at the version 0.1.0, whatever
# the library holds.
# Linting skips the calls of local_listing(), local_plugin_classes(),
# plugin_ctor() and local_versions(), helpers of another file, which lintr
# does not see.
local_request_types <- function(frame = parent.frame()) {

  local_listing( # nolint: object_usage_linter.
    "blockr.io",
    list(options = list(data_dir = list(module = "js/data-dir.js"))),
    frame = frame
  )

  local_plugin_classes( # nolint: object_usage_linter.
    Code = plugin_ctor( # nolint: object_usage_linter.
      function() NULL,
      "code_plugin",
      "blockr.code"
    ),
    Document = plugin_ctor( # nolint: object_usage_linter.
      function() NULL,
      "md_plugin",
      "blockr.md"
    ),
    frame = frame
  )

  local_versions( # nolint: object_usage_linter.
    blockr.code = "0.1.0",
    blockr.io = "0.1.0",
    blockr.md = "0.1.0",
    frame = frame
  )

  testthat::local_mocked_s3_method(
    "board_option_requests",
    "data_dir_option",
    function(x, ...) {
      list(
        list_dir = function(path = "") {
          list(path = "/home/analyst", dirs = c("data", "projects"))
        }
      )
    },
    frame = frame
  )

  testthat::local_mocked_s3_method(
    "plugin_requests",
    "code_plugin",
    function(x, ...) list(script = code_script),
    frame = frame
  )

  testthat::local_mocked_s3_method(
    "plugin_requests",
    "md_plugin",
    function(x, ...) list(export = report_export),
    frame = frame
  )
}

# The class of the first condition that a reply carries.
condition_class <- function(reply) {
  unclass(reply[["conditions"]][[1L]][["class"]])[1L]
}

# The recipe of the dataset block a of the board of the fixture hello-locked,
# with the data set given.
locked_recipe_a <- function(dataset = "iris") {
  list(
    registry_id = pkg_id("blockr.core", "dataset_block"),
    state = list(dataset = dataset, package = "datasets"),
    inputs = list()
  )
}

# The recipe of the head block b of that board, which the board lock leaves
# open, with the rows given and the inputs given.
locked_recipe_b <- function(n = 6L,
                            inputs = list(recipe_input("a", 1L, "data"))) {
  list(
    registry_id = pkg_id("blockr.core", "head_block"),
    state = list(n = n, direction = "head"),
    inputs = inputs
  )
}

# A session of an app with both locks on, whose opening board is given, such
# as that of the fixture hello-locked: the dataset block a, whose lock follows
# the board lock, and the head block b, which reads a and whose lock of `FALSE`
# leaves it open.
local_locked_evaluator <- function(board, ..., frame = parent.frame()) {

  withr::local_options(
    blockr.locked = TRUE,
    blockr.lock_load = TRUE,
    .local_envir = frame
  )

  local_evaluator(board, ..., frame = frame)
}

# A session of an app with the board lock on and the load lock off, on the
# sample board of the protocol's fixtures, whose blocks' locks are all null.
local_board_locked_evaluator <- function(frame = parent.frame()) {

  withr::local_options(
    blockr.locked = TRUE,
    blockr.lock_load = NULL,
    .local_envir = frame
  )

  local_evaluator(frame = frame)
}

# The reply to an evaluation, which R runs in the session given.
evaluated <- function(session, ...) {
  session$receive(list(evaluate_request(...)))
  session$run()
  last_reply(session)
}

# The lines that the session's evaluator logged whose message holds `text`.
logged_like <- function(session, text) {
  Filter(
    function(line) grepl(text, line[["message"]], fixed = TRUE),
    session$logged
  )
}
