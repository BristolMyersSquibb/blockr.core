# The fixtures of the wire protocol, in inst/protocol/fixtures, and the R
# values from which R writes the messages it sends in them.

protocol_fixtures <- function() {
  files <- list.files(protocol_fixture_dir(), pattern = "\\.json$")
  sub("\\.json$", "", files)
}

protocol_fixture_dir <- function() {
  system.file("protocol", "fixtures", package = "blockr.core")
}

protocol_fixture <- function(name) {
  file <- file.path(protocol_fixture_dir(), paste0(name, ".json"))
  paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

# Reads JSON keeping every array an array, as a length-one vector marked with
# `I()`, and every number a double, since JSON tells no integer from a double,
# so that two texts read identically only where they hold the same JSON, which
# R's decoding of client messages does not do.
read_json_strictly <- function(x) {

  as_double <- function(x) {

    if (is.list(x)) {
      x[] <- lapply(x, as_double)
    } else if (is.integer(x)) {
      storage.mode(x) <- "double"
    }

    x
  }

  as_double(
    yyjsonr::read_json_str(
      x,
      opts = yyjsonr::opts_read_json(
        obj_of_arrs_to_df = FALSE,
        arr_of_objs_to_df = FALSE,
        arr_of_arrs_to_matrix = FALSE,
        length1_array_asis = TRUE,
        int64 = "double",
        num_specials = "string"
      )
    )
  )
}

# Whether a value holds plain values only: strings, numbers, logicals, lists
# and typed atomic vectors, with no attribute but names.
is_plain <- function(x) {

  if (is.null(x)) {
    return(TRUE)
  }

  if (!all(names(attributes(x)) %in% "names")) {
    return(FALSE)
  }

  if (is.list(x)) {
    return(all(lgl_ply(x, is_plain)))
  }

  typeof(x) %in% c("logical", "integer", "double", "character")
}

# An object as R holds it, a named list, which stays an object when empty.
obj <- function(...) {

  res <- list(...)

  if (!length(res)) {
    names(res) <- character()
  }

  res
}

# The messages that a session of the evaluator sent (see `local_evaluator()`),
# as JSON, read as `read_json_strictly()` reads a fixture.
# Each reply body is announced in `body`,
# as the transport announces it beside the bytes it carries.
sent_json <- function(session) {
  lapply(
    session$sent,
    function(message) {
      read_json_strictly(encode_message(lapply(message, announced_body)))
    }
  )
}

announced_body <- function(x) {

  if (is_reply_body(x[["body"]])) {
    x[["body"]] <- body_announcement(x[["body"]])
  }

  x
}

# Has a session of the evaluator receive the client's message of a fixture,
# changed by `client` as the transport changes it, such as for a body.
# Then checks that R sends the messages that the fixture holds, changed by `r`
# where they depend on the version of R.
expect_fixture_replies <- function(session, name, client = identity,
                                   r = identity) {

  fixture <- protocol_fixture(name)

  session$sent <- list()
  session$receive(client(decode_message(fixture)$client))
  session$run()

  testthat::expect_identical(
    sent_json(session),
    r(read_json_strictly(fixture)$r),
    label = paste("what R sends for", name),
    expected.label = "the fixture's"
  )
}

# The R values of the messages R sends in each fixture, by the fixture's name:
# for each fixture a list of messages, each a list of replies and progress
# notes.
protocol_r_values <- function() {

  list(
    hello = list(
      list(
        proto_hello_reply(
          block_registry = proto_registry(
            "dataset_block", "head_block", "merge_block", "rbind_block",
            "scatter_block", "subset_block", "upload_block"
          ),
          lock = proto_lock(),
          board = proto_board()
        )
      )
    ),
    `hello-locked` = list(
      list(
        proto_hello_reply(
          block_registry = proto_registry("dataset_block", "head_block"),
          lock = proto_lock(board = TRUE, load = TRUE),
          board = proto_locked_board()
        )
      )
    ),
    `hello-block` = list(
      list(
        proto_hello_reply(
          block_registry = proto_registry("head_block"),
          lock = proto_lock(),
          board = proto_json_board(
            obj(
              id = "quick_wren",
              name = "Quick wren",
              blocks = obj(
                tidy_crab = proto_block(
                  pkg_id("blockr.core", "head_block"),
                  obj(n = 6L, direction = "head"),
                  "Head"
                )
              ),
              links = obj(),
              stacks = obj(),
              options = obj(blockr.core = obj(n_rows = proto_option(50L))),
              plugins = obj()
            )
          ),
          bound = I("data"),
          plugins = list()
        )
      )
    ),
    `hello-file` = list(
      list(
        proto_hello_reply(
          block_registry = proto_registry("dataset_block", "subset_block"),
          lock = proto_lock(),
          # R passes the file's text on as it is, as a string of class json,
          # which encode_message() writes here from R values.
          board = encode_message(proto_served_file())
        )
      )
    ),
    # The properties of the reply that say what R has loaded are what R builds
    # from what is registered and declared (see `declared_fields()` below),
    # rather than R values written here.
    `hello-declared` = list(
      list(
        c(
          obj(
            id = "1",
            status = "ok",
            protocol = protocol_version(),
            capabilities = I(c("cancel", "progress"))
          ),
          declared_fields(title = "Trials"),
          obj(lock = proto_lock(), board = proto_declared_board())
        )
      )
    ),
    `blockr-options` = list(
      list(
        obj(
          id = "2",
          status = "ok",
          values = obj(
            evaluation_queue = 3L,
            background_evaluation_delay = "30"
          )
        )
      )
    ),
    evaluate = list(
      list(
        proto_evaluated(
          "17", "c", 4L,
          summary = "<data.frame> [300 × 9]"
        )
      )
    ),
    `evaluate-traced` = list(
      list(
        proto_evaluated(
          "17", "c", 4L,
          summary = "<data.frame> [300 × 9]"
        )
      )
    ),
    `evaluate-warning` = list(
      list(
        proto_evaluated(
          "18", "d", 6L,
          summary = "<data.frame> [3 × 5]",
          conditions = list(
            proto_condition(
              "warning",
              c("simpleWarning", "warning", "condition"),
              "NaNs produced",
              phase = "block_eval"
            )
          )
        )
      )
    ),
    `evaluate-variadic` = list(
      list(
        proto_evaluated(
          "19", "e", 7L,
          summary = "<data.frame> [9 × 5]"
        )
      )
    ),
    `evaluate-error` = list(
      list(
        proto_evaluated(
          "20", "d", 8L,
          status = "error",
          conditions = list(
            proto_condition(
              "error",
              c("simpleError", "error", "condition"),
              "object 'Sepal.Widht' not found",
              phase = "block_eval"
            )
          )
        )
      )
    ),
    `evaluate-invalid` = list(
      list(
        proto_evaluated(
          "21", "c", 9L,
          status = "invalid",
          reason = "Choose at least one column to join by."
        )
      )
    ),
    `evaluate-waiting` = list(
      list(
        proto_evaluated(
          "31", "w", 12L,
          status = "waiting",
          reason = "Save to write the file."
        )
      )
    ),
    `evaluate-params` = list(
      list(
        proto_evaluated(
          "30", "w", 12L,
          summary = "<data.frame> [300 × 9]"
        )
      )
    ),
    `evaluate-locked` = list(
      list(
        proto_evaluated(
          "40", "a", 3L,
          status = "error",
          conditions = list(
            proto_condition(
              "error",
              c("lock_refused", "blockr_error", "rlang_error", "error",
                "condition"),
              paste(
                "The board lock fixes the state of block \"a\", whose lock",
                "follows the board lock, and the evaluation gives it another",
                "state."
              )
            )
          )
        )
      )
    ),
    `evaluate-missing` = list(
      list(
        obj(
          id = "22",
          status = "missing",
          missing = list(obj(block = "b", revision = 7L))
        )
      )
    ),
    `several-requests` = list(
      list(
        proto_evaluated(
          "11", "a", 2L,
          summary = "<data.frame> [150 × 5]"
        )
      ),
      list(
        proto_evaluated(
          "12", "b", 3L,
          summary = "<data.frame> [6 × 5]"
        )
      ),
      list(
        obj(
          id = "13",
          status = "ok",
          output = proto_table_output(utils::head(datasets::iris, n = 6L)),
          conditions = list()
        )
      )
    ),
    request = list(
      list(
        obj(
          id = "23",
          status = "ok",
          value = encode_answer(150L),
          conditions = list()
        )
      )
    ),
    `request-error` = list(
      list(
        proto_error(
          "24",
          proto_condition(
            "error",
            c("packageNotFoundError", "error", "condition"),
            "there is no package called ‘nopkg’",
            phase = "request"
          )
        )
      )
    ),
    `request-action` = list(
      list(
        obj(
          id = "25",
          status = "ok",
          value = encode_answer("uploads/3f9a2c/sales.csv"),
          conditions = list()
        )
      )
    ),
    `request-option` = list(
      list(
        obj(
          id = "26",
          status = "ok",
          value = encode_answer(
            list(path = "/home/analyst", dirs = c("data", "projects"))
          ),
          conditions = list()
        )
      )
    ),
    `request-plugin` = list(
      list(
        obj(
          id = "27",
          status = "ok",
          value = encode_answer(
            c("a <- datasets::iris", "b <- utils::head(a, n = 6L)")
          ),
          conditions = list()
        )
      )
    ),
    `request-progress` = list(
      list(
        obj(
          id = "28",
          progress = obj(value = 0.3, message = "Rendering the report")
        )
      ),
      list(
        obj(
          id = "28",
          progress = obj(value = 0.8, message = "Converting to PowerPoint")
        )
      ),
      list(
        obj(
          id = "28",
          status = "ok",
          body = obj(type = proto_pptx(), name = "report.pptx"),
          conditions = list()
        )
      )
    ),
    `request-output` = list(
      list(
        obj(
          id = "29",
          status = "ok",
          body = obj(type = proto_pptx(), name = "chart.pptx"),
          conditions = list()
        )
      )
    ),
    `request-renderer` = list(
      list(
        obj(
          id = "35",
          status = "ok",
          value = encode_answer(
            list(USUBJID = "Unique Subject Identifier", AGE = "Age")
          ),
          conditions = list()
        )
      )
    ),
    output = list(
      list(
        obj(
          id = "31",
          status = "ok",
          output = proto_table_output(
            merge(
              datasets::iris,
              utils::head(datasets::iris, n = 6L),
              by = "Species",
              all.x = FALSE,
              all.y = FALSE
            ),
            page = 2L,
            page_size = 2L,
            sort = list(column = "Sepal.Length.x", desc = TRUE)
          ),
          conditions = list()
        )
      )
    ),
    `output-plot` = list(
      list(
        c(
          obj(id = "32", status = "ok"),
          proto_output(
            new_plot_output(new_reply_body(raw(), "image/png"), 640L, 400L)
          ),
          list(conditions = list())
        )
      )
    ),
    `output-warning` = list(
      list(
        obj(
          id = "37",
          status = "ok",
          output = proto_table_output(data.frame(n = c(3L, NA))),
          conditions = list(
            proto_condition(
              "warning",
              c("simpleWarning", "warning", "condition"),
              "NAs introduced by coercion",
              phase = "output"
            )
          )
        )
      )
    ),
    `output-error` = list(
      list(
        proto_error(
          "33",
          proto_condition(
            "error",
            c("simpleError", "error", "condition"),
            paste(
              "no applicable method for 'table_output' applied to an",
              "object of class \"list\""
            ),
            phase = "output"
          )
        )
      )
    ),
    cancel = list(
      list(obj(id = "17", status = "cancelled"))
    ),
    forget = list(
      list(obj(id = "34", status = "cancelled"))
    )
  )
}

proto_pptx <- function() {
  paste0(
    "application/",
    "vnd.openxmlformats-officedocument.presentationml.presentation"
  )
}

proto_hello_reply <- function(block_registry, lock, ...,
                              plugins = proto_core_plugins()) {

  served <- proto_served()
  served$plugins <- plugins

  c(
    obj(
      id = "1",
      status = "ok",
      protocol = protocol_version(),
      capabilities = I(c("cancel", "progress")),
      packages = obj(blockr.core = "0.2.0"),
      block_registry = block_registry
    ),
    served,
    obj(lock = lock, ...)
  )
}

# What the reply to `hello` of a core app says of the modules that R serves:
# the modules that core offers other packages' UIs, its inputs and its menu of
# board actions, the app's plugins, core's own three, each with the module of
# its class, what the frontend reads of the arguments of `serve()`, nothing for
# core's basic frontend, and core's board options, each with its module.
proto_served <- function() {
  obj(
    modules = obj(
      blockr.core = obj(
        controls = obj(
          module = proto_js("blockr-core-controls.js", "4d2a6c91")
        ),
        board_action_menu = obj(
          module = proto_js("board-action-menu.js", "e3a7c05b")
        )
      )
    ),
    plugins = proto_core_plugins(),
    frontend = obj(),
    options = proto_core_options()
  )
}

# The app's plugins of a core app whose script names none, as the reply to
# `hello` gives them: core's basic frontend, its storage plugin and its Edit
# board plugin, in that order, each with the package and the id of its class,
# its class's name and version, the board options that it reads, whether R
# runs it as the frontend or the storage plugin, and where R serves the module
# of its class.
proto_core_plugins <- function() {
  list(
    obj(
      package = "blockr.core",
      id = "basic_frontend_plugin",
      name = "Basic frontend",
      version = 1L,
      options = I(list(pkg_id("blockr.core", "dark_mode"))),
      frontend = TRUE,
      module = proto_js("basic.js", "0f3d8e21"),
      css = proto_js("basic.css", "6a9b2c4e")
    ),
    obj(
      package = "blockr.core",
      id = "file_storage_plugin",
      name = "File storage",
      version = 1L,
      options = I(list()),
      storage = TRUE,
      module = proto_js("file-storage.js", "8e1f0b2d")
    ),
    obj(
      package = "blockr.core",
      id = "edit_board_plugin",
      name = "Edit board",
      version = 1L,
      options = I(list()),
      module = proto_js("edit-board.js", "5c1e7a39")
    )
  )
}

# Core's board options, as the reply to `hello` of every app gives them, since
# every app uses core: under blockr.core, the package that lists them, each
# under its ID, with where R serves its module and the version of its shape.
proto_core_options <- function() {

  option <- function(file, hash) {
    obj(module = proto_js(file, hash), version = 1L)
  }

  obj(
    blockr.core = obj(
      n_rows = option("n-rows-option.js", "2b9c7e14"),
      dark_mode = option("dark-mode-option.js", "a47e2c19")
    )
  )
}

# The URLs at which the fixtures have R serve the modules of core's renderers,
# by their paths in the package, which stand in for URLs that hold a hash of
# each module's file, so that the fixtures do not change with core's JS.
proto_renderer_urls <- function() {
  list(
    `js/basic-table.js` = proto_js("basic-table.js", "b7e2a915"),
    `js/basic-text.js` = proto_js("basic-text.js", "3c8f61d0"),
    `js/basic-plot.js` = proto_js("basic-plot.js", "f19d4a73")
  )
}

# Has R serve the modules of core's renderers at the URLs that the fixtures
# give them until `frame` ends.
local_fixture_renderer_urls <- function(frame = parent.frame()) {

  served <- served_url

  testthat::local_mocked_bindings(
    served_url = function(module, suffix = NULL) {

      url <- if (identical(module[["package"]], "blockr.core") &&
                   is.null(suffix)) {
        proto_renderer_urls()[[module[["path"]]]]
      }

      if (is.null(url)) served(module, suffix) else url
    },
    .package = "blockr.core",
    .env = frame
  )
}

# The renderer of core's outputs of a kind, "table", "text" or "plot", as R
# names it in a block class's entry of the block registry and in each output,
# at the URL that the fixtures give its module.
proto_renderer <- function(kind) {
  obj(
    package = "blockr.core",
    id = paste0(kind, "_output"),
    module = proto_renderer_urls()[[paste0("js/basic-", kind, ".js")]]
  )
}

proto_js <- function(file, hash) {
  paste0("blockr.core/", file, "?v=", hash)
}

proto_icon <- function(name) {
  paste0(
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 16 16\" ",
    "class=\"bi bi-", name, "\" aria-hidden=\"true\" role=\"img\">",
    "<path d=\"M2 2h12v12H2z\"></path></svg>"
  )
}

proto_string <- function(...) {
  obj(type = "string", ...)
}

proto_request <- function(inputs = character(), state_args = character(),
                          ...) {
  obj(
    inputs = I(inputs),
    state_args = I(state_args),
    options = I(list()),
    ...
  )
}

# The entries of the block classes named, of core's, as R sends them in the
# block registry, an array in the order named.
proto_registry <- function(...) {

  entries <- list(
    dataset_block = obj(
      package = "blockr.core",
      id = "dataset_block",
      name = "dataset block",
      description = "Choose a dataset from a package",
      keywords = I(c("dataset", "data", "import", "package", "source")),
      category = "input",
      icon = proto_icon("database"),
      inputs = I(character()),
      module = proto_js("dataset-block.js", "5e0c8b1d"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(
          dataset = proto_string(description = "Selects the dataset to use."),
          package = proto_string(
            description = "R package to source the dataset from."
          )
        ),
        required = I("package"),
        additionalProperties = FALSE
      ),
      block_name = "Dataset",
      state = obj(package = "datasets"),
      options = I(list()),
      requests = obj(
        datasets = proto_request(state_args = "package")
      ),
      output_options = I(list(pkg_id("blockr.core", "n_rows"))),
      output_info = I(character()),
      renderers = I(list(proto_renderer("table")))
    ),
    head_block = obj(
      package = "blockr.core",
      id = "head_block",
      name = "head/tail block",
      description = "Data head/tail",
      url = paste0(
        "https://bristolmyerssquibb.github.io/blockr.core/reference/",
        "new_head_block.html"
      ),
      guidance = paste(
        "Keeps the first or last `n` rows of the input with `utils::head()`",
        "/ `utils::tail()`. `direction` chooses the end: \"head\" for the",
        "first rows, \"tail\" for the last."
      ),
      keywords = I(c("head", "tail", "first", "last", "rows", "limit")),
      category = "transform",
      icon = proto_icon("eye"),
      inputs = I("data"),
      module = proto_js("head-block.js", "9a41f2c7"),
      css = proto_js("head-block.css", "c03e7b58"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(
          n = obj(
            type = "integer",
            minimum = 0L,
            description = "Number of rows to keep."
          ),
          direction = obj(
            enum = I(c("head", "tail")),
            description = "Row end to keep, either head (first) or tail (last)."
          )
        ),
        required = I(c("n", "direction")),
        additionalProperties = FALSE
      ),
      block_name = "Head",
      state = obj(n = 6L, direction = "head"),
      options = I(list()),
      requests = obj(n_max = proto_request("data")),
      output_options = I(list(pkg_id("blockr.core", "n_rows"))),
      output_info = I(character()),
      renderers = I(list(proto_renderer("table")))
    ),
    merge_block = obj(
      package = "blockr.core",
      id = "merge_block",
      name = "merge block",
      description = "Joining or merging datasets",
      keywords = I(
        c("merge", "join", "inner join", "outer join", "left join",
          "right join")
      ),
      category = "transform",
      icon = proto_icon("union"),
      inputs = I(c("x", "y")),
      module = proto_js("merge-block.js", "77d0a9e3"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(
          by = obj(
            type = "array",
            items = proto_string(),
            description = "Shared key column(s) to join on."
          ),
          all_x = obj(
            type = "boolean",
            description = "Keep unmatched rows from the first input."
          ),
          all_y = obj(
            type = "boolean",
            description = "Keep unmatched rows from the second input."
          )
        ),
        required = I(c("all_x", "all_y")),
        additionalProperties = FALSE
      ),
      block_name = "Merge",
      state = obj(all_x = FALSE, all_y = FALSE),
      options = I(list()),
      requests = obj(shared = proto_request(c("x", "y"))),
      output_options = I(list(pkg_id("blockr.core", "n_rows"))),
      output_info = I(character()),
      renderers = I(list(proto_renderer("table")))
    ),
    subset_block = obj(
      package = "blockr.core",
      id = "subset_block",
      name = "subset block",
      description = "Row and column subsetting",
      keywords = I(
        c("filter", "subset", "select", "rows", "columns", "where")
      ),
      category = "transform",
      icon = proto_icon("funnel"),
      inputs = I("data"),
      module = proto_js("subset-block.js", "2b6f04d9"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(
          subset = proto_string(
            description = "Logical row-filter expression, as a string."
          ),
          select = proto_string(
            description = "Column-selection expression, as a string."
          )
        ),
        required = I(c("subset", "select")),
        additionalProperties = FALSE
      ),
      block_name = "Subset",
      state = obj(subset = "", select = ""),
      options = I(list()),
      requests = obj(),
      output_options = I(list(pkg_id("blockr.core", "n_rows"))),
      output_info = I(character()),
      renderers = I(list(proto_renderer("table")))
    ),
    rbind_block = obj(
      package = "blockr.core",
      id = "rbind_block",
      name = "rbind block",
      description = "Row-binding of datasets",
      keywords = I(
        c("rbind", "bind", "concatenate", "rows", "append", "union")
      ),
      category = "transform",
      icon = proto_icon("chevron-bar-expand"),
      inputs = I("..."),
      module = proto_js("rbind-block.js", "e8c1d6a2"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(),
        additionalProperties = FALSE
      ),
      block_name = "Rbind",
      state = obj(),
      options = I(list()),
      requests = obj(),
      output_options = I(list(pkg_id("blockr.core", "n_rows"))),
      output_info = I(character()),
      renderers = I(list(proto_renderer("table")))
    ),
    scatter_block = obj(
      package = "blockr.core",
      id = "scatter_block",
      name = "scatter plot block",
      description = "Scatter plotting",
      keywords = I(
        c("scatter", "scatter plot", "chart", "visualization", "points")
      ),
      category = "plot",
      icon = proto_icon("dice-5"),
      inputs = I("data"),
      module = proto_js("scatter-block.js", "41a7e0bf"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(
          x = proto_string(description = "Column for the horizontal axis."),
          y = proto_string(description = "Column for the vertical axis.")
        ),
        additionalProperties = FALSE
      ),
      block_name = "Scatter",
      state = obj(),
      options = I(list()),
      requests = obj(columns = proto_request("data")),
      output_options = I(list()),
      output_info = I(c(
        "width", "height", "pixel_ratio", "bg", "fg", "accent", "font"
      )),
      renderers = I(list(proto_renderer("plot")))
    ),
    upload_block = obj(
      package = "blockr.core",
      id = "upload_block",
      name = "data upload block",
      description = "Upload data",
      keywords = I(c("upload", "file", "import", "data", "session")),
      category = "input",
      icon = proto_icon("upload"),
      inputs = I(character()),
      module = proto_js("upload-block.js", "d5932c60"),
      version = 1L,
      schema = obj(
        type = "object",
        properties = obj(file_path = proto_string()),
        additionalProperties = FALSE
      ),
      block_name = "Data upload",
      state = obj(),
      options = I(list()),
      requests = obj(upload = proto_request(action = TRUE, file = TRUE)),
      output_options = I(list()),
      output_info = I(character()),
      renderers = I(list(proto_renderer("text")))
    )
  )

  entries <- entries[c(...)]

  unname(entries)
}

# The objects of a board, which its collections hold by id, a block with the
# version of its class's state and its lock, which is null where it is `NA`.
proto_block <- function(registry_id, state, name, locked = NA) {
  obj(
    registry_id = registry_id,
    version = 1L,
    state = state,
    name = name,
    locked = locked
  )
}

# The locks that the reply to `hello` carries.
proto_lock <- function(board = FALSE, load = FALSE) {
  obj(board = board, load = load)
}

# The opening board of the app of the fixture hello-declared: the empty board
# that its script built, with the id that R drew, which holds the state of a
# plugin of blockr.test's class grid_plugin, whose state blockr.test gives
# version 2.
proto_declared_board <- function() {
  proto_json_board(
    obj(
      id = "calm_heron",
      name = "Calm heron",
      blocks = obj(),
      links = obj(),
      stacks = obj(),
      options = obj(),
      plugins = obj(
        blockr.test = obj(grid_plugin = proto_plugin(obj(columns = 2L), 2L))
      )
    ),
    packages = obj(blockr.core = "0.2.0", blockr.test = "0.1.0")
  )
}

# A board option's value as a JSON board holds it, under the package that
# lists the board option and its ID, with the version of its shape.
proto_option <- function(value, version = 1L) {
  obj(value = value, version = version)
}

# A plugin's state as a JSON board holds it, with the version of its class's
# state.
proto_plugin <- function(state, version = 1L) {
  obj(state = state, version = version)
}

proto_link <- function(from, to, input) {
  obj(from = from, to = to, input = input)
}

# A stack as a JSON board holds it, whose color is null where `color` is NA.
proto_stack <- function(name, blocks, color = NA) {
  obj(name = name, blocks = I(blocks), color = color)
}

# A board as a JSON board holds it, beside the format and the packages that
# its content comes from, here core's alone.
proto_json_board <- function(board, packages = obj(blockr.core = "0.2.0")) {
  obj(format = 1L, packages = packages, board = board)
}

# The sample board, which the fixtures of evaluations, requests and outputs
# refer to, as a JSON board, as R sends the one an app script built, with the
# ids that R drew for the board and for the link from a to f, which the script
# gave none.
proto_board <- function() {
  proto_json_board(
    obj(
      id = "brisk_otter",
      name = "Iris review",
      blocks = obj(
        a = proto_block(
          pkg_id("blockr.core", "dataset_block"),
          obj(dataset = "iris", package = "datasets"),
          "Iris"
        ),
        b = proto_block(
          pkg_id("blockr.core", "head_block"),
          obj(n = 6L, direction = "head"),
          "Head"
        ),
        c = proto_block(
          pkg_id("blockr.core", "merge_block"),
          obj(by = I("Species"), all_x = FALSE, all_y = FALSE),
          "Merge"
        ),
        d = proto_block(
          pkg_id("blockr.core", "subset_block"),
          obj(subset = "log(Sepal.Width - 3) > 0", select = ""),
          "Wide sepals"
        ),
        e = proto_block(pkg_id("blockr.core", "rbind_block"), obj(), "Bind"),
        f = proto_block(
          pkg_id("blockr.core", "scatter_block"),
          obj(x = "Sepal.Length", y = "Sepal.Width"),
          "Scatter"
        )
      ),
      links = obj(
        ab = proto_link("a", "b", "data"),
        ac = proto_link("a", "c", "x"),
        bc = proto_link("b", "c", "y"),
        ad = proto_link("a", "d", "data"),
        be = proto_link("b", "e", ""),
        de = proto_link("d", "e", ""),
        keen_finch = proto_link("a", "f", "data")
      ),
      stacks = obj(s1 = proto_stack("Input", c("a", "b"))),
      options = obj(blockr.core = obj(n_rows = proto_option(50L))),
      plugins = obj()
    )
  )
}

# The opening board of the locked app of the fixture hello-locked,
# which leaves b open.
proto_locked_board <- function() {
  proto_json_board(
    obj(
      id = "steady_lynx",
      name = "Iris report",
      blocks = obj(
        a = proto_block(
          pkg_id("blockr.core", "dataset_block"),
          obj(dataset = "iris", package = "datasets"),
          "Iris"
        ),
        b = proto_block(
          pkg_id("blockr.core", "head_block"),
          obj(n = 6L, direction = "head"),
          "Head",
          locked = FALSE
        )
      ),
      links = obj(ab = proto_link("a", "b", "data")),
      stacks = obj(),
      options = obj(blockr.core = obj(n_rows = proto_option(50L))),
      plugins = obj()
    )
  )
}

# The JSON board that the app of the fixture hello-file serves, as the client
# saved it.
proto_served_file <- function() {
  proto_json_board(
    obj(
      id = "amber_tapir",
      name = "Cars",
      blocks = obj(
        a = proto_block(
          pkg_id("blockr.core", "dataset_block"),
          obj(dataset = "mtcars", package = "datasets"),
          "Cars"
        ),
        b = proto_block(
          pkg_id("blockr.core", "subset_block"),
          obj(subset = "cyl == 6", select = "mpg"),
          "Six cylinders"
        )
      ),
      links = obj(ab = proto_link("a", "b", "data")),
      stacks = obj(),
      options = obj(blockr.core = obj(n_rows = proto_option(50L))),
      plugins = obj()
    )
  )
}

# The path of a file that holds the JSON board of `proto_served_file()`, which
# R deletes once `frame` ends.
local_board_path <- function(frame = parent.frame()) {

  path <- withr::local_tempfile(fileext = ".json", .local_envir = frame)
  writeLines(unclass(encode_message(proto_served_file())), path)

  path
}

proto_evaluated <- function(id, block, revision, status = "ok",
                            summary = NULL, reason = NULL,
                            conditions = list()) {
  obj(
    id = id,
    status = status,
    block = block,
    revision = revision,
    summary = summary,
    reason = reason,
    conditions = conditions,
    stdout = "",
    stderr = ""
  )
}

proto_error <- function(id, condition) {
  obj(
    id = id,
    status = "error",
    conditions = list(condition)
  )
}

# A condition, which leaves out its phase where it has none.
proto_condition <- function(severity, class, message, phase = NULL) {

  res <- obj(severity = severity, class = I(class))
  res$phase <- phase
  res$message <- message

  res
}

# The table output of a data frame, as `table_output()` makes it with the
# board option values of the sample board and the parameters given, with the
# renderer that R picks for table outputs.
proto_table_output <- function(data, ...) {
  proto_output(
    table_output(
      data,
      options = list(blockr.core = list(n_rows = 50L)),
      params = list(...)
    )
  )[["output"]]
}

# An output as R sends it in a reply: its properties, written by the schema of
# its class, after the renderer that draws it, at the URL that the fixtures
# give its module, and the body beside it announced.
# Linting skips the call of core_renderer(), a helper of another file, which
# lintr does not see.
proto_output <- function(x) {

  parts <- shape_output(x)
  drawn <- core_renderer(x) # nolint: object_usage_linter.
  renderer <- obj(
    package = drawn$package,
    id = drawn$name,
    module = proto_renderer_urls()[[drawn$module$path]]
  )

  c(
    list(output = c(list(renderer = renderer), parts$output)),
    if (not_null(parts$body)) list(body = body_announcement(parts$body))
  )
}

# What R tells the client about the packages it has loaded, for the package
# blockr.test, which no library holds: it lists, in its `._BLOCKR_MODULES_`,
# a module that it offers others, its board option grid_gap and its plugin
# class grid_plugin, a frontend, each with its module, and it gives the state
# of grid_plugin and the value of grid_gap version 2, its frontend takes a
# title from `serve()`, and it makes a renderer for table outputs.
# Beside the module of grid_plugin sits a bundle that the module would import,
# by a name that holds a hash of the bundle's content.
# Two files of blockr.test sit beside none of its modules, one in a directory
# within theirs and one outside it.
# Beside it, a script defines two block classes, one whose module ships a
# stylesheet and the schema of its state, and one whose module ships neither.
# The helper writes the files of all of them, so that their content, and so the
# hashes in the URLs that R serves them at, are the same on every system.

declared_files <- function() {
  list(
    `blockr.test/js/grid.js` = "export const api = 1; // grid\n",
    `blockr.test/js/grid.css` = ".bt-grid { display: grid; }\n",
    `blockr.test/js/grid-gap.js` = "export const api = 1; // grid_gap\n",
    `blockr.test/js/picker.js` = "export const api = 1; // picker\n",
    `blockr.test/js/table.js` = "export const api = 1; // table\n",
    `blockr.test/js/grid-lib-493f0854.js` = "export const lib = 1;\n",
    `blockr.test/js/vendor/notes.txt` = "Not served.\n",
    `blockr.test/notes.txt` = "Not served.\n",
    `app/letters-block.js` = "export const api = 1; // letters\n",
    `app/letters-block.css` = ".letters { color: teal; }\n",
    `app/letters-block.schema.json` = paste0(
      "{\"type\": \"object\", \"properties\": {",
      "\"columns\": {\"type\": \"array\", \"items\": {\"type\": \"string\"}, ",
      "\"description\": \"Columns to keep.\"}, ",
      "\"sep\": {\"type\": \"string\", \"description\": \"Separator.\"}}}\n"
    ),
    `app/count-block.js` = "export const api = 1; // count\n",
    `app/secrets.R` = "Sys.setenv(API_KEY = \"not served\")\n"
  )
}

# Writes each file as its bytes, so that no line ending changes on Windows.
write_declared_files <- function(dir) {

  files <- declared_files()

  for (path in names(files)) {
    file <- file.path(dir, path)
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeBin(charToRaw(files[[path]]), file)
  }

  invisible(dir)
}

# Empties the block registry, which core fills as it loads, and what core
# lists in its `._BLOCKR_MODULES_` until `frame` ends, and removes then the
# resource paths that serving a file added.
# R copies the files that it serves into a directory of its own until then.
local_empty_declarations <- function(frame = parent.frame()) {

  paths <- names(shiny::resourcePaths())

  # Linting skips the calls of local_block_registry() and
  # empty_block_registry(), helpers of another file, which lintr does not see.
  local_block_registry(frame) # nolint: object_usage_linter.
  empty_block_registry() # nolint: object_usage_linter.

  local_served_dir(frame)

  # Linting skips the call of local_empty_core_listing(), a helper of another
  # file, which lintr does not see.
  local_empty_core_listing(frame) # nolint: object_usage_linter.

  withr::defer(
    {
      for (prefix in setdiff(names(shiny::resourcePaths()), paths)) {
        shiny::removeResourcePath(prefix)
      }
    },
    envir = frame
  )

  invisible()
}

# Has R copy the files that it serves into an empty directory until `frame`
# ends.
# R copies the files beside a package's file only when it copies that file, so
# a copy that an earlier test made would otherwise stand in for one that R did
# not make.
local_served_dir <- function(frame = parent.frame()) {

  dir <- withr::local_tempdir(.local_envir = frame)

  testthat::local_mocked_bindings(
    served_dir = function() dir,
    .package = "blockr.core",
    .env = frame
  )

  invisible(dir)
}

# Has the package blockr.test of the files that `dir` holds list what it lists
# in its `._BLOCKR_MODULES_`, at the version 0.1.0, until `frame` ends.
local_declared_package <- function(dir, frame = parent.frame()) {

  installed <- package_file
  version <- pkg_version

  testthat::local_mocked_bindings(
    package_file = function(path, package) {

      if (!identical(package, "blockr.test")) {
        return(installed(path, package))
      }

      path <- file.path(dir, "blockr.test", path)

      if (file.exists(path)) path else ""
    },
    pkg_version = function(pkg = parent.frame()) {

      if (identical(pkg, "blockr.test")) {
        return(package_version("0.1.0"))
      }

      version(pkg)
    },
    .package = "blockr.core",
    .env = frame
  )

  # Linting skips the calls of local_listing(), local_plugin_classes() and
  # plugin_ctor(), helpers of other files, which lintr does not see.
  # blockr.test gives its board option grid_gap version 2, in its entry of
  # the listing
  local_listing( # nolint: object_usage_linter.
    "blockr.test",
    list(
      modules = list(picker = "js/picker.js"),
      options = list(grid_gap = list(module = "js/grid-gap.js", version = 2L))
    ),
    frame = frame
  )

  local_plugin_classes( # nolint: object_usage_linter.
    Grid = plugin_ctor( # nolint: object_usage_linter.
      function(columns = 2L) NULL,
      c("grid_plugin", "frontend_plugin")
    ),
    modules = list(Grid = "js/grid.js"),
    frame = frame
  )

  # The methods, from blockr.test's namespace, of `plugin_version()`, by which
  # blockr.test gives the state of its plugin class grid_plugin version 2, and
  # of `frontend_args()`, by which its frontend takes a title from `serve()`,
  # "Grid" where the script passes none, and refuses any other argument
  ns <- list2env(list(.packageName = "blockr.test"))

  methods <- list(
    plugin_version.grid_plugin = function(x, ...) 2L,
    frontend_args.grid_plugin = function(x, ..., title = "Grid") {
      if (...length()) {
        stop("The Grid frontend takes no argument of `serve()` but `title`.")
      }
      list(title = title)
    }
  )

  for (name in names(methods)) {

    method <- methods[[name]]
    environment(method) <- ns

    registerS3method(
      sub("[.].*$", "", name),
      sub("^[^.]*[.]", "", name),
      method,
      envir = asNamespace("blockr.core")
    )
  }

  table <- get(".__S3MethodsTable__.", envir = asNamespace("blockr.core"))

  # A frame that declares the package twice has its methods removed by the
  # second declaration's cleanup, which runs first.
  withr::defer(
    rm(
      list = intersect(names(methods), ls(table, all.names = TRUE)),
      envir = table
    ),
    envir = frame
  )

  invisible()
}

# The block classes that a script in `dir` defines, which it registers with
# the metadata that registration takes, where icons stand in for the drawings
# of bsicons, as the protocol's fixtures have them, so that the fixture does
# not change with bsicons.
# Linting skips the calls of test_block_class(), a helper of another file,
# which lintr does not see.
register_script_blocks <- function(dir) {

  letters_block <- test_block_class( # nolint: object_usage_linter.
    "letters_block",
    inputs = "data",
    expr = function(columns = "x", sep = ",") {
      bbquote(.(data)[.(columns)])
    },
    ui = js_module(file.path(dir, "app", "letters-block.js"), package = NULL),
    requests = list(
      columns = function(data) names(data),
      page = new_block_request(
        function(data, rows, sep) utils::head(data, rows),
        options = list(rows = new_n_rows_option)
      ),
      files = new_block_request(
        function(path = ".") list.files(path),
        volatile = TRUE
      ),
      upload = new_block_request(
        function(file) file[["datapath"]],
        action = TRUE,
        file = "file"
      )
    )
  )

  count_block <- test_block_class( # nolint: object_usage_linter.
    "count_block",
    expr = function(n = 3L) bbquote(seq_len(.(n))),
    ui = js_module(file.path(dir, "app", "count-block.js"), package = NULL)
  )

  register_block(
    block_constructor(letters_block),
    "letters block",
    "Pick columns",
    category = "transform",
    icon = "eye",
    link = "https://example.com/letters",
    guidance = "Set `columns` to the names of columns to keep.",
    keywords = c("letters", "columns")
  )

  register_block(block_constructor(count_block), "count block", "Count up")

  for (entry in registry_entries()) {
    icon <- if (entry[["id"]] == "letters_block") "eye" else "hash"
    entry[["icon"]] <- proto_icon(icon)
    put_registry_entry(entry, block_registry)
  }

  invisible()
}

# What R tells the client about the packages it has loaded, in its reply to
# `hello`, for an app whose script loaded blockr.test beside its own block
# classes, with nothing of core's, as if core listed nothing, and runs the
# plugins of every class that an available package lists: blockr.test's
# frontend, which reads the arguments that the script passes `serve()` in
# `...`.
declared_fields <- function(...) {

  dir <- withr::local_tempdir()
  write_declared_files(dir)

  local_empty_declarations()
  local_declared_package(dir)
  register_script_blocks(dir)

  module <- function(path) js_module(path, package = "blockr.test")

  local_fixture_renderer_urls()

  withr::local_options(
    blockr.renderers = list(
      table_output = new_renderer("table", module("js/table.js"))
    )
  )

  plugins <- app_plugins(available_plugins())

  loaded_reply(
    plugins = plugins,
    frontend = frontend_reply(..., plugins = plugins)
  )
}
