test_that("a board is written as a JSON board", {

  local_declared(block_registry)

  board <- new_board(
    blocks = c(
      a = new_class_head_block(n = 10L, block_name = "Ten", locked = TRUE),
      b = new_class_head_block(direction = "tail")
    ),
    links = links(ab = new_link("a", "b", "data")),
    stacks = stacks(s1 = new_stack("a", "Input")),
    options = c(new_n_rows_option(25L), new_board_option("zoom", 2)),
    id = "sales_review",
    name = "Q3 numbers"
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))

  expect_named(res, c("format", "packages", "board"))
  expect_identical(res$format, 1)

  # The block class is from no package and the board holds no plugin, so the
  # JSON board records only the package of the board options
  expect_identical(
    res$packages,
    list(blockr.core = as.character(pkg_version("blockr.core")))
  )

  expect_identical(
    res$board,
    read_json_strictly(
      '{
        "id": "sales_review",
        "name": "Q3 numbers",
        "blocks": {
          "a": {
            "registry_id": { "package": null, "id": "head_block" },
            "version": 1,
            "state": { "n": 10, "direction": "head" },
            "name": "Ten",
            "locked": true
          },
          "b": {
            "registry_id": { "package": null, "id": "head_block" },
            "version": 1,
            "state": { "n": 6, "direction": "tail" },
            "name": "Head",
            "locked": null
          }
        },
        "links": { "ab": { "from": "a", "to": "b", "input": "data" } },
        "stacks": {
          "s1": { "name": "Input", "blocks": ["a"], "color": null }
        },
        "options": {
          "blockr.core": {
            "n_rows": { "value": 25, "version": 1 },
            "zoom": { "value": 2, "version": 1 }
          }
        },
        "plugins": {}
      }'
    )
  )

  # R marks an array and writes an object as a named list, as R's writers all
  # write them
  res <- blockr_ser(board)$board

  expect_s3_class(res$stacks$s1$blocks, "AsIs")
  expect_named(res$options, "blockr.core")
  expect_named(res$options$blockr.core, c("n_rows", "zoom"))
  expect_identical(res$plugins, set_names(list(), character()))
})

test_that("a JSON board holds every ID, and an empty board empty objects", {

  local_declared(block_registry)

  board <- new_board(
    blocks = c(
      a = new_class_head_block(),
      b = new_class_head_block(),
      new_class_head_block()
    ),
    links = links(new_link("a", "b", "data")),
    stacks = list(new_stack(character(), "Empty"))
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))$board

  expect_identical(res$id, board_id(board))
  expect_identical(res$name, board_name(board))
  expect_named(res$blocks, board_block_ids(board))
  expect_identical(
    unname(res[c("links", "stacks")]),
    list(
      set_names(
        read_json_strictly('[{ "from": "a", "to": "b", "input": "data" }]'),
        board_link_ids(board)
      ),
      set_names(
        read_json_strictly(
          '[{ "name": "Empty", "blocks": [], "color": null }]'
        ),
        board_stack_ids(board)
      )
    )
  )

  expect_identical(
    read_json_strictly(encode_message(blockr_ser(new_board(id = "empty")))),
    read_json_strictly(
      '{
        "format": 1,
        "packages": {},
        "board": {
          "id": "empty",
          "name": "Empty",
          "blocks": {},
          "links": {},
          "stacks": {},
          "options": {},
          "plugins": {}
        }
      }'

    )
  )
})

test_that("a block's state is written by the schema its class's UI ships", {

  local_declared(block_registry)

  dir <- withr::local_tempdir()

  merge <- outside_class(
    "join_block",
    function(by = character(), all_x = FALSE, all_y = FALSE) {
      bbquote(merge(.(x), .(y), by = .(by), all.x = .(all_x)))
    },
    dir,
    schema = '{
      "type": "object",
      "properties": {
        "by": { "type": "array", "items": { "type": "string" } },
        "all_x": { "type": "boolean" },
        "all_y": { "type": "boolean" }
      }
    }',
    inputs = c("x", "y")
  )

  bare <- outside_class(
    "bare_block",
    function(cols = character(), n = 1L) bbquote(utils::head(.(data), .(n))),
    dir,
    inputs = "data",
    version = 3L
  )

  board <- new_board(
    blocks = c(
      a = block_constructor(merge)(by = "Time"),
      b = block_constructor(merge)(),
      c = block_constructor(bare)(cols = "Time")
    )
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))$board

  # Bare where the UI ships no schema, so that the UI takes either form
  expect_identical(
    lapply(res$blocks, `[[`, "state"),
    read_json_strictly(
      '{
        "a": { "by": ["Time"], "all_x": false, "all_y": false },
        "b": { "by": [], "all_x": false, "all_y": false },
        "c": { "cols": "Time", "n": 1 }
      }'
    )
  )

  # Each block records the version of its class's state
  expect_identical(
    lapply(res$blocks, `[[`, "version"),
    list(a = 1, b = 1, c = 3)
  )
})

test_that("a block's state keeps the shape of its schema beside plugins", {

  local_declared(block_registry)

  merge <- outside_class(
    "join_block",
    function(by = character()) bbquote(merge(.(x), .(y), by = .(by))),
    withr::local_tempdir(),
    schema = '{
      "type": "object",
      "properties": {
        "by": { "type": "array", "items": { "type": "string" } }
      }
    }',
    inputs = c("x", "y")
  )

  local_versions(blockr.test = "0.1.0")
  grid <- plugin_ctor(function(cols = "a") NULL, "grid_plugin")
  local_plugin_classes(Grid = grid, modules = list(Grid = "js/grid.js"))

  board <- new_board(
    blocks = c(a = block_constructor(merge)(by = "Time")),
    plugins = list(grid())
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))$board

  # The classes of the plugins that hold state leave the classes of the
  # blocks, by whose schemas R writes each block's state, as they are
  expect_identical(
    res$blocks$a$state,
    read_json_strictly('{ "by": ["Time"] }')
  )
  expect_identical(
    res$plugins[["blockr.test"]][["grid_plugin"]]$state,
    read_json_strictly('{ "cols": "a" }')
  )
})

test_that("writing a board reads each block's class and registers none", {

  local_declared(block_registry)

  cls <- outside_class(
    "note_block",
    function(text = "") bbquote(.(text)),
    withr::local_tempdir()
  )

  new_note_block <- block_constructor(cls)

  res <- blockr_ser(new_board(c(a = new_note_block("Hi"))))$board

  expect_identical(
    res$blocks$a$registry_id,
    list(package = NULL, id = "note_block")
  )
  expect_false(lists_block("note_block"))

  # The block's own class gives the version and the schema of its state, not
  # the class that the block registry holds under the block's registry id
  register_block(new_note_block, "Notes", "Free text")

  newer <- outside_class(
    "note_block",
    function(tags = character()) bbquote(.(tags)),
    withr::local_tempdir(),
    schema = '{
      "type": "object",
      "properties": {
        "tags": { "type": "array", "items": { "type": "string" } }
      }
    }',
    version = 2L
  )

  board <- new_board(c(a = block_constructor(newer)(tags = "x")))
  res <- read_json_strictly(encode_message(blockr_ser(board)))$board

  expect_identical(
    res$blocks$a,
    read_json_strictly(
      '{
        "registry_id": { "package": null, "id": "note_block" },
        "version": 2,
        "state": { "tags": ["x"] },
        "name": "Note",
        "locked": null
      }'
    )
  )
})

test_that("a board that the format cannot hold fails as it is written", {

  local_declared(block_registry)

  dir <- withr::local_tempdir()

  cls <- outside_class("any_block", function(x = NULL) "NULL", dir)
  new_any_block <- block_constructor(cls)

  ser <- function(x) blockr_ser(new_board(c(a = new_any_block(x))))

  values <- list(
    list(function() 1, "a function"),
    list(list(fun = mean), "a function"),
    list(factor("a"), "a value of class factor"),
    list(data.frame(a = 1), "a value of class data.frame"),
    list(new.env(), "a value of type environment"),
    list(quote(x), "a value of type symbol"),
    list(matrix(1:4, 2L), "a value with the attribute dim")
  )

  for (value in values) {
    expect_error(
      ser(value[[1L]]),
      paste0("The state of block \"Any\" holds ", value[[2L]]),
      class = "board_value_invalid"
    )
  }

  # A named vector is written as an object, as R decodes one
  res <- ser(c(a = "x", b = "y"))

  expect_identical(res$board$blocks$a$state$x, list(a = "x", b = "y"))

  expect_error(
    blockr_ser(new_board(options = new_n_rows_option(as.Date("2024-01-01")))),
    "The value of board option n_rows of blockr.core holds a value of class",
    class = "board_value_invalid"
  )

  notes <- plugin_ctor(function(fun = NULL) NULL, "notes_plugin")

  expect_error(
    blockr_ser(new_board(plugins = notes(identity))),
    "The state of the plugin of class notes_plugin of blockr.test holds a",
    class = "board_value_invalid"
  )
})

test_that("the board holds the board options the script gives, by schema", {

  board <- new_board(
    options = c(
      new_n_rows_option(5L),
      new_dark_mode_option()
    )
  )

  expect_identical(
    read_json_strictly(encode_message(blockr_ser(board)))$board$options,
    read_json_strictly(
      '{ "blockr.core": { "n_rows": { "value": 5, "version": 1 } } }'
    )
  )

  # Core puts the schema of each of its board options beside its module
  for (id in c("n_rows", "dark_mode")) {
    expect_type(board_option_schema(pkg_id("blockr.core", id)), "list")
  }

  expect_identical(
    board_option_schema(pkg_id("blockr.core", "n_rows"))$type,
    "integer"
  )
})

test_that("a plugin's state is written by the schema of its class", {

  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "js"))

  writeLines(
    '{
      "type": "object",
      "properties": {
        "notes": {
          "type": "object",
          "additionalProperties": {
            "type": "object",
            "properties": {
              "text": { "type": "string" },
              "blocks": { "type": "array", "items": { "type": "string" } }
            }
          }
        },
        "flags": {
          "type": "object",
          "properties": {
            "starred": { "type": "array", "items": { "type": "string" } }
          }
        },
        "pinned": { "type": "string" }
      }
    }',
    file.path(dir, "js", "notes.schema.json")
  )

  writeLines(
    '{ "type": "array", "items": { "type": "string" } }',
    file.path(dir, "js", "tags.schema.json")
  )

  # The files of blockr.test, and none of core's
  local_mocked_bindings(
    package_file = function(path, package) {
      path <- file.path(dir, path)
      if (identical(package, "blockr.test") && file.exists(path)) path else ""
    }
  )

  local_versions(blockr.test = "0.1.0")

  notes <- plugin_ctor(
    function(notes = list(), flags = list(), pinned = "", counts = list()) NULL,
    "notes_plugin"
  )
  grid <- plugin_ctor(function(cols = "a") NULL, "grid_plugin")

  # The package lists the classes and the board option, each with the module
  # beside which it ships the schema, but for the grid's, which has none, and
  # gives the board option version 2
  local_listing(
    "blockr.test",
    list(options = list(tags = list(module = "js/tags.js", version = 2L)))
  )
  local_plugin_classes(
    Notes = notes,
    Grid = grid,
    modules = list(Notes = "js/notes.js", Grid = "js/grid.js")
  )

  board <- new_board(
    options = option_ctor("tags")("draft"),
    plugins = list(
      notes(
        notes = list(n1 = list(text = "To check", blocks = "a"), n2 = list()),
        flags = list(starred = "a", note = "x"),
        pinned = "n1"
      ),
      grid()
    ),
    id = "grid"
  )

  # A plugin's state is written under its class's package and then its class's
  # id, with the version of the class's state, by the schema of the class's
  # state, what the schema leaves out keeps the shape that R's writer gives it,
  # and the state of a class that no package gives a schema is bare, while a
  # board option's value is shaped by its schema before it is recorded with its
  # version
  expect_identical(
    read_json_strictly(encode_message(blockr_ser(board)))$board,
    read_json_strictly(
      '{
        "id": "grid",
        "name": "Grid",
        "blocks": {},
        "links": {},
        "stacks": {},
        "options": {
          "blockr.test": { "tags": { "value": ["draft"], "version": 2 } }
        },
        "plugins": {
          "blockr.test": {
            "notes_plugin": {
              "state": {
                "notes": {
                  "n1": { "text": "To check", "blocks": ["a"] },
                  "n2": {}
                },
                "flags": { "starred": ["a"], "note": "x" },
                "pinned": "n1",
                "counts": []
              },
              "version": 1
            },
            "grid_plugin": { "state": { "cols": "a" }, "version": 1 }
          }
        }
      }'
    )
  )

  # The empty values of a plugin's state keep the shapes of its schema
  res <- blockr_ser(new_board(plugins = notes()))
  res <- read_json_strictly(encode_message(res))

  expect_identical(
    res$board$plugins[["blockr.test"]][["notes_plugin"]]$state,
    read_json_strictly(
      '{ "notes": {}, "flags": {}, "pinned": "", "counts": [] }'
    )
  )

  # R writes nothing for a plugin whose constructor gives it no state, and
  # records neither the version of its class nor its package
  empty <- plugin_ctor(function() NULL, "empty_plugin")
  res <- blockr_ser(new_board(plugins = list(empty(), grid())))

  expect_named(res$board$plugins, "blockr.test")
  expect_named(res$board$plugins[["blockr.test"]], "grid_plugin")

  res <- blockr_ser(new_board(plugins = empty()))

  expect_identical(res$board$plugins, set_names(list(), character()))
  expect_false("blockr.test" %in% names(res$packages))
})

test_that("R finds a schema beside the module that a package lists", {

  dirs <- list(
    blockr.one = withr::local_tempdir(),
    blockr.two = withr::local_tempdir()
  )

  for (dir in dirs) {
    dir.create(file.path(dir, "js"))
  }

  writeLines(
    '{ "properties": { "views": { "type": "array" } } }',
    file.path(dirs$blockr.one, "js", "views.schema.json")
  )

  writeLines(
    '{ "type": "array" }',
    file.path(dirs$blockr.two, "js", "tags.schema.json")
  )

  local_mocked_bindings(
    package_file = function(path, package) {
      dir <- dirs[[coal(package, "")]]
      path <- if (is.null(dir)) "" else file.path(dir, path)
      if (nzchar(path) && file.exists(path)) path else ""
    }
  )

  local_versions(
    blockr.one = "0.1.0",
    blockr.two = "0.1.0",
    blockr.three = "0.1.0"
  )

  views <- plugin_ctor(
    function(views = "main") NULL,
    "views_plugin",
    "blockr.one"
  )

  # A class of the same name from a package that ships no schema
  other <- plugin_ctor(
    function(views = "main") NULL,
    "views_plugin",
    "blockr.three"
  )

  local_plugin_classes(
    Views = views,
    Other = other,
    modules = list(Views = "js/views.js", Other = "js/views.js")
  )

  # The board option tags of blockr.two, and one of the same ID of blockr.three,
  # which lists none
  local_listing(
    "blockr.two",
    list(options = list(tags = list(module = "js/tags.js")))
  )

  board <- new_board(
    options = c(
      option_ctor("tags", "blockr.two")("draft"),
      option_ctor("tags", "blockr.three")("draft")
    ),
    plugins = list(views(), other())
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))$board

  expect_identical(
    res$plugins[["blockr.one"]][["views_plugin"]]$state,
    read_json_strictly('{ "views": ["main"] }')
  )
  expect_identical(
    res$plugins[["blockr.three"]][["views_plugin"]]$state,
    read_json_strictly('{ "views": "main" }')
  )

  # A board option's schema is the one beside the module that its package
  # lists for it, so the value of the board option of the same ID of a package
  # that lists none is bare
  expect_identical(
    res$options,
    read_json_strictly(
      '{
        "blockr.two": { "tags": { "value": ["draft"], "version": 1 } },
        "blockr.three": { "tags": { "value": "draft", "version": 1 } }
      }'
    )
  )
})

test_that("a JSON board records the package and version of each plugin class", {

  local_versions(blockr.one = "1.2.0", blockr.two = "0.3.0")
  local_plugin_version("dag_plugin", 3L, "blockr.one")

  core <- as.character(pkg_version("blockr.core"))

  dag <- plugin_ctor(
    function(positions = list()) NULL,
    "dag_plugin",
    "blockr.one"
  )
  md <- plugin_ctor(function(content = "") NULL, "md_plugin", "blockr.two")

  board <- new_board(
    c(a = new_dataset_block()),
    plugins = list(dag(), md())
  )

  res <- blockr_ser(board)

  # The package of each plugin's class, beside that of each block's class
  expect_identical(
    res$packages,
    list(blockr.core = core, blockr.one = "1.2.0", blockr.two = "0.3.0")
  )

  # The version of each plugin class, beside the state of its plugin, which is
  # 1 for a class without a method of plugin_version()
  expect_identical(
    res$board$plugins[["blockr.one"]][["dag_plugin"]]$version,
    3L
  )
  expect_identical(res$board$plugins[["blockr.two"]][["md_plugin"]]$version, 1L)

  # The package of a block's class is the one that its registry id holds, and
  # that of a class that an app script defines is none
  blocks <- list(
    a = list(registry_id = list(package = "blockr.two", id = "tag_block")),
    b = list(registry_id = list(package = NULL, id = "note_block"))
  )

  plugins <- list(blockr.one = list(dag_plugin = list(positions = list())))

  expect_identical(
    board_packages(list(blocks = blocks, plugins = plugins)),
    list(blockr.one = "1.2.0", blockr.two = "0.3.0")
  )
})

test_that("a JSON board records the package of each board option", {

  local_versions(blockr.two = "0.3.0")

  local_listing(
    "blockr.two",
    list(options = list(tags = list(module = "js/tags.js")))
  )

  # The board option tags of blockr.two, and one of core's that no package
  # lists
  board <- new_board(
    options = c(
      option_ctor("tags", "blockr.two")("draft"),
      new_board_option("unlisted", 1L)
    )
  )

  res <- read_json_strictly(encode_message(blockr_ser(board)))

  # Each value under its package, which is among the board's packages, and a
  # board option that no package lists at version 1
  expect_identical(
    res$board$options,
    read_json_strictly(
      '{
        "blockr.two": { "tags": { "value": "draft", "version": 1 } },
        "blockr.core": { "unlisted": { "value": 1, "version": 1 } }
      }'
    )
  )
  expect_identical(
    res$packages,
    list(
      blockr.core = as.character(pkg_version("blockr.core")),
      blockr.two = "0.3.0"
    )
  )

  # R reads no listing for a board that holds no board option
  local_mocked_bindings(app_options = function() stop("R read the listings."))

  expect_identical(
    read_json_strictly(encode_message(blockr_ser(new_board(id = "empty"))))$
      board$options,
    read_json_strictly("{}")
  )
})

test_that("a board's parts are written by their methods", {

  expect_identical(
    blockr_ser(new_link("a", "b", "x")),
    list(from = "a", to = "b", input = "x")
  )

  expect_identical(
    blockr_ser(new_stack(c("a", "b"), "Input")),
    list(name = "Input", blocks = c("a", "b"), color = NA_character_)
  )

  expect_identical(
    blockr_ser(new_stack("a", "Input", color = "#66c2a5")),
    list(name = "Input", blocks = "a", color = "#66c2a5")
  )

  expect_identical(
    blockr_ser(links(ab = new_link("a", "b"), bc = new_link("b", "c"))),
    list(
      ab = list(from = "a", to = "b", input = ""),
      bc = list(from = "b", to = "c", input = "")
    )
  )

  expect_identical(blockr_ser(new_n_rows_option(5L)), 5L)
  expect_identical(blockr_ser(list(a = 1L)), list(a = 1L))

  notes <- plugin_ctor(function(text = "") NULL, "notes_plugin")

  expect_identical(
    blockr_ser(notes("To do")),
    list(state = list(text = "To do"), version = 1L)
  )
})
