test_that("registry", {

  local_block_registry()

  entry <- register_block(new_class_head_block, "Head", "First rows",
                          category = "transform")

  expect_s3_class(entry, "block_registry_entry")
  expect_null(entry$package)
  expect_identical(entry$id, "head_block")
  expect_true(lists_block("head_block"))
  expect_identical(get_registry_entry(pkg_id(NULL, "head_block")), entry)

  expect_identical(entry$block_class, head_class)
  expect_identical(entry$inputs, "data")
  expect_identical(entry$state, list(n = 6L, direction = "head"))
  expect_null(entry$schema)
  expect_identical(
    entry$requests,
    list(
      n_max = list(inputs = "data", state_args = character(),
                   options = list(), volatile = FALSE, action = FALSE,
                   file = NULL)
    )
  )

  expect_identical(
    registry_id_from_block(new_class_head_block()),
    list(package = NULL, id = "head_block")
  )
  expect_identical(
    registry_id_from_block(head_class),
    list(package = NULL, id = "head_block")
  )

  # The class gives the id, whether or not the block registry holds it
  expect_identical(
    registry_id_from_block(new_class_merge_block()),
    list(package = NULL, id = "merge_block")
  )
  expect_identical(
    registry_id_from_block(new_static_block()),
    list(package = "blockr.core", id = "static_block")
  )

  expect_error(registry_id_from_block(list()), class = "block_class_invalid")

  blk <- create_block("head_block", n = 2L)

  expect_identical(block_state(blk), list(n = 2L, direction = "head"))

  expect_error(
    register_block(new_class_head_block, "Head", "First rows"),
    class = "block_already_in_registry",
    regexp = "overwrite = TRUE"
  )

  expect_s3_class(
    register_block(new_class_head_block, "Head", "Last rows",
                   overwrite = TRUE),
    "block_registry_entry"
  )

  expect_identical(
    get_registry_entry(pkg_id(NULL, "head_block"))$description,
    "Last rows"
  )

  expect_error(
    register_block(function() NULL, "Head", "First rows"),
    class = "block_constructor_invalid"
  )

  expect_error(
    register_block(1, "Head", "First rows"),
    class = "block_constructor_invalid"
  )

  # A constructor is given as itself, never by name
  expect_error(
    register_block("new_class_head_block", "Head", "First rows"),
    class = "block_constructor_invalid"
  )

  expect_error(
    register_block(new_class_merge_block, "Merge", "Merge", category = 1),
    class = "block_category_invalid"
  )

  rlang::reset_warning_verbosity("block_category_test_discouraged")

  expect_warning(
    register_block(new_class_merge_block, "Merge", "Merge", category = "test"),
    class = "block_category_discouraged"
  )

  rlang::reset_warning_verbosity("block_icon_cloud-arrow-up-fill_discouraged")

  expect_warning(
    register_block(new_class_merge_block, "Merge", "Merge",
                   icon = "cloud-arrow-up-fill", overwrite = TRUE),
    class = "block_icon_fill_discouraged"
  )

  expect_error(
    register_block(new_class_merge_block, "Merge", "Merge", icon = "test",
                   overwrite = TRUE),
    class = "block_icon_invalid"
  )

  expect_error(
    register_block(new_class_merge_block, "Merge", "Merge", icon = 1,
                   overwrite = TRUE),
    class = "block_icon_invalid"
  )

  unregister_blocks(registry_id_from_block(new_class_head_block()))

  expect_false(lists_block("head_block"))
  expect_identical(
    registry_id_from_block(new_class_head_block()),
    list(package = NULL, id = "head_block")
  )

  expect_error(create_block("head_block"), class = "registry_id_unknown")
  expect_error(create_block(1), class = "registry_id_unknown")
  expect_error(
    create_block("head_block", package = "blockr.absent"),
    "under the registry id head_block of blockr.absent",
    class = "registry_id_unknown"
  )

  icon <- default_icon(default_category())

  expect_type(icon, "character")
  expect_length(icon, 1L)

  expect_error(default_icon(1), class = "block_category_invalid")
})

test_that("registration lets bsicons validate icon names", {

  local_block_registry()

  for (icon in c("arrow up", "Table", "Database", "file earmark")) {
    expect_s3_class(
      register_block(
        new_class_merge_block,
        "Merge",
        "Merge",
        icon = icon,
        overwrite = TRUE
      ),
      "block_registry_entry"
    )
  }

  expect_error(
    register_block(
      new_class_merge_block,
      "Merge",
      "Merge",
      icon = "arow-up",
      overwrite = TRUE
    ),
    "arrow-up",
    fixed = TRUE,
    class = "block_icon_invalid"
  )

  for (icon in c("star fill", "Star-Fill")) {
    rlang::reset_warning_verbosity(
      paste0("block_icon_", icon, "_discouraged")
    )
    expect_warning(
      register_block(
        new_class_merge_block,
        "Merge",
        "Merge",
        icon = icon,
        overwrite = TRUE
      ),
      class = "block_icon_fill_discouraged"
    )
  }
})

test_that("a block class's registry id comes from the class alone", {

  local_declared(block_registry)
  empty_block_registry()

  expr <- function(n = 1L) bbquote(seq_len(.(n)))
  ui <- js_module("count-block.js", package = NULL)

  pkg <- test_block_class("count_block", expr = expr, ui = ui,
                          package = "blockr.pkg")
  script <- test_block_class("count_block", expr = expr, ui = ui)

  expect_identical(pkg$package, "blockr.pkg")
  expect_null(script$package)

  # The package that defines the class is part of its registry id, so a class
  # of one id gives another registry id in each package, and one without a
  # package outside a package
  expect_identical(
    registry_id_from_block(pkg),
    list(package = "blockr.pkg", id = "count_block")
  )
  expect_identical(
    registry_id_from_block(script),
    list(package = NULL, id = "count_block")
  )

  entry <- register_block(block_constructor(pkg), "Count", "Counts up")

  expect_identical(entry$package, "blockr.pkg")
  expect_identical(entry$id, "count_block")

  # Another constructor of the class takes the same id, whatever its name
  new_counter_block <- block_constructor(pkg)

  expect_error(
    register_block(new_counter_block, "Counter", "Counts up"),
    class = "block_already_in_registry"
  )

  script_entry <- register_block(block_constructor(script), "Count", "Up")

  expect_null(script_entry$package)
  expect_identical(script_entry$id, "count_block")

  # Both registry ids name a class of their own, whose ids may hold a `-`,
  # since no part of a registry id is read out of another
  dashed <- test_block_class("count-block", expr = expr, ui = ui,
                             package = "blockr.pkg")
  register_block(block_constructor(dashed), "Dashed", "Counts up")

  expect_identical(
    list_blocks(),
    data.frame(
      package = c("blockr.pkg", "blockr.pkg", NA),
      id = c("count-block", "count_block", "count_block")
    )
  )
})

test_that("a package's constructors give one registry id each", {

  expr <- function() bbquote(NULL)
  ui <- js_module("note-block.js", package = NULL)

  note <- test_block_class("note_block", expr = expr, ui = ui,
                           package = "blockr.pkg")
  again <- test_block_class("note_block", expr = expr, ui = ui,
                            package = "blockr.pkg")
  memo <- test_block_class("memo_block", expr = expr, ui = ui,
                           package = "blockr.pkg")

  expect_null(
    check_package_registry_ids(
      list(new_note_block = block_constructor(note),
           new_memo_block = block_constructor(memo)),
      "blockr.pkg"
    )
  )

  expect_error(
    check_package_registry_ids(
      list(new_note_block = block_constructor(note),
           new_memo_block = block_constructor(memo),
           new_text_block = block_constructor(again)),
      "blockr.pkg"
    ),
    class = "package_blocks_invalid",
    regexp = "new_note_block and new_text_block.+note_block of blockr.pkg"
  )
})

test_that("registration reads the schema the module ships", {

  dir <- withr::local_tempdir()

  writeLines("export default {};", file.path(dir, "head.js"))
  writeLines(
    paste(
      '{"type": "object", "properties": {"n": {"type": "integer"}},',
      '"required": ["n"]}'
    ),
    file.path(dir, "head.schema.json")
  )

  cls <- test_block_class(
    "schema_block",
    inputs = "data",
    expr = function(n = 6L) bbquote(utils::head(.(data), n = .(n))),
    ui = js_module(file.path(dir, "head.js"), package = NULL)
  )

  local_block_registry()

  entry <- register_block(block_constructor(cls), "Schema", "With a schema")

  expect_identical(
    entry$schema,
    list(
      type = "object",
      properties = list(n = list(type = "integer")),
      required = I("n")
    )
  )

  expect_identical(
    unclass(encode_message(entry$schema)),
    '{"type":"object","properties":{"n":{"type":"integer"}},"required":["n"]}'
  )

  writeLines(
    '{"type": "object", "properties": {"m": {"type": "integer"}}}',
    file.path(dir, "head.schema.json")
  )

  expect_error(
    register_block(block_constructor(cls), "Schema", "With a schema",
                   overwrite = TRUE),
    class = "block_schema_invalid"
  )
})

test_that("a registry entry's board options are those its requests read", {

  cls <- test_block_class(
    "opts_block",
    inputs = "data",
    expr = function() bbquote(.(data)),
    ui = js_module("opts.js"),
    requests = list(
      page = new_block_request(
        function(data, rows) utils::head(data, rows),
        options = list(rows = new_n_rows_option)
      )
    )
  )

  local_block_registry()

  entry <- register_block(block_constructor(cls), "Opts", "With options")

  expect_identical(
    entry$requests$page$options,
    list(rows = pkg_id("blockr.core", "n_rows"))
  )
  expect_identical(
    lapply(board_options(entry), board_option_id),
    core_option_ids("n_rows")
  )

  expect_identical(
    run_block_request(pkg_id(NULL, "opts_block"), "page",
                      list(data = datasets::iris),
                      options = core_options(n_rows = 2L)),
    utils::head(datasets::iris, 2L)
  )
})

test_that("registry entries print", {

  local_block_registry()

  expect_snapshot(
    print(register_block(new_class_head_block, "Head", "First rows"))
  )
})

test_that("loading core registers none of its block classes", {

  local_empty_declarations()

  # The load hook declares core's modules again.
  .onLoad("", "blockr.core")

  expect_identical(list_blocks(), block_rows())
})

test_that("available_blocks() lists the classes of the available packages", {

  rows <- available_blocks()

  expect_s3_class(rows, "data.frame")
  expect_named(rows, c("package", "id"))

  core <- rows[rows[["package"]] == "blockr.core", ]

  expect_setequal(
    core[["id"]],
    c("csv_block", "dataset_block", "filebrowser_block", "fixed_block",
      "glue_block", "head_block", "merge_block", "rbind_block",
      "scatter_block", "static_block", "subset_block", "upload_block")
  )
})

test_that("an app offers the block classes that `blocks` gives", {

  local_declared(block_registry)
  unregister_blocks()

  ids <- c(
    "csv_block", "dataset_block", "filebrowser_block", "fixed_block",
    "glue_block", "head_block", "merge_block", "rbind_block",
    "scatter_block", "static_block", "subset_block", "upload_block"
  )

  registry <- app_block_registry(core_block_rows())

  expect_identical(
    registry_rows(registry),
    data.frame(package = "blockr.core", id = ids)
  )

  entries <- set_names(registry_entries(registry), ids)

  expect_identical(
    unique(chr_xtr(lst_xtr(entries, "block_class"), "package")),
    "blockr.core"
  )

  head <- entries[["head_block"]]

  expect_identical(head[["block_class"]], head_block)
  expect_identical(
    rlang::obj_address(head[["block_class"]]),
    rlang::obj_address(get("head_block", envir = asNamespace("blockr.core")))
  )
  expect_identical(head[["state"]], list(n = 6L, direction = "head"))

  # The schema that the module ships describes each state arg, as the JSDoc
  # comments of the module's state type give them
  expect_identical(
    lst_xtr(head[["schema"]][["properties"]], "description"),
    list(
      n = "Number of rows to keep.",
      direction = "Row end to keep, either head (first) or tail (last)."
    )
  )

  # Core lists its static and fixed blocks as it lists its other classes, with
  # the name and the description that their registration gives
  static <- entries[["static_block"]]

  expect_identical(static[["name"]], "static block")
  expect_identical(static[["description"]], "Evaluate an R expression")
  expect_identical(static[["category"]], "input")
  expect_identical(entries[["fixed_block"]][["category"]], "transform")

  # Each app holds a registry of its own, and the block registry of the
  # process none of its classes
  expect_identical(nrow(list_blocks()), 0L)

  # Rows narrow them, whatever else they hold, while the classes that the
  # script registers in the block registry of the process join them
  register_block(new_class_head_block, "Head", "First rows")

  rows <- core_block_rows()
  rows <- rows[rows[["id"]] %in% c("dataset_block", "head_block"), ]

  expect_identical(
    registry_rows(app_block_registry(rbind(rows, rows))),
    data.frame(
      package = c("blockr.core", "blockr.core", NA),
      id = c("dataset_block", "head_block", "head_block")
    )
  )
  expect_identical(
    list_blocks(),
    data.frame(package = NA_character_, id = "head_block")
  )

  # A class that the script registers under the registry id of a row's class
  # takes that class's place
  register_block(new_head_block, "First rows", "The script's head block")

  core_head <- pkg_id("blockr.core", "head_block")

  expect_identical(
    get_registry_entry(core_head, app_block_registry(rows)),
    get_registry_entry(core_head)
  )

  # Only where the rows hold that class, as for a class that its package lists,
  # and the class stays one row of `available_blocks()`
  expect_null(
    registry_entry(
      core_head,
      app_block_registry(rows[rows[["id"]] != "head_block", ])
    )
  )

  head <- data.frame(package = "blockr.core", id = "head_block")
  expect_identical(nrow(merge(available_blocks(), head)), 1L)

  unregister_blocks(head)

  # A YAML file lists packages, each with the ids of its classes to offer, or
  # alone for all of them, and a package that it leaves out offers nothing
  file <- withr::local_tempfile(fileext = ".yml")

  writeLines(c("- blockr.core:", "  - glue_block"), file)

  expect_identical(
    registry_rows(app_block_registry(file)),
    data.frame(
      package = c("blockr.core", NA),
      id = c("glue_block", "head_block")
    )
  )

  writeLines("- blockr.core", file)

  expect_identical(
    registry_rows(app_block_registry(file)),
    data.frame(
      package = c(rep("blockr.core", length(ids)), NA),
      id = c(ids, "head_block")
    )
  )

  writeLines(character(), file)

  expect_identical(
    registry_rows(app_block_registry(file)),
    data.frame(package = NA_character_, id = "head_block")
  )
})

test_that("a block class that no available package lists stops the app", {

  expect_error(
    app_block_registry(
      data.frame(package = c("blockr.absent", "blockr.gone"), id = "x_block")
    ),
    paste0(
      "Packages blockr.absent and blockr.gone, whose block classes the app ",
      "offers, are not available (see `available_blocks()`)."
    ),
    fixed = TRUE,
    class = "block_classes_unavailable"
  )

  expect_error(
    app_block_registry(
      data.frame(package = "blockr.core", id = c("no_block", "head_block"))
    ),
    paste0(
      "The app offers block class no_block of blockr.core, which its package ",
      "does not list."
    ),
    fixed = TRUE,
    class = "block_classes_unknown"
  )

  file <- withr::local_tempfile(fileext = ".yml")

  writeLines(c("- blockr.core", "- blockr.absent"), file)
  expect_error(app_block_registry(file), class = "block_classes_unavailable")

  writeLines(c("- blockr.core:", "  - no_block"), file)
  expect_error(app_block_registry(file), class = "block_classes_unknown")

  # A file that lists no packages, as a map, and one that holds no YAML
  for (lines in list("blockr.core: head_block", "- [")) {
    writeLines(lines, file)
    expect_error(app_block_registry(file), class = "block_classes_invalid")
  }

  # A string is a path, so that a package's name gives no file
  invalid <- list(
    NULL, "blockr.core", NA_character_, 1L,
    list(package = "blockr.core", id = "head_block"),
    data.frame(package = "blockr.core"),
    data.frame(package = NA_character_, id = "head_block"),
    data.frame(package = "blockr.core", id = 1L)
  )

  for (x in invalid) {
    expect_error(app_block_registry(x), class = "block_classes_invalid")
  }
})

test_that("an app offers the classes of a package that load_all() loads", {

  local_load_all_package()

  rows <- available_blocks()
  probe <- rows[rows[["package"]] == "regprobe", ]

  expect_identical(probe[["id"]], "probe_block")

  expect_identical(
    get_registry_entry(
      pkg_id("regprobe", "probe_block"),
      app_block_registry(probe)
    )$name,
    "Probe"
  )
})

test_that("an app offers the classes that a package registers as it loads", {

  local_declared(block_registry)
  local_load_all_package(registers = TRUE)

  probe <- data.frame(package = "regprobe", id = "probe_block")

  # The package ships no file, so the block registry of the process alone
  # makes its class a row of `available_blocks()`
  expect_true(lists_block("probe_block", "regprobe"))
  expect_identical(nrow(merge(available_blocks(), probe)), 1L)

  # An app offers it where its rows hold it, as a class that a file lists
  id <- pkg_id("regprobe", "probe_block")

  expect_identical(
    get_registry_entry(id, app_block_registry(probe))$name,
    "Probe"
  )
  expect_null(registry_entry(id, app_block_registry(core_block_rows())))

  file <- withr::local_tempfile(fileext = ".yml")
  writeLines("- regprobe", file)

  expect_false(is.null(registry_entry(id, app_block_registry(file))))

  # An id that neither a file nor the process registry holds
  expect_error(
    app_block_registry(data.frame(package = "regprobe", id = "no_block")),
    class = "block_classes_unknown"
  )
})

test_that("an app's block registry reads the listings of its packages", {

  local_load_all_package()

  rows <- core_block_rows()
  read <- character()
  listing <- package_listing

  local_mocked_bindings(
    package_listing = function(pkg) {
      read <<- c(read, pkg)
      listing(pkg)
    },
    read_blocks_yml = function(pkg) stop("R reads no blocks.yml here")
  )

  # As R registers the package's classes, and no listing of a package that the
  # app does not offer, such as regprobe, while each package read its
  # blocks.yml as it loaded
  app_block_registry(rows)
  expect_identical(read, "blockr.core")

  file <- withr::local_tempfile(fileext = ".yml")
  writeLines("- blockr.core", file)

  read <- character()
  app_block_registry(file)
  expect_identical(read, "blockr.core")
})

test_that("a listing of block classes that R cannot read stops the app", {

  probe <- data.frame(package = "blockr.probe", id = "probe_block")

  # As the roclet of an older blockr.core writes them, without ids
  local_listing(
    "blockr.probe",
    list(
      blocks = list(
        new_probe_block = list(
          name = "Probe",
          description = "Probes",
          category = "input"
        )
      )
    )
  )

  msg <- paste0(
    "Package blockr.probe lists block classes in its `._BLOCKR_MODULES_` ",
    "with registry metadata that R cannot read. Its entry for ",
    "new_probe_block lacks `id`. Each entry needs `id`, `name`, ",
    "`description` and `category`, each a string, as the block registration ",
    "roclet writes them. The block registration roclet of this version of ",
    "blockr.core writes the `id` of each class, which older versions leave ",
    "out, so rebuilding the package's documentation, as ",
    "`devtools::document()` does, adds it."
  )

  expect_error(
    available_blocks(),
    msg,
    fixed = TRUE,
    class = "package_blocks_entry_invalid"
  )
  expect_error(
    app_block_registry(probe),
    msg,
    fixed = TRUE,
    class = "package_listing_invalid"
  )

  # As a listing written by hand might give them, with each fault of each
  # entry, while register_block() checks the other fields as for any class
  local_listing(
    "blockr.probe",
    list(
      blocks = list(
        new_probe_block = list(
          id = "probe_block",
          name = 1L,
          description = "Probes",
          keywords = list(1L, 2L)
        ),
        new_other_block = "other"
      )
    )
  )

  err <- expect_error(
    available_blocks(),
    class = "package_blocks_entry_invalid"
  )

  faults <- c(
    "Its entry for new_probe_block lacks `category`.",
    paste(
      "Its entry for new_probe_block gives `name` as a value other than a",
      "non-empty string."
    ),
    "Its entry for new_other_block is no named list."
  )

  for (fault in faults) {
    expect_match(conditionMessage(err), fault, fixed = TRUE)
  }

  expect_no_match(conditionMessage(err), "keywords", fixed = TRUE)

  # Every entry here that is a named list gives an id
  expect_no_match(conditionMessage(err), "devtools::document()", fixed = TRUE)

  # Block classes that are no list by constructor
  local_listing("blockr.probe", list(blocks = list("new_probe_block")))

  expect_error(available_blocks(), class = "package_blocks_invalid")
  expect_error(app_block_registry(probe), class = "package_listing_invalid")
})

test_that("a package's blocks.yml that holds no YAML stops its load", {

  file <- file.path(local_load_all_package(), "inst", "registry", "blocks.yml")

  writeLines("new_probe_block: [", file)

  expect_error(
    read_blocks_yml("regprobe"),
    "The `inst/registry/blocks.yml` of package regprobe holds no YAML",
    fixed = TRUE,
    class = "package_blocks_yaml_invalid"
  )

  # A package that ships no such file lists no block classes
  expect_identical(read_blocks_yml("utils"), list())
})

test_that("core gives each suggested category a color of its own", {

  colors <- category_colors()

  expect_identical(names(colors), suggested_categories())
  expect_identical(colors[["input"]], "#0072b2")
  expect_identical(colors[["uncategorized"]], "#999999")
  expect_false(anyDuplicated(colors) > 0L)
})

test_that("the blockr option `category_colors` replaces colors and adds some", {

  withr::local_options(
    blockr.category_colors = c(input = "#1f77b4", `clinical data` = "#7b3294")
  )

  colors <- category_colors()

  # A category that core colors keeps its place, and one that core lacks
  # comes last.
  expect_identical(names(colors), c(suggested_categories(), "clinical data"))
  expect_identical(colors[["input"]], "#1f77b4")
  expect_identical(colors[["plot"]], "#e69f00")
  expect_identical(colors[["clinical data"]], "#7b3294")
})

test_that("the blockr option `category_colors` is a named vector of colors", {

  expected <- paste0(
    "The blockr option `category_colors` is expected to be a character ",
    "vector of colors, each named by the category that it colors"
  )

  for (value in list(
    "#1f77b4",
    c(input = NA_character_),
    c(input = ""),
    c(input = "#1f77b4", input = "#ff7f0e"),
    list(input = "#1f77b4"),
    structure(c(input = "#1f77b4"), class = "color")
  )) {
    withr::with_options(
      list(blockr.category_colors = value),
      expect_error(
        category_colors(),
        expected,
        fixed = TRUE,
        class = "category_colors_blockr_option_invalid"
      )
    )
  }

  # An environment variable gives a string without a name, so only an R
  # option sets the colors.
  withr::with_envvar(
    c(BLOCKR_CATEGORY_COLORS = "input=#1f77b4"),
    expect_error(
      category_colors(),
      "It got the string \"input=#1f77b4\".",
      fixed = TRUE,
      class = "category_colors_blockr_option_invalid"
    )
  )

  # R writes a color into the page as it is, so a color cannot end the rule
  # or the element that holds it.
  withr::with_options(
    list(blockr.category_colors = c(input = "red}", plot = "</style>")),
    expect_error(
      category_colors(),
      paste0(
        "The blockr option `category_colors` gives `input` and `plot` a ",
        "color that holds `}` or `<`."
      ),
      fixed = TRUE,
      class = "category_colors_blockr_option_unsafe"
    )
  )
})
