test_that("a board option holds its ID and the value a script gives", {

  opt <- new_board_option("test", "test")

  expect_true(is_board_option(opt))
  expect_s3_class(opt, "board_option", exact = TRUE)
  expect_identical(validate_board_option(opt), opt)
  expect_identical(as_board_option(opt), opt)
  expect_identical(board_option_id(opt), pkg_id("blockr.core", "test"))
  expect_identical(board_option_value(opt), "test")

  expect_snapshot(opt)

  expect_error(
    new_board_option(1L, "test"),
    class = "board_option_component_id_invalid"
  )

  expect_error(
    new_board_option("", "test"),
    class = "board_option_component_id_invalid"
  )

  expect_error(
    validate_board_option(list()),
    class = "board_option_inheritance_invalid"
  )

  expect_error(
    validate_board_option(structure(list(), id = 1L, class = "board_option")),
    class = "board_option_component_id_invalid"
  )

  # A board option's ID names the package that lists it
  expect_error(
    validate_board_option(
      structure(list(), id = pkg_id(NULL, "test"), class = "board_option")
    ),
    class = "board_option_component_id_invalid"
  )

  for (getter in list(board_option_id, board_option_value,
                      has_board_option_value)) {
    expect_error(getter(list()), class = "board_option_inheritance_invalid")
  }
})

test_that("a board option's package is that of its constructor", {

  ns <- list2env(
    list(.packageName = "blockr.test"),
    parent = asNamespace("blockr.core")
  )
  new_grid_gap_option <- function(value) new_board_option("grid_gap", value)
  environment(new_grid_gap_option) <- ns

  expect_identical(
    board_option_id(new_grid_gap_option(4L)),
    pkg_id("blockr.test", "grid_gap")
  )

  # Two packages may each list a board option of one ID
  new_other_gap_option <- option_ctor("grid_gap", "blockr.other")

  expect_identical(
    board_option_id(new_other_gap_option(4L)),
    pkg_id("blockr.other", "grid_gap")
  )

  # A caller outside a package names the package that lists the board option
  outside <- function(value, ...) new_board_option("grid_gap", value, ...)
  environment(outside) <- globalenv()

  expect_identical(
    board_option_id(outside(4L, package = "blockr.other")),
    pkg_id("blockr.other", "grid_gap")
  )

  expect_error(outside(4L), class = "board_option_package_missing")

  for (package in list("", NA_character_, c("a", "b"), 1L)) {
    expect_error(
      outside(4L, package = package),
      class = "board_option_package_invalid"
    )
  }
})

test_that("a board option made without a value has none", {

  opt <- new_board_option("test")

  expect_false(has_board_option_value(opt))
  expect_null(board_option_value(opt))
  expect_identical(format(opt), "test of blockr.core: <unset>")

  # A value of `NULL` is a value, which JSON writes as null
  opt <- new_board_option("test", NULL)

  expect_true(has_board_option_value(opt))
  expect_null(board_option_value(opt))
})

test_that("a board option prints a value of length 0", {

  expect_identical(
    format(new_board_option("test", NULL)),
    "test of blockr.core: NULL"
  )
  expect_identical(
    format(new_board_option("test", list())),
    "test of blockr.core: list()"
  )
})

test_that("a board option prints a nested value on one line", {

  opt <- new_board_option("test", list(a = 1:6, b = list("x", NULL)))

  expect_identical(
    format(opt),
    "test of blockr.core: {a: [1, 2, 3, 4, 5, ...], b: [x, NULL]}"
  )
})

test_that("core's board options take their value alone and compute nothing", {

  ctors <- list(
    n_rows = new_n_rows_option,
    dark_mode = new_dark_mode_option
  )

  withr::local_options(
    blockr.n_rows = 10L,
    blockr.dark_mode = "dark"
  )

  for (id in names(ctors)) {

    opt <- ctors[[id]]()

    expect_identical(board_option_id(opt), pkg_id("blockr.core", id))
    expect_false(has_board_option_value(opt), info = id)
  }

  # The board option `dark_mode` keeps its value with the user, in the
  # browser, so its constructor takes none
  expect_identical(names(formals(new_n_rows_option)), "value")
  expect_null(formals(new_dark_mode_option))

  # The definitions in the client check a value, and R does not
  expect_identical(board_option_value(new_n_rows_option(-1L)), -1L)
})

test_that("a board option has a compact str_value()", {

  opt <- new_n_rows_option(10L)

  expect_identical(str_value(opt), "n_rows of blockr.core: 10")
  expect_identical(str_value(opt), format(opt))

  expect_identical(capture.output(str(opt)), " n_rows of blockr.core: 10")
})
