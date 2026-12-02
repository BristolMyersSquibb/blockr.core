test_that("board opts", {

  opts1 <- new_board_options(
    new_n_rows_option(),
    new_dark_mode_option()
  )

  ids <- function(x) chr_ply(lapply(x, board_option_id), pkg_id_label)

  expect_s3_class(opts1, "board_options")
  expect_length(opts1, 2L)
  expect_null(names(opts1))
  expect_identical(
    ids(opts1),
    c("n_rows of blockr.core", "dark_mode of blockr.core")
  )

  expect_s3_class(opts1[[1]], "board_option")
  expect_error(opts1[["n_rows"]])

  expect_error(
    new_board_options(new_n_rows_option(), new_n_rows_option()),
    class = "board_options_duplicated_ids"
  )

  opts2 <- c(new_board_option("zoom"), opts1)

  expect_s3_class(opts2, "board_options")
  expect_length(opts2, 3L)
  expect_identical(
    ids(opts2),
    paste(c("zoom", "n_rows", "dark_mode"), "of blockr.core")
  )

  opts3 <- c(opts1, new_board_option("zoom"))

  expect_s3_class(opts3, "board_options")
  expect_length(opts3, 3L)
  expect_identical(
    ids(opts3),
    paste(c("n_rows", "dark_mode", "zoom"), "of blockr.core")
  )

  # Two packages may each list a board option of one ID
  opts4 <- c(new_board_option("zoom"), option_ctor("zoom")())

  expect_length(opts4, 2L)
  expect_identical(ids(opts4), c("zoom of blockr.core", "zoom of blockr.test"))
})

test_that("board option values are those that a set holds", {

  opts <- new_board_options(
    new_n_rows_option(25L),
    new_dark_mode_option(),
    option_ctor("zoom")(2),
    new_board_option("zoom", NULL)
  )

  # By package and then by ID, with a value of `NULL` held as one
  expect_identical(
    board_option_values(opts),
    list(
      blockr.core = list(n_rows = 25L, zoom = NULL),
      blockr.test = list(zoom = 2)
    )
  )

  expect_identical(
    board_option_values(new_board_options(new_dark_mode_option())),
    set_names(list(), character())
  )

  expect_identical(
    board_option_values(new_board(options = new_n_rows_option(5L))),
    list(blockr.core = list(n_rows = 5L))
  )
})

test_that("a set of board options keeps the first for each ID", {

  opts <- combine_board_options(
    new_n_rows_option(25L),
    new_board_options(new_n_rows_option(5L), option_ctor("n_rows")(2L))
  )

  expect_identical(
    board_option_values(opts),
    list(
      blockr.core = list(n_rows = 25L),
      blockr.test = list(n_rows = 2L)
    )
  )
})

test_that("a board options container has a compact str_value()", {

  opts <- as_board_options(
    new_board(
      options = c(
        new_n_rows_option(25L),
        new_dark_mode_option()
      )
    )
  )

  res <- str_value(opts)
  lines <- strsplit(res, "\n")[[1L]]

  expect_length(res, 1L)
  expect_identical(lines[1L], "<board_options[2]>")
  expect_length(lines, 3L)
  expect_true(any(startsWith(lines[-1L], "  n_rows of blockr.core: ")))
  expect_true("  dark_mode of blockr.core: <unset>" %in% lines)

  expect_identical(str_value(new_board_options()), "<board_options[0]>")

  expect_identical(capture.output(str(opts))[1L], " <board_options[2]>")
})
