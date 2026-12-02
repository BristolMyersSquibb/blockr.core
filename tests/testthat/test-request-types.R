test_that("R finds a board option's request by its package and its ID", {

  # The board options of an app, by package and then by ID, as R reads them
  # from the listings
  options <- list(
    blockr.io = list(
      data_dir = list(requests = list(list_dir = function(path = ".") path))
    ),
    blockr.other = list(data_dir = list(requests = list()))
  )

  read <- function(pkg) {
    structure(
      list(
        option = pkg_id(pkg, "data_dir"),
        name = "list_dir",
        args = list(path = "~")
      ),
      class = c("option_request", "request")
    )
  }

  call <- request_call(read("blockr.io"), list(), options = options)

  expect_identical(do.call(call$fun, call$args), "~")

  # Another package's board option of the same ID has requests of its own
  expect_error(
    request_call(read("blockr.other"), list(), options = options),
    "Board option data_dir of blockr.other has no request list_dir.",
    fixed = TRUE,
    class = "option_request_unknown"
  )
})

test_that("R binds what it passes a request itself", {

  fun <- function(path, reads) list(path, reads)
  bind <- function(fun, args, bound) {
    request_call_args(fun, "r", args, bound, c("reads", "file"), "invalid")
  }

  expect_identical(
    bind(fun, list(path = "~"), list(reads = list())),
    list(reads = list(), path = "~")
  )

  expect_error(bind(fun, list(reads = 1), list(reads = list())),
               class = "invalid")
  expect_error(bind(fun, list(file = 1), list()), class = "invalid")
  expect_error(bind(fun, list(other = 1), list()), class = "invalid")

  dots <- function(...) list(...)

  expect_identical(
    bind(dots, list(other = 1), list(file = "f")),
    list(other = 1)
  )
})
