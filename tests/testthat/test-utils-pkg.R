test_that("pkg_id() makes an id, with NA as no package", {

  expect_identical(
    pkg_id("blockr.core", "head_block"),
    list(package = "blockr.core", id = "head_block")
  )

  expect_identical(
    pkg_id(NA_character_, "my_block"),
    list(package = NULL, id = "my_block")
  )

  expect_identical(pkg_id(NULL, "my_block"), pkg_id(NA, "my_block"))
})

test_that("is_pkg_id() takes the ids that the client's core.id() makes", {

  expect_true(is_pkg_id(pkg_id("blockr.core", "head_block")))
  expect_true(is_pkg_id(pkg_id(NULL, "my_block")))
  expect_true(is_pkg_id(list(id = "head_block", package = "blockr.core")))
  expect_true(is_pkg_id(list(package = "R6", id = "x")))
})

test_that("is_pkg_id() takes a package that is a string that is not empty", {

  for (pkg in c("blockr core", "a", "1pkg", "pkg.")) {
    expect_true(is_pkg_id(list(package = pkg, id = "head_block")), label = pkg)
  }

  for (pkg in c("", NA_character_)) {
    expect_false(is_pkg_id(list(package = pkg, id = "head_block")), label = pkg)
  }

  expect_false(is_pkg_id(list(package = c("a1", "b2"), id = "head_block")))
})

test_that("is_pkg_id() refuses what holds more or less than an id", {

  expect_false(is_pkg_id(list(package = "blockr.core", id = "")))
  expect_false(is_pkg_id(list(package = "blockr.core", id = NA_character_)))
  expect_false(is_pkg_id(list(package = "blockr.core")))
  expect_false(
    is_pkg_id(list(package = "blockr.core", id = "head_block", name = "x"))
  )
  expect_false(is_pkg_id(c(package = "blockr.core", id = "head_block")))
  expect_false(is_pkg_id("head_block"))
  expect_false(
    is_pkg_id(
      structure(list(package = "blockr.core", id = "head_block"), class = "x")
    )
  )
})

test_that("pkg_id_label() names an id as core's messages do", {

  expect_identical(
    pkg_id_label(pkg_id("blockr.core", "head_block")),
    "head_block of blockr.core"
  )

  expect_identical(pkg_id_label(pkg_id(NULL, "my_block")), "my_block")
  expect_identical(pkg_id_label("head_block"), "head_block")
})
