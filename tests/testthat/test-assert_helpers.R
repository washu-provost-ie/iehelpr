test_that("assert_scalar and assert_scalarish work", {
  fn_scalar <- function(foo) {
    assert_scalar(foo)
  }

  fn_scalarish <- function(foo) {
    assert_scalarish(foo)
  }

  expect_true(fn_scalar("a"))
  expect_error(fn_scalar(c("a", "b")), "foo.*must have length 1")
  expect_error(fn_scalar(y ~ x), "foo.*must have length 1")

  expect_true(fn_scalarish("a"))
  expect_error(fn_scalarish(c("a", "b")), "foo.*must have length 1")
  expect_true(fn_scalarish(y ~ x))
})

test_that("assert_scalar_ functions work", {
  fn_scalar_chr <- function(foo) {
    assert_scalar_character(foo)
  }

  expect_true(fn_scalar_chr("a"))
  expect_error(fn_scalar_chr(c("a", "b")), "foo.*must be a single string")
  expect_error(fn_scalar_chr(1),           "foo.*must be a single string")
})

test_that("assert_flag accepts TRUE and FALSE", {
  expect_true(assert_flag(TRUE))
  expect_true(assert_flag(FALSE))
})

test_that("assert_flag errors on anything other than a single TRUE or FALSE", {
  fn_flag <- function(foo) {
    assert_flag(foo)
  }

  expect_error(fn_flag(NA),             "foo.*must be.*TRUE.*or.*FALSE")
  expect_error(fn_flag(c(TRUE, FALSE)), "foo.*must be.*TRUE.*or.*FALSE")
  expect_error(fn_flag(logical(0)),     "foo.*must be.*TRUE.*or.*FALSE")
  expect_error(fn_flag(NULL),           "foo.*must be.*TRUE.*or.*FALSE")
  expect_error(fn_flag(1),              "foo.*must be.*TRUE.*or.*FALSE")
  expect_error(fn_flag("TRUE"),         "foo.*must be.*TRUE.*or.*FALSE")
})

test_that("assert_flag uses x_arg in the error message", {
  expect_error(assert_flag(NA, x_arg = "my_flag"), "my_flag.*must be")
})

test_that("common assert_ helpers work", {
  expect_true(assert_identical(1,  target = 1))
  expect_error(assert_identical(1, target = 1L), "not identical")

  expect_true(assert_equal(1,  target = 1L))
  expect_error(assert_equal(1, target = "1"), "not equal")

  expect_true(assert_true(1L %in% 1:2))
  expect_error(assert_true(3L %in% 1:2), "not.*TRUE")

  expect_true(assert_false(3L %in% 1:2))
  expect_error(assert_false(1L %in% 1:2), "not.*FALSE")

  expect_true(assert_nonnull(0))
  expect_error(assert_nonnull(NULL), "is.*NULL")
})
