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

test_that("assert_scalar_integerish accepts a single whole number", {
  expect_true(assert_scalar_integerish(1L))
  expect_true(assert_scalar_integerish(2))
  expect_true(assert_scalar_integerish(-3))
  expect_true(assert_scalar_integerish(0))
  expect_true(assert_scalar_integerish(NA_integer_))
  expect_true(assert_scalar_integerish(NA_real_))
})

test_that("assert_scalar_integerish errors on anything other than a single whole number", {
  fn_int <- function(foo) {
    assert_scalar_integerish(foo)
  }

  expect_error(fn_int(2.5),        "foo.*must be a single whole number")
  expect_error(fn_int("1"),        "foo.*must be a single whole number")
  expect_error(fn_int(TRUE),       "foo.*must be a single whole number")
  expect_error(fn_int(NA),         "foo.*must be a single whole number")
  expect_error(fn_int(c(1, 2)),    "foo.*must be a single whole number")
  expect_error(fn_int(integer(0)), "foo.*must be a single whole number")
  expect_error(fn_int(NULL),       "foo.*must be a single whole number")
})

test_that("assert_scalar_integerish uses x_arg in the error message", {
  expect_error(assert_scalar_integerish(2.5, x_arg = "my_num"), "my_num.*must be")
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

test_that("assert_character accepts character vectors of any length", {
  expect_true(assert_character(c("a", "b")))
  expect_true(assert_character("a"))
  expect_true(assert_character(character(0)))
  expect_true(assert_character(NA_character_))
})

test_that("assert_character errors on other types, including factors", {
  fn_chr <- function(foo) assert_character(foo)

  expect_error(fn_chr(factor("a")), "foo.*must be a character vector, not a <factor> object")
  expect_error(fn_chr(1:3),         "foo.*must be a character vector, not an integer vector")
  expect_error(fn_chr(NA),          "foo.*must be a character vector")
  expect_error(fn_chr(list("a")),   "foo.*must be a character vector, not a list")
  expect_error(fn_chr(NULL),        "foo.*must be a character vector, not NULL")
})

test_that("assert_logical accepts logical vectors, including a plain NA", {
  expect_true(assert_logical(c(TRUE, FALSE)))
  expect_true(assert_logical(c(TRUE, NA)))
  expect_true(assert_logical(NA))
  expect_true(assert_logical(logical(0)))
})

test_that("assert_logical errors on other types", {
  fn_lgl <- function(foo) assert_logical(foo)

  expect_error(fn_lgl(c(0, 1)),       "foo.*must be a logical vector, not a double vector")
  expect_error(fn_lgl("TRUE"),        "foo.*must be a logical vector")
  expect_error(fn_lgl(NA_integer_),   "foo.*must be a logical vector")
  expect_error(fn_lgl(list(TRUE)),    "foo.*must be a logical vector, not a list")
  expect_error(fn_lgl(NULL),          "foo.*must be a logical vector, not NULL")
})

test_that("assert_integer accepts integer vectors", {
  expect_true(assert_integer(1:3))
  expect_true(assert_integer(1L))
  expect_true(assert_integer(NA_integer_))
  expect_true(assert_integer(integer(0)))
  expect_true(assert_integer(matrix(1:4, nrow = 2)))
})

test_that("assert_integer errors on doubles, even whole numbers", {
  fn_int <- function(foo) assert_integer(foo)

  expect_error(fn_int(1),        "foo.*must be an integer vector, not a number")
  expect_error(fn_int(c(1, 2)),  "foo.*must be an integer vector, not a double vector")
  expect_error(fn_int(NA_real_), "foo.*must be an integer vector")
})

test_that("assert_integer errors on factors and other types", {
  fn_int <- function(foo) assert_integer(foo)

  expect_error(fn_int(factor("a")), "foo.*must be an integer vector, not a <factor> object")
  expect_error(fn_int("1"),         "foo.*must be an integer vector, not a string")
  expect_error(fn_int(NA),          "foo.*must be an integer vector")
  expect_error(fn_int(NULL),        "foo.*must be an integer vector, not NULL")
})

test_that("assert_integer errors on dates, even when stored as integers", {
  fn_int <- function(foo) assert_integer(foo)

  expect_error(fn_int(structure(20000L, class = "Date")), "foo.*must be an integer vector, not a <Date> object")
})

test_that("assert_double accepts double vectors", {
  expect_true(assert_double(c(1, 2.5)))
  expect_true(assert_double(1))
  expect_true(assert_double(NA_real_))
  expect_true(assert_double(double(0)))
})

test_that("assert_double accepts date-times and difftimes but not dates", {
  expect_true(assert_double(as.POSIXct("2026-01-01", tz = "UTC")))
  expect_true(assert_double(as.difftime(3, units = "days")))
  expect_error(assert_double(as.Date("2026-01-01")), "must be a double vector, not a <Date> object")
})

test_that("assert_double errors on integers and other types", {
  fn_dbl <- function(foo) assert_double(foo)

  expect_error(fn_dbl(1L),    "foo.*must be a double vector, not an integer")
  expect_error(fn_dbl(1:3),   "foo.*must be a double vector, not an integer vector")
  expect_error(fn_dbl("1"),   "foo.*must be a double vector")
  expect_error(fn_dbl(NA),    "foo.*must be a double vector")
  expect_error(fn_dbl(NULL),  "foo.*must be a double vector, not NULL")
})

test_that("assert_list accepts lists", {
  expect_true(assert_list(list(1, "a")))
  expect_true(assert_list(list(a = 1:3, b = list())))
  expect_true(assert_list(list()))
})

test_that("assert_list errors on data frames", {
  fn_lst <- function(foo) assert_list(foo)

  expect_error(fn_lst(data.frame(id = 1)),     "foo.*must be a list, not a data frame")
  expect_error(fn_lst(tibble::tibble(id = 1)), "foo.*must be a list, not a tibble")
})

test_that("assert_list errors on atomic vectors and NULL", {
  fn_lst <- function(foo) assert_list(foo)

  expect_error(fn_lst(1:3),         "foo.*must be a list, not an integer vector")
  expect_error(fn_lst(c(a = "x")),  "foo.*must be a list")
  expect_error(fn_lst(NULL),        "foo.*must be a list, not NULL")
})

test_that("assert_characterish accepts character vectors and factors", {
  expect_true(assert_characterish(c("a", "b")))
  expect_true(assert_characterish(character(0)))
  expect_true(assert_characterish(NA_character_))
  expect_true(assert_characterish(factor(c("a", "b"))))
  expect_true(assert_characterish(factor(1:2)))
})

test_that("assert_characterish errors on other types", {
  fn_chr <- function(foo) assert_characterish(foo)

  expect_error(fn_chr(1:3),       "foo.*must be a character vector or factor, not an integer vector")
  expect_error(fn_chr(NA),        "foo.*must be a character vector or factor")
  expect_error(fn_chr(list("a")), "foo.*must be a character vector or factor, not a list")
  expect_error(fn_chr(NULL),      "foo.*must be a character vector or factor, not NULL")
})

test_that("assert_integerish accepts integers and whole-number doubles", {
  expect_true(assert_integerish(1:3))
  expect_true(assert_integerish(c(1, 2)))
  expect_true(assert_integerish(-3))
  expect_true(assert_integerish(integer(0)))
  expect_true(assert_integerish(double(0)))
})

test_that("assert_integerish accepts numeric NA and non-finite whole numbers", {
  expect_true(assert_integerish(NA_integer_))
  expect_true(assert_integerish(NA_real_))
  expect_true(assert_integerish(c(1, NA)))
  expect_true(assert_integerish(Inf))
})

test_that("assert_integerish errors on fractions, factors, and other types", {
  fn_int <- function(foo) assert_integerish(foo)

  expect_error(fn_int(2.5),         "foo.*must contain only whole numbers")
  expect_error(fn_int(c(1, 2.5)),   "foo.*must contain only whole numbers")
  expect_error(fn_int(factor("a")), "foo.*must contain only whole numbers")
  expect_error(fn_int(NA),          "foo.*must contain only whole numbers")
  expect_error(fn_int("1"),         "foo.*must contain only whole numbers")
  expect_error(fn_int(NULL),        "foo.*must contain only whole numbers")
})

test_that("assert_integerish errors on dates but accepts whole-number date-times", {
  fn_int <- function(foo) assert_integerish(foo)

  expect_error(fn_int(as.Date("2026-01-01")), "foo.*must contain only whole numbers")
  expect_true(assert_integerish(as.POSIXct("2026-01-01", tz = "UTC")))
})

test_that("type asserts use x_arg in the error message", {
  expect_error(assert_character(1, x_arg = "my_arg"),    "my_arg.*must be a character vector")
  expect_error(assert_characterish(1, x_arg = "my_arg"), "my_arg.*must be a character vector or factor")
  expect_error(assert_logical(1, x_arg = "my_arg"),      "my_arg.*must be a logical vector")
  expect_error(assert_integer(1, x_arg = "my_arg"),      "my_arg.*must be an integer vector")
  expect_error(assert_integerish(2.5, x_arg = "my_arg"), "my_arg.*must contain only whole numbers")
  expect_error(assert_double(1L, x_arg = "my_arg"),      "my_arg.*must be a double vector")
  expect_error(assert_list(1, x_arg = "my_arg"),         "my_arg.*must be a list")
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

test_that("assert_named accepts fully named objects", {
  expect_true(assert_named(c(a = 1, b = 2)))
  expect_true(assert_named(list(a = 1, b = "x")))
  expect_true(assert_named(tibble::tibble(id = 1, score = 2)))
  expect_true(assert_named(stats::setNames(list(), character())))
})

test_that("assert_named errors when names are missing, empty, or NA", {
  fn_named <- function(foo) {
    assert_named(foo)
  }

  expect_error(fn_named(1:2),                              "foo.*must be named")
  expect_error(fn_named(c(a = 1, 2)),                      "foo.*must be named")
  expect_error(fn_named(stats::setNames(1:2, c("a", NA))), "foo.*must be named")
  expect_error(fn_named(list()),                           "foo.*must be named")
  expect_error(fn_named(NULL),                             "foo.*must be named")
})

test_that("assert_named uses x_arg in the error message", {
  expect_error(assert_named(1:2, x_arg = "my_vec"), "my_vec.*must be named")
})

test_that("assert_notempty accepts objects with length 1 or more", {
  expect_true(assert_notempty(1))
  expect_true(assert_notempty(NA))
  expect_true(assert_notempty(""))
  expect_true(assert_notempty(list(NULL)))
  expect_true(assert_notempty(tibble::tibble(id = integer())))
})

test_that("assert_notempty errors on length-0 objects", {
  fn_notempty <- function(foo) {
    assert_notempty(foo)
  }

  expect_error(fn_notempty(NULL),                "foo.*must not be empty")
  expect_error(fn_notempty(character(0)),        "foo.*must not be empty")
  expect_error(fn_notempty(integer(0)),          "foo.*must not be empty")
  expect_error(fn_notempty(list()),              "foo.*must not be empty")
  expect_error(fn_notempty(tibble::tibble()),    "foo.*must not be empty")
})

test_that("assert_notempty uses x_arg in the error message", {
  expect_error(assert_notempty(NULL, x_arg = "my_vec"), "my_vec.*must not be empty")
})

test_that("assert_indices_valid accepts valid positions, names, and logical masks", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_true(assert_indices_valid(c(1, 3), df))
  expect_true(assert_indices_valid(c("score", "id"), df))
  expect_true(assert_indices_valid(c(TRUE, FALSE, TRUE), df))
  expect_true(assert_indices_valid(integer(0), df))
})

test_that("assert_indices_valid errors when are_indices_valid is FALSE", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)
  fn_idx <- function(cols, data) {
    assert_indices_valid(cols, data)
  }

  expect_error(fn_idx(4, df),                 "cols.*is not a valid index for.*data")
  expect_error(fn_idx(0, df),                 "cols.*is not a valid index for.*data")
  expect_error(fn_idx(c("score", "nope"), df), "cols.*is not a valid index for.*data")
  expect_error(fn_idx("a", 1:3),              "cols.*is not a valid index for.*data")
  expect_error(fn_idx(TRUE, df),              "cols.*is not a valid index for.*data")
  expect_error(fn_idx(2.5, df),               "cols.*is not a valid index for.*data")
  expect_error(fn_idx(NULL, df),              "cols.*is not a valid index for.*data")
})

test_that("assert_indices_valid says what a valid index looks like", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(assert_indices_valid(4, df), "whole numbers from 1 to 3.*logical vector of length 3")
})

test_that("assert_indices_valid errors when target is empty", {
  expect_error(assert_indices_valid(1, NULL), "is empty")
})

test_that("assert_indices_valid uses idx_arg and target_arg in the error message", {
  expect_error(assert_indices_valid(4, 1:3, idx_arg = "my_idx", target_arg = "my_tbl"),
               "my_idx.*is not a valid index for.*my_tbl")
})
