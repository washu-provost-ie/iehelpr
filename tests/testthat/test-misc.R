test_that("equal and %is% work", {
  expect_true(equal(1, 1))
  expect_true(equal(1, 1L))
  expect_true(equal(c("a", "b"), c("a", "b")))
  expect_true(equal(factor(c("a", "b"), levels = c("a", "b", "c")), factor(c("a", "b"), levels = c("a", "b", "d"))))

  expect_false(equal(1, 2))
  expect_false(equal("a", 2))
  expect_false(equal(factor(c("a", "c"), levels = c("a", "b", "c")), factor(c("a", "b"), levels = c("a", "b", "d"))))

  expect_true(1 %is% 1)
  expect_true(1 %is% 1L)
  expect_true(c("a", "b") %is% c("a", "b"))
  expect_true(factor(c("a", "b"), levels = c("a", "b", "c")) %is% factor(c("a", "b"), levels = c("a", "b", "d")))

  expect_false(1 %is% 2)
  expect_false("a" %is% 2)
  expect_false(factor(c("a", "c"), levels = c("a", "b", "c")) %is% factor(c("a", "b"), levels = c("a", "b", "d")))
})

test_that("is_length works", {
  expect_true(is_length("foo", 1))
  expect_true(is_length(4:7, 4))
  expect_true(is_length(list("a"), 1))
})

test_that("not_empty, is_scalar, and is_multiple work", {
  expect_true(not_empty("a"))
  expect_true(not_empty(NA))
  expect_true(not_empty(c("a", "b")))
  expect_false(not_empty(NULL))
  expect_false(not_empty(character(0)))
  expect_false(not_empty(list()))

  expect_true(is_scalar("foo"))
  expect_true(is_scalar(1))
  expect_true(is_scalar(NA))
  expect_true(is_scalar(list("a")))
  expect_true(is_scalar(tibble::tibble(a = 1:4)))
  expect_false(is_scalar(4:7))
  expect_false(is_scalar(y ~ x))

  expect_true(is_multiple(c("a", "b")))
  expect_true(is_multiple(list("a", "b")))
  expect_false(is_multiple("a"))
  expect_false(is_multiple(list()))
  expect_false(is_multiple(NULL))
})

test_that("are_lengths_equal compares the lengths of two objects", {
  expect_true(are_lengths_equal(1:3, c("a", "b", "c")))
  expect_true(are_lengths_equal(list(1, 2), c("a", "b")))
  expect_true(are_lengths_equal(NA, 1))
  expect_false(are_lengths_equal(1:3, 1:2))
  expect_false(are_lengths_equal("a", c("a", "b")))
})

test_that("are_lengths_equal treats all length-0 objects as equal", {
  expect_true(are_lengths_equal(NULL, NULL))
  expect_true(are_lengths_equal(NULL, character(0)))
  expect_true(are_lengths_equal(list(), integer(0)))
  expect_false(are_lengths_equal(NULL, NA))
})

test_that("are_lengths_equal uses the top-level length", {
  # a list's length is its number of elements, not the length of what they hold
  expect_true(are_lengths_equal(list(1:5), 1))

  # a data frame's length is its number of columns, not rows
  expect_true(are_lengths_equal(data.frame(a = 1, b = 2, c = 3), 1:3))
  expect_false(are_lengths_equal(data.frame(a = 1:3), 1:3))

  # a matrix's length is its number of cells
  expect_true(are_lengths_equal(matrix(1:4, nrow = 2), 1:4))
})

test_that("are_lengths_equal returns a single TRUE or FALSE", {
  expect_identical(are_lengths_equal(1:3, 4:6), TRUE)
  expect_identical(are_lengths_equal(1:3, 4:5), FALSE)
})

test_that("is_scalarish works", {
  expect_true(is_scalarish("foo"))
  expect_true(is_scalarish(1))
  expect_true(is_scalarish(NA))
  expect_true(is_scalarish(list("a")))
  expect_true(is_scalarish(tibble::tibble(a = 1:4)))
  expect_false(is_scalarish(4:7))

  # this should be the only difference from is_scalar
  expect_true(is_scalarish(y ~ x))
  expect_false(is_scalarish(list(y ~ x, b ~ a)))
})

test_that("is_flat works", {
  expect_true(is_flat(1:4))
  expect_true(is_flat(list("a", 1, y ~ x)))
  expect_true(is_flat(list("a", 1, y ~ x, factor("a"), Sys.Date())))
  expect_false(is_flat(list("a", 1:2, y ~ x)))
  expect_false(is_flat(list("a", list(1), y ~ x)))
})

test_that("as_vec and variants work", {
  expect_error(as_vec(list(1, 1:2)), "must be flat")
  expect_equal(as_vec(list(1, 2)),   1:2)

  expect_equal(as_vec(list(a = 1, b = 2, c = 3)),                          c(a = 1, b = 2, c = 3))
  expect_identical(as_vec(list(a = 1, b = 2, c = 3), .ptype = double(0)),  c(a = 1, b = 2, c = 3))
  expect_identical(as_vec(list(a = 1, b = 2, c = 3), .ptype = integer(0)), c(a = 1L, b = 2L, c = 3L))

  expect_equal(as_vec(list(a = "foo", b = "bar")), c(a = "foo", b = "bar"))
  expect_identical(as_int(list(a = 0, b = 1)),     c(a = 0L, b = 1L))
  expect_identical(as_dbl(list(a = 0, b = 1)),     c(a = 0, b = 1))
  expect_identical(as_lgl(list(a = 0, b = 1)),     c(a = FALSE, b = TRUE))

  expect_equal(as_fct(list(a = "foo", b = "bar")), factor(c(a = "foo", b = "bar")))
  expect_equal(as_fct(list(a = "foo", b = "bar"), levels = c("baz", "foo", "bar")),
               factor(c(a = "foo", b = "bar"), levels = c("baz", "foo", "bar")))
  expect_error(as_fct(list(a = "foo", b = "bar"), levels = c("foo", "baz")), "levels.*must contain all.*x")
})

test_that("is_setdiff works", {
  expect_true(is_setdiff(c("a", "b"), c("c", "d")))
  expect_true(is_setdiff(c("a", "b"), c("b", "c")))
  expect_false(is_setdiff(c("a", "b"), c("a", "b")))
  expect_false(is_setdiff(c("a", "b"), c("a", "b", "c")))
})

test_that("str_subset1 works", {
  v <- c("foo", "bar", "baz")

  expect_equal(str_subset1(v, pattern = "^f"), "foo")
  expect_error(str_subset1(v, pattern = "^b"), "More than one string")
  expect_error(str_subset1(v, pattern = "^z"), "No strings.*match")

  expect_equal(str_subset1(v, pattern = "^z", empty = "return_pattern"), "^z") |>
    expect_message("No values match the pattern")
  expect_equal(str_subset1(v, pattern = "^z", empty = "return_na"),      NA_character_) |>
    expect_message("returning.*NA")
})

test_that("hook works", {
  v <- c("foo", "bar", "baz")

  expect_equal(hook("^f", table = v), "foo")
  expect_error(hook("^b", table = v), "More than one string")
  expect_error(hook("^z", table = v), "No strings.*match")

  expect_equal(hook("^z", table = v, empty = "return_pattern"), "^z") |>
    expect_message("No values match the pattern")
  expect_equal(hook("^z", table = v, empty = "return_na"),      NA_character_) |>
    expect_message("returning.*NA")
})

test_that("hook_each works", {
  v <- c("foo", "bar", "baz")

  expect_equal(hook_each(c("^f", "r$", "z$"), table = v), c("foo", "bar", "baz"))
})

test_that("is_evaluable works", {
  library(rlang)

  x <- c("foo", "bar")

  expect_true(is_evaluable("foo"))
  expect_true(is_evaluable(quo(c("foo", "bar"))))

  # quosure is evaluable because eval_tidy uses it's environment to evaluate x
  expect_true(is_evaluable(quo(x)))
  expect_false(is_evaluable(expr(x)))

  expect_false(is_evaluable(quo(a:b)))
  expect_false(is_evaluable(expr(a:b)))
})

test_that("quo_is_waiver works", {
  library(rlang)

  expect_true(quo_is_waiver(quo(waiver())))
  expect_true(quo_is_waiver(expr(waiver())))
  expect_false(quo_is_waiver(quo("foo")))
  expect_false(quo_is_waiver(expr("foo")))
  expect_false(quo_is_waiver(quo(a:b)))
  expect_false(quo_is_waiver(expr(a:b)))
})

test_that("is_characterish works", {
  expect_true(is_characterish(c("foo", "bar", "baz")))
  expect_true(is_characterish(factor(c("foo", "bar", "baz"), levels = c("foo", "bar", "baz"))))
  expect_false(is_characterish(1:4))
  expect_false(is_characterish(NULL))
})

test_that("is_integerish2 is TRUE for integers and whole-number doubles", {
  expect_true(is_integerish2(1L))
  expect_true(is_integerish2(2))
  expect_true(is_integerish2(-3))
  expect_true(is_integerish2(c(1, 2, 3)))
  expect_true(is_integerish2(1e10))
})

test_that("is_integerish2 is FALSE when any value has a fractional part", {
  expect_false(is_integerish2(2.5))
  expect_false(is_integerish2(c(1, 2.5)))
})

test_that("is_integerish2 is FALSE for factors, unlike rlang::is_integerish", {
  expect_true(rlang::is_integerish(factor("a")))
  expect_false(is_integerish2(factor(c("a", "b"))))
  expect_false(is_integerish2(factor(1:2)))
})

test_that("is_integerish2 is FALSE for dates, unlike rlang::is_integerish", {
  expect_true(rlang::is_integerish(as.Date("2026-01-01")))
  expect_false(is_integerish2(as.Date("2026-01-01")))
  expect_false(is_integerish2(structure(20000L, class = "Date")))
})

test_that("is_integerish2 still counts whole-number date-times and difftimes", {
  expect_true(is_integerish2(as.POSIXct("2026-01-01", tz = "UTC")))
  expect_true(is_integerish2(as.difftime(3, units = "days")))
})

test_that("is_integerish2 is FALSE for non-numeric types", {
  expect_false(is_integerish2(TRUE))
  expect_false(is_integerish2(NA))
  expect_false(is_integerish2("1"))
  expect_false(is_integerish2(list(1)))
  expect_false(is_integerish2(NULL))
})

test_that("is_integerish2 allows numeric NA and empty numeric vectors", {
  expect_true(is_integerish2(NA_integer_))
  expect_true(is_integerish2(NA_real_))
  expect_true(is_integerish2(c(1, NA)))
  expect_true(is_integerish2(integer(0)))
  expect_true(is_integerish2(double(0)))
})

test_that("is_integerish2 returns a single TRUE or FALSE for vectors", {
  expect_identical(is_integerish2(c(1, 2, 3)), TRUE)
  expect_identical(is_integerish2(c(1, 2.5, 3)), FALSE)
})

test_that("are_indices_valid checks that whole numbers are positions in target", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_true(are_indices_valid(c(1, 3), df))
  expect_true(are_indices_valid(3L, df))
  expect_true(are_indices_valid(c(1, 1), df))
  expect_true(are_indices_valid(2, 1:3))
  expect_false(are_indices_valid(4, df))
  expect_false(are_indices_valid(c(1, 4), df))
})

test_that("are_indices_valid rejects 0, negative, NA, and infinite positions", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_false(are_indices_valid(0, df))
  expect_false(are_indices_valid(-1, df))
  expect_false(are_indices_valid(NA_real_, df))
  expect_false(are_indices_valid(c(1, NA), df))
  expect_false(are_indices_valid(Inf, df))
})

test_that("are_indices_valid checks that names are in a fully named target", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)
  dup <- stats::setNames(1:3, c("a", "b", "a"))

  expect_true(are_indices_valid(c("score", "id"), df))
  expect_true(are_indices_valid("a", dup))
  expect_false(are_indices_valid(c("score", "nope"), df))
  expect_false(are_indices_valid(NA_character_, df))
})

test_that("are_indices_valid is FALSE for names unless target is fully named", {
  expect_false(are_indices_valid("a", 1:3))
  expect_false(are_indices_valid("a", c(a = 1, 2)))
  expect_false(are_indices_valid("", c(a = 1, 2)))
  expect_false(are_indices_valid(NA_character_, stats::setNames(1:2, c("a", NA))))
})

test_that("are_indices_valid checks only the length of a logical idx", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_true(are_indices_valid(c(TRUE, FALSE, TRUE), df))
  expect_true(are_indices_valid(c(FALSE, FALSE, FALSE), df))
  expect_true(are_indices_valid(c(TRUE, NA, TRUE), df))
  expect_true(are_indices_valid(NA, 1))
  expect_false(are_indices_valid(TRUE, df))
  expect_false(are_indices_valid(c(TRUE, TRUE, TRUE, TRUE), df))
})

test_that("are_indices_valid handles an empty idx", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_true(are_indices_valid(integer(0), df))
  expect_true(are_indices_valid(character(0), df))
  expect_false(are_indices_valid(character(0), 1:3))
  expect_false(are_indices_valid(logical(0), df))
})

test_that("are_indices_valid returns a single TRUE or FALSE", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(are_indices_valid(c(1, 2), df), TRUE)
  expect_identical(are_indices_valid(c("id", "nope"), df), FALSE)
})

test_that("are_indices_valid errors when target is empty", {
  expect_error(are_indices_valid(1, NULL),              "target.*is empty")
  expect_error(are_indices_valid(integer(0), NULL),     "target.*is empty")
  expect_error(are_indices_valid(logical(0), list()),   "target.*is empty")
  expect_error(are_indices_valid("a", tibble::tibble()), "target.*is empty")
})

test_that("are_indices_valid return FALSE unless idx is whole numbers, character, or logical", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_false(are_indices_valid(2.5, df))
  expect_false(are_indices_valid(factor("id"), df))
  expect_false(are_indices_valid(list(1), df))
  expect_false(are_indices_valid(NULL, df))
})

test_that("ensure_prefix and ensure_suffix work", {
  expect_equal(ensure_prefix(c("foo_a", "b", "foo_c", "d"), prefix = "foo"), c("foo_a", "foo_b", "foo_c", "foo_d"))
  expect_equal(ensure_prefix(c("foo_a", "b", "foo_c", "d"), prefix = "foo_"), c("foo_a", "foo_b", "foo_c", "foo_d"))
  expect_equal(ensure_prefix(c("foo_a", "b", "foo_c", "d"), prefix = "foo", sep = "."), c("foo.foo_a", "foo.b", "foo.foo_c", "foo.d"))

  expect_equal(ensure_suffix(c("a_foo", "b", "c_foo", "d"), suffix = "foo"), c("a_foo", "b_foo", "c_foo", "d_foo"))
  expect_equal(ensure_suffix(c("a_foo", "b", "c_foo", "d"), suffix = "_foo"), c("a_foo", "b_foo", "c_foo", "d_foo"))
  expect_equal(ensure_suffix(c("a_foo", "b", "c_foo", "d"), suffix = "foo", sep = "."), c("a_foo.foo", "b.foo", "c_foo.foo", "d.foo"))
})


test_that("ifelse1 returns yes when test is TRUE and no when test is FALSE", {
  expect_equal(ifelse1(TRUE,  "yes", "no"), "yes")
  expect_equal(ifelse1(FALSE, "yes", "no"), "no")
})

test_that("ifelse1 returns yes and no unchanged, whatever their type or length", {
  expect_equal(ifelse1(TRUE, 1:3, letters), 1:3)
  expect_equal(ifelse1(FALSE, 1:3, letters), letters)
  expect_equal(ifelse1(TRUE, list(a = 1, b = "x"), NULL), list(a = 1, b = "x"))
  expect_null(ifelse1(FALSE, 1, NULL))
  expect_identical(ifelse1(TRUE, mean, median), mean)
  expect_identical(ifelse1(FALSE, rlang::sym("a"), rlang::sym("b")), rlang::sym("b"))
})

test_that("ifelse1 errors unless test is a single TRUE or FALSE", {
  expect_error(ifelse1(NA, "yes", "no"),             "test.*must be.*TRUE.*or.*FALSE")
  expect_error(ifelse1(c(TRUE, FALSE), "yes", "no"), "test.*must be.*TRUE.*or.*FALSE")
  expect_error(ifelse1(logical(0), "yes", "no"),     "test.*must be.*TRUE.*or.*FALSE")
  expect_error(ifelse1(1, "yes", "no"),              "test.*must be.*TRUE.*or.*FALSE")
  expect_error(ifelse1("TRUE", "yes", "no"),         "test.*must be.*TRUE.*or.*FALSE")
})

test_that("are_true and are_false test each element of a logical vector", {
  x <- c(TRUE, FALSE, NA)

  expect_identical(are_true(x),  c(TRUE, FALSE, FALSE))
  expect_identical(are_false(x), c(FALSE, TRUE, FALSE))
})

test_that("are_true and are_false never return NA", {
  expect_identical(are_true(c(NA, NA)),  c(FALSE, FALSE))
  expect_identical(are_false(c(NA, NA)), c(FALSE, FALSE))
})

test_that("are_true and are_false only count a single, plain TRUE or FALSE", {
  x <- list(TRUE, FALSE, 1, 0, "TRUE", NULL, c(TRUE, TRUE), structure(TRUE, foo = 1))

  expect_identical(are_true(x),  c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(are_false(x), c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))

  expect_identical(are_true(c(1, 0)), c(FALSE, FALSE))
  expect_identical(are_true(factor("TRUE")), FALSE)
})

test_that("are_true and are_false keep names", {
  expect_identical(are_true(c(a = TRUE, b = FALSE)),     c(a = TRUE, b = FALSE))
  expect_identical(are_false(list(a = FALSE, b = TRUE)), c(a = TRUE, b = FALSE))
})

test_that("are_true and are_false treat data frame columns as elements", {
  df <- data.frame(a = TRUE, b = FALSE, c = 1)

  expect_identical(are_true(df),  c(a = TRUE, b = FALSE, c = FALSE))
  expect_identical(are_false(df), c(a = FALSE, b = TRUE, c = FALSE))
})

test_that("are_true and are_false return logical(0) for empty input", {
  expect_identical(are_true(logical(0)), logical(0))
  expect_identical(are_false(NULL),      logical(0))
})

test_that("i_to_nm returns the name at a position", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(i_to_nm(3, df),  "score")
  expect_identical(i_to_nm(1L, df), "id")
  expect_identical(i_to_nm(1, data.frame(a = 1, b = 2)), "a")
})

test_that("i_to_nm works on named vectors and lists", {
  expect_identical(i_to_nm(2, c(a = 1, b = 2)),    "b")
  expect_identical(i_to_nm(2, list(a = 1, b = 2)), "b")
  expect_error(i_to_nm(3, c(a = 1, b = 2)),         "i.*must be a whole number between 1 and 2")
})

test_that("i_to_nm accepts a whole-number double as the position", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(i_to_nm(2.0, df), "name")
})

test_that("i_to_nm errors unless i is from 1 to the number of elements", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(i_to_nm(10, df),       "i.*must be a whole number between 1 and 3.*number of elements")
  expect_error(i_to_nm(4, df),        "i.*must be a whole number between 1 and 3")
  expect_error(i_to_nm(0, df),        "i.*must be a whole number between 1 and 3")
  expect_error(i_to_nm(-1, df),       "i.*must be a whole number between 1 and 3")
  expect_error(i_to_nm(NA_real_, df), "i.*must be a whole number between 1 and 3")
})

test_that("i_to_nm includes the bad value of i in its range error", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(i_to_nm(10, df), "not\\s+10")
})

test_that("i_to_nm errors unless i is a single whole number", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(i_to_nm(2.7, df),     "i.*must be a single whole number")
  expect_error(i_to_nm("score", df), "i.*must be a single whole number")
  expect_error(i_to_nm(NA, df),      "i.*must be a single whole number")
  expect_error(i_to_nm(TRUE, df),    "i.*must be a single whole number")
})

test_that("i_to_nm errors unless data is fully named", {
  expect_error(i_to_nm(1, 1:3),  "data.*must be named")
  expect_error(i_to_nm(1, NULL), "data.*must be named")
})

test_that("i_to_nm errors unless i has length 1", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(i_to_nm(c(1, 2), df),    "i.*must be a single whole number")
  expect_error(i_to_nm(integer(0), df), "i.*must be a single whole number")
})

test_that("nm_to_i returns the position of a name", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(nm_to_i("score", df), 3L)
  expect_identical(nm_to_i("id", df),    1L)
  expect_identical(nm_to_i("b", c(a = 1, b = 2)), 2L)
})

test_that("nm_to_i returns integer(0) when no name matches", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(nm_to_i("nope", df),        integer(0))
  expect_identical(nm_to_i(NA_character_, df), integer(0))
})

test_that("nm_to_i returns every position when names are duplicated", {
  expect_identical(nm_to_i("a", c(a = 1, b = 2, a = 3)), c(1L, 3L))
})

test_that("nm_to_i errors unless nm is a single string", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(nm_to_i(c("id", "name"), df),  "nm.*must be a single string")
  expect_error(nm_to_i(character(0), df),     "nm.*must be a single string")
  expect_error(nm_to_i(NA, df),               "nm.*must be a single string")
  expect_error(nm_to_i(2, df),                "nm.*must be a single string")
  expect_error(nm_to_i(quote(score), df),     "nm.*must be a single string")
})

test_that("nm_to_i errors unless data is fully named", {
  expect_error(nm_to_i("a", 1:3),                  "data.*must be named")
  expect_error(nm_to_i("a", c(a = 1, 2)),          "data.*must be named")
  expect_error(nm_to_i("a", NULL),                 "data.*must be named")
})

test_that("i_to_nm and nm_to_i undo each other", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(nm_to_i(i_to_nm(2, df), df), 2L)
  expect_identical(i_to_nm(nm_to_i("score", df), df), "score")
})
