test_that("tidyselect_translate works", {
  library(rlang)

  e <- expr(c(a, b, c.., c(..d, e, c(..foo.., g))))
  q <- quo(c(a, b, c.., c(..d, e, c(..foo.., g))))

  foo <- quo(c(a, d:f))

  expect_equal(tidyselect_translate(e),
               expr(c(a, b, starts_with("c"), c(ends_with("d"), e, c(contains("foo"), g)))))
  expect_equal(tidyselect_translate(q),
               quo(c(a, b, starts_with("c"), c(ends_with("d"), e, c(contains("foo"), g)))))

  # no shortcuts, translating should have no effect
  expect_equal(tidyselect_translate(foo), foo)
})

test_that("eval_select2 works", {
  library(rlang)

  tst <- tibble::tibble(
    id         = c(101L, 102L),
    name       = c("Avery", "Jordan"),
    score_math = c(88.5, 72.0),
    score_read = c(91.0, 65.5),
    a_x      = c(4L, 9L),
    b_x       = c(7L, 2L),
    active_date = as.Date(c("2026-01-15", "2026-03-02")),
    is_active  = c(TRUE, FALSE)
  )

  expect_equal(eval_select2(expr(c(id, score.., ..act..)), data = tst),
               c(id = 1, score_math = 3, score_read = 4, active_date = 7, is_active = 8))
  expect_equal(eval_select2(expr(c(name, ..x)), data = tst),
               c(name = 2, a_x = 5, b_x = 6))
  expect_equal(eval_select2(expr(c(name, is_active)), data = tst),
               c(name = 2, is_active = 8))
  expect_error(eval_select2(expr(c(name, ..x)), data = tst, translate = FALSE),
              "..x.*doesn't exist")
})

test_that("eval_select_ and select_ functions work", {
  library(rlang)

  tst <- tibble::tibble(
    id         = c(101L, 102L),
    name       = c("Avery", "Jordan"),
    score_math = c(88.5, 72.0),
    score_read = c(91.0, 65.5),
    x1         = c(4L, 9L),
    x2         = c(7L, 2L),
    start_date = as.Date(c("2026-01-15", "2026-03-02")),
    is_active  = c(TRUE, FALSE)
  )

  expr <- quo(c(id, score.., x2:is_active))

  expect_equal(eval_select_names(expr, data = tst),
               c("id", "score_math", "score_read", "x2", "start_date", "is_active"))

  expect_equal(eval_select_syms(expr, data = tst),
               list(expr(id), expr(score_math), expr(score_read), expr(x2), expr(start_date), expr(is_active)))

  expect_equal(select_names(tst, id, score.., x2:is_active),
               c("id", "score_math", "score_read", "x2", "start_date", "is_active"))

  expect_equal(select_syms(tst, id, score.., x2:is_active),
               list(expr(id), expr(score_math), expr(score_read), expr(x2), expr(start_date), expr(is_active)))
})

test_that("pos_select returns unnamed positions in selection order", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  expect_identical(pos_select(tst, id, score), c(1L, 4L))
  expect_identical(pos_select(tst, score, id), c(4L, 1L))
  expect_identical(pos_select(tst, id:name_last), 1:3)
  expect_identical(pos_select(tst, -id), 2:5)
  expect_identical(pos_select(tst, "score"), 4L)
  expect_identical(pos_select(tst, tidyselect::where(is.numeric)), c(1L, 4L, 5L))
})

test_that("pos_select drops duplicates and ignores new names", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  expect_identical(pos_select(tst, id, id), 1L)
  expect_identical(pos_select(tst, new = id), 1L)
})

test_that("pos_select returns integer(0) when nothing is selected", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  expect_identical(pos_select(tst), integer(0))
})

test_that("pos_select translates tidyselect shortcuts unless .translate is FALSE", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  expect_identical(pos_select(tst, name..), 2:3)
  expect_identical(pos_select(tst, id, name..), 1:3)
  expect_identical(pos_select(tst, ..date), 5L)
  expect_identical(pos_select(tst, ..ame..), 2:3)

  expect_error(pos_select(tst, name.., .translate = FALSE), "name\\.\\..*doesn't exist")
})

test_that("pos_select works on named vectors", {
  expect_identical(pos_select(c(a = 1, b = 2, c = 3), b, c), 2:3)
})

test_that("pos_select errors when a selected column doesn't exist", {
  tst <- tibble::tibble(id = 1, score = 2)

  expect_error(pos_select(tst, nope), "nope.*doesn't exist")
})

test_that("pos_select finds variables where each selection was written", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  cols <- c("score", "id")
  expect_identical(pos_select(tst, tidyselect::all_of(cols)), c(4L, 1L))

  fn <- function(data, vars) pos_select(data, tidyselect::all_of(vars))
  expect_identical(fn(tst, "last_date"), 5L)
})

test_that("pos_select works when ... is forwarded from another function", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  wrapper <- function(data, ...) pos_select(data, ...)
  caller <- function(data) {
    my_cols <- c("id", "score")
    wrapper(data, tidyselect::all_of(my_cols), name..)
  }
  expect_identical(caller(tst), c(1L, 4L, 2L, 3L))

  wrapper_no_translate <- function(data, ...) pos_select(data, ..., .translate = FALSE)
  caller_no_translate <- function(data) {
    my_cols <- c("id", "score")
    wrapper_no_translate(data, tidyselect::all_of(my_cols))
  }
  expect_identical(caller_no_translate(tst), c(1L, 4L))
})

test_that("pos_select gives the same result with .translate = FALSE when there are no shortcuts", {
  tst <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2, last_date = 3)

  expect_identical(pos_select(tst, score, id, .translate = FALSE), c(4L, 1L))
  expect_identical(pos_select(tst, -id, .translate = FALSE), 2:5)
})

test_that("pos_select reports .error_call in errors", {
  tst <- tibble::tibble(id = 1, score = 2)

  fn <- function(data) pos_select(data, nope, .error_call = rlang::current_env())
  err <- rlang::catch_cnd(fn(tst), classes = "error")
  expect_equal(err$call, quote(fn(tst)))
})

test_that("pos_idx returns valid whole-number positions unchanged", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(pos_idx(df, c(3L, 1L)),  c(3L, 1L))
  expect_identical(pos_idx(df, c(3, 1)),    c(3, 1))
  expect_identical(pos_idx(df, c(1, 1)),    c(1, 1))
  expect_identical(pos_idx(df, integer(0)), integer(0))
  expect_identical(pos_idx(1:3, 2),         2)
})

test_that("pos_idx errors on positions outside .x", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(pos_idx(df, 4),       "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, c(1, 4)), "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, 0),       "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, -1),      "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, NA_real_), "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, Inf),     "idx.*is not a valid index for.*x")
})

test_that("pos_idx converts names to positions in order", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(pos_idx(df, c("score", "id")), c(3L, 1L))
  expect_identical(pos_idx(df, "name"),           2L)
  expect_identical(pos_idx(c(a = 1, b = 2), "b"), 2L)
  expect_identical(pos_idx(df, character(0)),     integer(0))
})

test_that("pos_idx returns every position of a duplicated name", {
  dup <- stats::setNames(1:3, c("a", "b", "a"))

  expect_identical(pos_idx(dup, c("a", "b")), c(1L, 3L, 2L))
})

test_that("pos_idx errors on names that aren't in .x", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(pos_idx(df, c("score", "nope")), "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, "nope"),              "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, NA_character_),       "idx.*is not a valid index for.*x")
})

test_that("pos_idx errors on names unless .x is fully named", {
  expect_error(pos_idx(1:3, "a"),         "idx.*is not a valid index for.*x")
  expect_error(pos_idx(c(a = 1, 2), "a"), "idx.*is not a valid index for.*x")
})

test_that("pos_idx converts a logical vector to the positions of TRUE", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(pos_idx(df, c(TRUE, FALSE, TRUE)),   c(1L, 3L))
  expect_identical(pos_idx(df, c(FALSE, FALSE, FALSE)), integer(0))
})

test_that("pos_idx treats logical NA as FALSE", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_identical(pos_idx(df, c(TRUE, NA, TRUE)), c(1L, 3L))
  expect_identical(pos_idx(df, c(NA, NA, NA)),     integer(0))
})

test_that("pos_idx errors unless a logical idx is the same length as .x", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(pos_idx(df, TRUE),                        "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, NA),                          "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, c(FALSE, FALSE, FALSE, TRUE)), "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, logical(0)),                  "idx.*is not a valid index for.*x")
})

test_that("pos_idx errors unless idx is whole numbers, character, or logical", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(pos_idx(df, 2.5),          "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, factor("id")), "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, list(1)),      "idx.*is not a valid index for.*x")
  expect_error(pos_idx(df, NULL),         "idx.*is not a valid index for.*x")
})

test_that("pos_idx says what a valid index looks like", {
  df <- tibble::tibble(id = 1, name = "a", score = 2)

  expect_error(pos_idx(df, 4), "whole numbers from 1 to 3.*logical vector of length 3")
})

test_that("pos_idx errors when .x is empty", {
  expect_error(pos_idx(NULL, integer(0)),     "is empty")
  expect_error(pos_idx(tibble::tibble(), 1), "is empty")
})

test_that("pos_where applies a predicate function to each element", {
  x <- c(a = 1, b = 3, c = 4, d = 7)

  expect_identical(pos_where(x, \(val) val > 3), 3:4)
  expect_identical(pos_where(x, is.numeric),     1:4)
})

test_that("pos_where accepts predicate functions that aren't vectorised", {
  l <- list(a = 1:3, b = "x", c = 2)
  df <- tibble::tibble(id = 1:3, name = c("a", "b", "c"), score = c(2, 5, 9))

  expect_identical(pos_where(l, is.numeric),               c(1L, 3L))
  expect_identical(pos_where(l, \(el) length(el) > 1),     1L)
  expect_identical(pos_where(df, is.numeric),              c(1L, 3L))
  expect_identical(pos_where(df, \(col) is.numeric(col) && max(col) > 4), 3L)
})

test_that("pos_where accepts a function stored in a variable", {
  x <- c(a = 1, b = 3, c = 4, d = 7)
  is_odd <- \(val) val %% 2 == 1

  expect_identical(pos_where(x, is_odd), c(1L, 2L, 4L))
})

test_that("pos_where accepts a logical vector the same length as .x", {
  x <- c(a = 1, b = 3, c = 4, d = 7)
  df <- tibble::tibble(id = 1:3, name = c("a", "b", "c"), score = c(2, 5, 9))

  expect_identical(pos_where(x, x > 3),                       3:4)
  expect_identical(pos_where(x, c(TRUE, FALSE, TRUE, FALSE)), c(1L, 3L))
  expect_identical(pos_where(df, c(TRUE, FALSE, TRUE)),       c(1L, 3L))
})

test_that("pos_where returns integer(0) when nothing matches", {
  x <- c(a = 1, b = 3, c = 4, d = 7)

  expect_identical(pos_where(x, x > 100),           integer(0))
  expect_identical(pos_where(x, \(val) val > 100),  integer(0))
})

test_that("pos_where treats NA as FALSE", {
  x <- c(a = 1, b = 3, c = 4, d = 7)

  expect_identical(pos_where(x, c(TRUE, NA, FALSE, TRUE)), c(1L, 4L))
  expect_identical(pos_where(c(1, NA, 3), \(val) val > 2), 3L)
})

test_that("pos_where works on unnamed vectors", {
  expect_identical(pos_where(1:4, c(TRUE, FALSE, TRUE, FALSE)), c(1L, 3L))
  expect_identical(pos_where(1:4, \(val) val > 2),             3:4)
})

test_that("pos_where evaluates .p where it was written, not inside .x", {
  x <- c(a = 1, b = 3, c = 4, d = 7)
  mask <- c(FALSE, TRUE, TRUE, FALSE)
  df <- tibble::tibble(id = 1:3, name = c("a", "b", "c"), score = c(2, 5, 9))

  expect_identical(pos_where(x, mask), 2:3)
  expect_error(pos_where(x, a > 0),       "object 'a' not found")
  expect_error(pos_where(df, score > 3),  "object 'score' not found")
})

test_that("pos_where finds the caller's variables when .p is forwarded", {
  x <- c(a = 1, b = 3, c = 4, d = 7)
  above <- function(data, threshold) pos_where(data, \(val) val > threshold)
  where_cond <- function(data, cond) pos_where(data, cond)

  expect_identical(above(x, 3),          3:4)
  expect_identical(where_cond(x, x > 3), 3:4)
})

test_that("pos_where errors unless .p is a function or a logical vector the same length as .x", {
  x <- c(a = 1, b = 3, c = 4, d = 7)

  expect_error(pos_where(x, c(TRUE, FALSE)), ".p.*must be a predicate function or a logical vector")
  expect_error(pos_where(x, TRUE),           ".p.*must be a predicate function or a logical vector")
  expect_error(pos_where(x, x * 2),          ".p.*must be a predicate function or a logical vector")
  expect_error(pos_where(x, ~ .x > 3),       ".p.*must be a predicate function or a logical vector")
  expect_error(pos_where(x, "is.numeric"),   ".p.*must be a predicate function or a logical vector")
})

test_that("pos_where errors when a predicate function doesn't return a single TRUE or FALSE", {
  x <- c(a = 1, b = 3, c = 4, d = 7)

  expect_error(pos_where(x, \(val) c(TRUE, FALSE)), "must be length 1")
  expect_error(pos_where(x, \(val) "yes"))
})

test_that("pos_where errors when .x is empty", {
  expect_error(pos_where(NULL, is.numeric),             "is empty")
  expect_error(pos_where(tibble::tibble(), is.numeric), "is empty")
})
