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
