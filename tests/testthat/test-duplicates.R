test_that("dups_get, dups_ids, and dups_rows work", {
  x <- tibble::tibble(StudentID = c(1, 2, 3, 4, 2, 2, 3), foo = c(1, 1, 2, 3, 4, 4, 4))

  expect_equal(dups_get(x),
               tibble::tibble(
                 .row = c(2, 5, 6, 3, 7),
                 StudentID = c(2, 2, 2, 3, 3),
                 dupe_count = c(3, 3, 3, 2, 2),
                 foo = c(1, 4, 4, 2, 4))
               )

  expect_equal(dups_get(x, "StudentID"),
               tibble::tibble(
                 .row = c(2, 5, 6, 3, 7),
                 StudentID = c(2, 2, 2, 3, 3),
                 dupe_count = c(3, 3, 3, 2, 2),
                 foo = c(1, 4, 4, 2, 4)
                )
  )

  expect_equal(dups_get(x, foo),
               tibble::tibble(
                 .row = c(1, 2, 5, 6, 7),
                 foo = c(1, 1, 4, 4, 4),
                 dupe_count = c(2, 2, 3, 3, 3),
                 StudentID = c(1, 2, 2, 2, 3)
               )
  )

  expect_equal(dups_get(x, StudentID, foo),
               tibble::tibble(
                 .row = c(5, 6),
                 StudentID = c(2, 2),
                 foo = c(4, 4),
                 dupe_count = c(2, 2)
               )
  )


  expect_equal(dups_ids(x),            tibble::tibble(StudentID = 2:3))
  expect_equal(dups_ids(x, StudentID), tibble::tibble(StudentID = 2:3))
  expect_equal(dups_ids(x, foo),       tibble::tibble(foo = c(1, 4)))

  expect_equal(dups_ids(x, StudentID, foo),
               tibble::tibble(StudentID = 2, foo = 4))


  expect_equal(dups_rows(x),            c(2, 3, 5:7))
  expect_equal(dups_rows(x, StudentID), c(2, 3, 5:7))
  expect_equal(dups_rows(x, foo),       c(1, 2, 5:7))

  expect_equal(dups_rows(x, StudentID, foo), 5:6)


  expect_true(assert_no_dups(tibble::tibble(StudentID = 1:4)))
  expect_error(assert_no_dups(x), "Duplicates detected")
  expect_error(assert_no_dups(x, StudentID),      "Duplicates detected")
  expect_error(assert_no_dups(x, foo),            "Duplicates detected")
  expect_error(assert_no_dups(x, StudentID, foo), "Duplicates detected")
})





test_that("dups_keep_ functions work", {
  library(dplyr)
  library(lubridate)

  x <- tibble::tibble(
    StudentID = c(1042, 2387, 1042, 5619, 7730),
    Date = ymd_hms(c("2026-01-15 08:30:00", "2026-02-03 14:45:12", "2026-02-20 09:05:47", "2026-03-11 16:20:33", "2026-04-07 11:58:09")),
    Score = c(93, 83, 65, 29, 70),
    Major = sample(c("Biology", "Chemistry", "Psychology", "Economics"), 5, replace = TRUE)
  )

  x2 <- tibble::tibble(
    StudentID = c(101, 102, 101, 103, 103),
    a = c(7, 1, NA, 8, NA),
    b = c(NA, NA, 3, 5, 7),
    c = c(NA, 0, NA, 3, 4),
    d = c(3, 5, 8, NA, 6),
    e = c(8, NA, NA, 2, 6),
    f = c(4, NA, 7, NA, 9)
  )

  x3 <- tibble::tibble(
    StudentID = c(1042, 2387, 1042, 5619, 1042),
    Sem = c("Fall", "Spring", "Spring", "Fall", "Fall"),
    Date = ymd_hms(c("2026-01-15 08:30:00", "2026-02-03 14:45:12", "2026-02-20 09:05:47", "2026-03-11 16:20:33", "2026-04-07 11:58:09")),
    Score = c(93, 83, 65, 29, 70),
    Major = sample(c("Biology", "Chemistry", "Psychology", "Economics"), 5, replace = TRUE)
  )

  x4 <- tibble::tibble(
    StudentID = c(101, 102, 101, 102, 101),
    Sem = c("Fall", "Spring", "Spring", "Fall", "Fall"),
    a = c(7, 1, NA, 8, NA),
    b = c(NA, NA, 3, 5, 7),
    c = c(NA, 0, NA, 3, 4),
    d = c(3, 5, 8, NA, 6),
    e = c(8, NA, NA, 2, 6),
    f = c(4, NA, 7, NA, 9)
  )

  expect_equal(dups_keep_min(x, order_by = Score), slice(x, 3, 2, 4, 5))
  expect_equal(dups_keep_min(x, order_by = Date),  slice(x, 1, 2, 4, 5))
  expect_equal(dups_keep_min(x3, id_cols = c(StudentID, Sem), order_by = Date),
               slice(x3, 1:4))

  expect_equal(dups_keep_max(x, order_by = Score), slice(x, 1, 2, 4, 5))
  expect_equal(dups_keep_max(x, order_by = Date),  slice(x, 3, 2, 4, 5))
  expect_equal(dups_keep_max(x3, id_cols = c(StudentID, Sem), order_by = Date),
               slice(x3, 5, 2:4))

  expect_equal(dups_keep_most_complete(x2),             slice(x2, 1, 2, 5))
  expect_equal(dups_keep_most_complete(x2, cols = b:d), slice(x2, 3, 2, 5))
  expect_equal(dups_keep_most_complete(x4, id_cols = c(StudentID, Sem)),
               slice(x4, 5, 2:4))
})


