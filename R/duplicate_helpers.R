#' Detect Duplicate Rows
#'
#' Given a tibble and selection of columns, these functions detect "duplicate ids" (duplicate values of an
#' id column or duplicate combinations of multiple id columns). `dups_get()` returns a tibble of all
#' duplicate rows - it is a wrapper for [janitor::get_dupes()] that adds original row numbers and improves
#' sorting. `dups_inspect()` is a wrapper for `dups_get()` that automatically pushes the result to
#' the viewer rather than returning it. `dups_ids()` returns all duplicate values - a vector of all unique
#' duplicate values if there is a single id column, and a data frame of all unique duplicate combinations if
#' there are multiple id columns. `dups_rows()` returns a vector of all rows that contain a duplicate.
#' `assert_no_dups()` immediately throws an error if any duplicates are detected.
#'
#' See [dups_keep] for functions that facilitate removing duplicate rows
#'
#' @param .data A tibble or data frame
#' @param ... tidyselect syntax specifying the "id columns" on which to search for duplicate combinations.
#' If nothing specified, the functions will be default search for duplicates in "StudentID"
#' @param .show_cols <[`tidy-select`][dplyr::dplyr_tidy_select]> For `dups_inspect()`, the columns of `.data`
#' to show in the viewer. All columns by default. The id columns in `...` must be among them.
#' @param data_name name of `.data` to use in messages. For `dups_inspect()`, the viewer tab is titled
#' `"<data_name>_dups"`.
#'
#' @returns
#' * `dups_get()`: a tibble of every row whose id values are duplicated, with columns `.row` (the original
#'   row number), the id columns, `dupe_count`, then the remaining columns, sorted by the id columns.
#' * `dups_inspect()`: `NULL`, invisibly. Called for its side effect of opening the viewer (only when R is
#'   interactive).
#' * `dups_ids()`: a tibble with one row per duplicated id value (or combination of values), and only the
#'   id columns.
#' * `dups_rows()`: a sorted numeric vector of the row numbers that contain a duplicate.
#' * `assert_no_dups()`: `TRUE` if there are no duplicates; otherwise an error is thrown.
#'
#' @name dups_helpers
NULL

#' @rdname dups_helpers
#' @export
dups_get <- function(.data, ...) {
  dots <- rlang::enquos(...)
  if(rlang::is_empty(dots)) {
    if("StudentID" %notin% names(.data)) {
      cli::cli_abort("No columns selected in {.arg ...}")
    }

    dots <- rlang::quos(StudentID)
  }

  cols <- select_syms(.data, !!!dots)

  out <- .data |>
    dplyr::mutate(.row = dplyr::row_number()) |>
    janitor::get_dupes(!!!cols) |>
    dplyr::arrange(!!!cols, .row) |>
    dplyr::relocate(.row, .before = 1L)

  return(out)
}

#' @rdname dups_helpers
#' @export
dups_inspect <- function(.data, ..., .show_cols = everything(), data_name = rlang::caller_arg(.data)) {
  .show_cols <- rlang::enquo(.show_cols)

  if(interactive()) {
    out_name <- glue::glue("{data_name}_dups")

    out <- .data |>
      dplyr::select(!!.show_cols) |>
      dups_get(...)

    View(out, title = out_name)
  }

  invisible(NULL)
}

#' @rdname dups_helpers
#' @export
dups_ids <- function(.data, ...) {
  dups <- .data |>
    dups_get(...) |>
    dplyr::select(-.row)

  count_col <- which(names(dups) == "dupe_count")
  keep_cols <- 1:(count_col - 1)
  dup_ids <- dups[, keep_cols]
  return(unique(dup_ids))
}

#' @rdname dups_helpers
#' @export
dups_rows <- function(.data, ...) {
  rows <- .data |>
    dups_get(...) |>
    dplyr::pull(.row) |>
    unique()

  return(sort(rows))
}

#' @rdname dups_helpers
#' @export
assert_no_dups <- function(.data, ..., data_name = rlang::caller_arg(.data)) {
  dups <- suppressMessages(dups_ids(.data, ...))

  if(nrow(dups) > 0) {
    rlang::abort(
      message = c("Duplicates detected",
                  "i" = "see duplicate combinations in the table below",
                  "i" = "use `dups_inspect()` for more detailed information about the duplicates",
                  "",
                  glue::glue("duplicate id combinations found in {data_name}:")),
      body = format(dups)
    )
  }

  return(TRUE)
}


#' Filter Duplicate Values
#'
#' These facilitate removing unwanted duplicate records. In cases where an individual should only have one data
#' row (or only one row per timepoint), these functions help to quickly eliminate duplicate records in a rule-based
#' way. `dups_keep_min()` and `dups_keep_max()` allow you to keep only the rows with the minimum or maximum value
#' of a specified column. `dups_keep_most_complete()` allows you to keep the rows that are "most complete" (i.e.,
#' have the fewest `NA` values) across a specified set of columns. Commonly, one may want to keep a respondent's
#' earliest data point, or alternatively the most recent data point. If rows contain the necessary timestamps, this can
#' easily be done by specifying the date/time column as the `order_by` argument in either `dups_keep_min()` (to keep
#' earliest) or `dups_keep_max()`(to keep most recent).
#'
#' @param .data A tibble or data frame
#' @param id_cols tidyselect. The combination of columns used to identify duplicate records. "StudentID" by default,
#' this Will often be a single column. It could also be a combination of multiple columns (e.g., c(StudentID, Semester)
#' in cases where a student might appear multiple times overall but should only appear once per semester).
#' @param order_by <[`data-masking`][dplyr::dplyr_data_masking]> For `dups_keep_min()` and `dups_keep_max()`,
#' the unquoted column (or expression) to use as the basis for filtering, e.g. `order_by = Date`. A quoted
#' column name (e.g. `"Date"`) does not work.
#' @param cols <[`tidy-select`][dplyr::dplyr_tidy_select]> For `dups_keep_most_complete()`, the columns on which
#' completeness (the share of non-`NA` values) is measured. All columns by default.
#' @param with_ties logical flag. Should all rows matching the min or max be kept? If `TRUE` (the default),
#' duplicate records may remain if multiple rows match the min/max. If `FALSE`, only a single row will be kept for
#' each combination of `id_cols`
#'
#' @returns A tibble with the same columns as `.data`, keeping only the selected row(s) for each combination of
#' `id_cols`. Rows are grouped by `id_cols` in order of first appearance, so the original row order is not kept.
#' @name dups_keep
NULL

#' @rdname dups_keep
#' @export
dups_keep_min <- function(.data, id_cols = "StudentID", order_by, with_ties = TRUE) {
  dplyr::slice_min(.data, order_by = {{order_by}}, by = {{id_cols}}, with_ties = with_ties)
}

#' @rdname dups_keep
#' @export
dups_keep_max <- function(.data, id_cols = "StudentID", order_by, with_ties = TRUE) {
  dplyr::slice_max(.data, order_by = {{order_by}}, by = {{id_cols}}, with_ties = with_ties)
}

#' @rdname dups_keep
#' @export
dups_keep_most_complete <- function(.data, id_cols = "StudentID", cols = everything(), with_ties = TRUE) {
  out <- .data |>
    compute_completion_rowwise(.cols = {{cols}}) |>
    dups_keep_max(order_by = .completion_prop, id_cols = {{id_cols}}, with_ties = with_ties) |>
    dplyr::select(-c(.ncols:.completion_prop))

  return(out)
}

