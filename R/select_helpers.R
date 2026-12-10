#' Translate tidyselect shortcuts
#'
#' Given a single expression or quosure, this function translates tidyselect shortcuts into
#' proper tidyselect syntax.  Putting this "translator" inside of a function allows your function
#' to understand these shortcuts. Currently, three shortcuts are translated:
#' * syntax of the form `..foo..` is translated to `contains("foo")`
#' * syntax of the form `foo..` is translated to `starts_with("foo")`
#' * syntax of the form `..foo` is translated to `ends_with("foo")`
#'
#' @param expr An expression or quosure
#'
#' @return An expression or quosure - `expr` with all shortcuts translated
#' @export
tidyselect_translate <- function(expr) {
  new_expr <- expr |>
    rlang::get_expr() |>
    deparse1() |>
    stringr::str_replace_all(pattern = "(?<=^|[(,\\s])\\.\\.([^),\\s]*)\\.\\.", replacement = 'contains("\\1")') |>
    stringr::str_replace_all(pattern = "(?<=^|[(,\\s])\\.\\.([^),\\s]*)", replacement = 'ends_with("\\1")') |>
    stringr::str_replace_all(pattern = "(?<=^|[(,\\s])([^()),\\s]*)\\.\\.", replacement = 'starts_with("\\1")') |>
    rlang::parse_expr()

  return(rlang::set_expr(expr, value = new_expr))
}

#' `eval_select()` with support for tidyselect shortcuts
#'
#' By default, this function uses [tidyselect_translate()] to translate tidyselect shortcuts
#' into proper tidyselect prior to calling `eval_select()`. Specifically:
#' * syntax of the form `..foo..` is translated to `contains("foo")`
#' * syntax of the form `foo..` is translated to `starts_with("foo")`
#' * syntax of the form `..foo` is translated to `ends_with("foo")`
#'
#' @inheritParams tidyselect::eval_select
#' @param translate a logical flag.  Should shortcuts be translated? By default this is `TRUE`. This
#' argument allows you to build parent functions that also have a `translate` argument, allowing you
#' to toggle the translation off when necessary.
#'
#' @return A named vector of positions, a la [tidyselect::eval_select()]
#' @export
eval_select2 <- function(expr, data, env = rlang::caller_env(), translate = TRUE, error_call = rlang::caller_env()) {
  if(translate) expr <- tidyselect_translate(expr)
  tidyselect::eval_select(expr, data = data, env = env, error_call = error_call)
}



#' Extract Column Names from Tidyselect Expressions
#'
#' Wrappers around [tidyselect::eval_select()] that return the selected column names as a character vector
#' or list of symbols. See [select_names()] for similar wrappers around [dplyr::select()]
#'
#' These functions are useful when tidyselect arguments have already been captured as a single expression
#' or quosure (e.g., when a single named argument accepts a tidselect expression). When the syntax is spread
#' across multiple expressions (e.g., when included in `...` arguments), it may be more convenient to
#' use [select_names()] and [select_syms()]
#'
#' @inheritParams tidyselect::eval_select
#' @inheritParams eval_select2
#'
#' @returns The selected column names: a character vector for `eval_select_names()`, a list of symbols for
#' `eval_select_syms()`. Empty if nothing is selected.
#' @export
eval_select_names <- function(expr, data, env = rlang::caller_env(), translate = TRUE, error_call = rlang::caller_env()) {
  cols <- eval_select2(expr = expr, data = data, env = env, translate = translate, error_call = error_call)
  return(names(cols))
}

#' @rdname eval_select_names
#' @export
eval_select_syms <- function(expr, data, env = rlang::caller_env(), translate = TRUE, error_call = rlang::caller_env()) {
  nm <- eval_select_names(expr = expr, data = data, env = env, translate = translate, error_call = error_call)
  return(rlang::syms(nm))
}


#' Return the Names of the Columns Selected by `select()`
#'
#' Wrappers for `dplyr::select()` that return only the names of selected columns. `select_names()`
#' returns the names as a character vector and `select_syms()` returns them as a list of symbols.
#'
#' NOTE: these functions may be useful inside of functions that accept tidyselect expressions inside of
#' `...`. In some cases, you may pass `...` directly to these functions. If needing more flexiblity, a
#' useful pattern is to capture `...` as quosures (e.g., dots <- rlang::enquos(...)), make any necessary
#' updates to dots, and then include `!!!dots` as an argument to `select_names()` or `select_syms()`
#'
#' @inheritParams dplyr::select
#' @param .translate a logical flag. Should tidyselect shortcuts (e.g. `..foo..`) be translated? `TRUE` by
#' default. See [tidyselect_translate()].
#'
#' @returns The selected column names: a character vector for `select_names()`, a list of symbols for
#' `select_syms()`. Empty if nothing is selected.
#' @export
select_names <- function(.data, ..., .translate = TRUE) {
  dots <- rlang::enquos(...)

  if(.translate) dots <- purrr::map(dots, .f = tidyselect_translate)
  .data <- dplyr::select(.data, !!!dots)
  return(names(.data))
}

#' @rdname select_names
#' @export
select_syms <- function(.data, ..., .translate = TRUE) {
  nm <- select_names(.data, ..., .translate = .translate)
  return(rlang::syms(nm))
}

#' Convert an Index to Positions
#'
#' `pos_idx()` turns an index of any common type into the positions it refers to in `.x`. This lets a
#' function accept positions, names, or a logical mask for the same argument and then work only with
#' positions. Use [pos_select()] instead when the selection is tidyselect syntax.
#'
#' The functions first checks that `idx` contains valid indices [see [are_indices_valid()]] and then
#' converts `idx` to positions as follows:
#' * integerish inputs are left as-is
#' * character inputs are treated as names and converted to the numeric positions where those names appear
#' in `.x.
#' * logical inputs are converted to positions at which `idx` is TRUE (i.e., `which(idx)`)
#'
#' @param .x A data frame, tibble, or other object `idx` will be used on. For a data frame, positions, names,
#'   and the logical mask refer to columns. Must not be empty (length 0).
#' @param idx The index to convert: whole numbers, a character vector of names, or a logical vector.
#'
#' @returns A vector of positions
#' @export
#'
#' @examples
#' df <- tibble::tibble(id = 1, name = "a", score = 2)
#'
#' pos_idx(df, c(3, 1))
#' pos_idx(df, c("score", "id"))
#' pos_idx(df, c(TRUE, FALSE, TRUE))
#'
#' # an index that doesn't fit `.x` is an error
#' try(pos_idx(df, c("score", "nope")))
#' try(pos_idx(df, 4))
pos_idx <- function(.x, idx) {
  assert_indices_valid(idx, target = .x)

  if(rlang::is_integerish(idx)) {
    out <- idx
  } else if(is.character(idx)) {
    out <- purrr::map(idx, .f = \(nm) nm_to_i(nm, data = .x)) |>
      purrr::list_c(ptype = integer())
  } else if(is.logical(idx)) out <- which(idx)

  return(unname(out))
}

#' Get the Positions of Selected Columns
#'
#' `pos_select()` returns the positions of the columns selected by tidyselect syntax in `...`, the way
#' [dplyr::select()] would select them. Like [eval_select2()], it understands the tidyselect shortcuts
#' (`..foo..`, `foo..`, `..foo`; see [tidyselect_translate()]), but it accepts selections in `...` rather than as
#' a single captured expression, and it returns plain positions without names. This is useful for base R
#' indexing (e.g. `.x[pos_select(.x, ...)]`) or for passing positions to functions that expect them.
#'
#' Each selection in `...` is captured as a quosure, so any variables it refers to (e.g. `vars` in
#' `all_of(vars)`) are looked up where that selection was written. This means you can forward `...` from your
#' own functions and the caller's variables will still be found.
#'
#' @param .x A data frame or tibble (or a named vector).
#' @param ... <[`tidy-select`][dplyr::dplyr_tidy_select]> One or more selections, combined as in
#'   [dplyr::select()]. Renaming (`new = old`) is allowed but the new names are ignored.
#' @param .translate A logical flag. Should tidyselect shortcuts be translated? `TRUE` by default.
#' @param .error_call The call reported in error messages (e.g. when a column doesn't exist). Defaults to the
#'   calling environment.
#'
#' @returns An unnamed integer vector of column positions, in selection order and without duplicates.
#'   `integer(0)` if nothing is selected.
#' @export
#'
#' @examples
#' df <- tibble::tibble(id = 1, name_first = "a", name_last = "b", score = 2)
#'
#' pos_select(df, score, id)
#'
#' # tidyselect shortcuts: name.. is starts_with("name")
#' pos_select(df, id, name..)
#'
#' # use the positions for base R indexing
#' df[pos_select(df, -id)]
#'
#' # `...` can be forwarded from your own functions
#' cols_at <- function(data, ...) pos_select(data, ...)
#' keep <- c("score", "id")
#' cols_at(df, tidyselect::all_of(keep))
pos_select <- function(.x, ..., .translate = TRUE, .error_call = rlang::caller_env()) {
  dots <- rlang::enquos(...)

  if(rlang::is_empty(dots)) {
    return(integer())
  }

  if(.translate) dots <- purrr::map(dots, .f = tidyselect_translate)
  e <- rlang::expr(c(!!!dots))
  pos <- tidyselect::eval_select(e, data = .x, error_call = .error_call)

  return(unname(pos))
}

#' Get the Positions of Elements that Meet a Condition
#'
#' `pos_where()` returns the positions of the elements of `.x` (the columns, for a data frame) that meet a
#' condition. The condition `.p` can be either:
#' * a **predicate function**, that returns `TRUE` or `FALSE` (or `NA`) when applied to each element of `.x`. For a data frame,
#' it is called once per column.
#' * a **logical vector** the same length as `.x`. This could be an expression including `.x` (e.g., `foo > 7` if the vector `foo`
#' is passed to `.x`, but it doesn't have to be. You can use anything that evaluates to a logical vector of the correct size.
#'
#' @param .x A vector, list, or data frame.
#' @param .p A predicate function or logical vector the same length as `.x`
#'
#' @returns An integer vector of the positions where `.p` is `TRUE`, in order. `integer(0)` if there are none.
#' @export
#'
#' @examples
#' x <- c(a = 1, b = 3, c = 4, d = 7)
#'
#' pos_where(x, x > 3)
#' pos_where(x, \(val) val %% 2 == 1)
#'
#' # for a data frame, a predicate function is applied to each column
#' df <- tibble::tibble(id = 1:3, name = c("a", "b", "c"), score = c(2, 5, 9))
#' pos_where(df, is.numeric)
#' pos_where(df, \(col) is.numeric(col) && max(col) > 4)
#'
#' # a logical vector has one value per column
#' pos_where(df, c(TRUE, FALSE, TRUE))
pos_where <- function(.x, .p) {
  .p <- rlang::eval_tidy(rlang::enquo(.p))
  if(rlang::is_function(.p)) .p <- purrr::map_lgl(.x, .f = .p)

  if(!is.logical(.p) || !are_lengths_equal(.x, .p)) {
    cli::cli_abort("{.arg .p} must be a predicate function or a logical vector the same length as {.arg .x}")
  }

  return(pos_idx(.x, idx = .p))
}



pos_hook <- function(.x, ..., .hook = FALSE) {
  assert_characterish(.x)

  vals <- dots_chr(...) |>
    hook_each(table = .x, empty = "return_pattern")

  pos <- pos_where(.x, .p = .x %in% vals)

  return(pos)
}

# l <- list(1, 2:5, "foo", "goo")
# pos_vals(l, "foo", "goo", 3)




