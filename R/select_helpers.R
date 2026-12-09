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
    stringr::str_replace_all(pattern = "(?<=^|[(,\\s])([^),\\s]*)\\.\\.", replacement = 'starts_with("\\1")') |>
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
