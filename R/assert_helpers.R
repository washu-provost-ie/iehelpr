#' Assert Scalar Types
#'
#' Throw an error unless `x` is a scalar of the expected kind:
#' * `assert_scalar()` - `x` has length 1
#' * `assert_scalarish()` - `x` has length 1 or is a single formula (see [is_scalarish()])
#' * `assert_scalar_character()` - `x` is a single string
#' * `assert_flag()` - `x` is a single `TRUE` or `FALSE` (not `NA`)
#'
#' @param x An object
#' @param x_arg string to label `x` in the error message
#'
#' @returns returns TRUE or throws an error
#' @export
assert_scalar <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!is_scalar(x)) {
    cli::cli_abort("{.arg {x_arg}} must have length 1")
  }

  return(TRUE)
}

#' @rdname assert_scalar
#' @export
assert_scalarish <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!is_scalarish(x)) {
    cli::cli_abort("{.arg {x_arg}} must have length 1")
  }

  return(TRUE)
}

#' @rdname assert_scalar
#' @export
assert_scalar_character <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_scalar_character(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a single string")
  }

  return(TRUE)
}

#' @rdname assert_scalar
#' @export
assert_flag <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_bool(x)) {
    cli::cli_abort("{.arg {x_arg}} must be {.val {TRUE}} or {.val {FALSE}}")
  }

  return(TRUE)
}



#' Common Assert Helpers
#'
#' Assert helpers for common checks
#' * `assert_identical()` throws an error if two objects are not identical
#' * `assert_equal()` throws an error if two objects are not equal (see [equal()])
#' * `assert_true()` throws an error if an object is not TRUE
#' * `assert_false()` throws an error if an object is not FALSE
#' * `assert_nonnull()` throws an error if an object is NULL
#'
#' @param x An r object
#' @param target An r object to compare `x` against
#' @param x_arg the name of `x` to use in error messages
#'
#' @returns `TRUE` if the check passes; otherwise an error is thrown.
#' @name assert_helpers
NULL

#' @rdname assert_helpers
#' @export
assert_identical <- function(x, target) {
  if(!identical(x, target)) {
    cli::cli_abort("The value {.val {x}} is not identical to the target {.val {target}}")
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_equal <- function(x, target) {
  if(x %not% target) {
    cli::cli_abort("The value {.val {x}} is not equal to the target {.val {target}}")
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_true <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_true(x)) {
    cli::cli_abort("{.arg {x_arg}} is not {.val TRUE}")
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_false <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_false(x)) {
    cli::cli_abort("{.arg {x_arg}} is not {.val FALSE}")
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_nonnull <- function(x, x_arg = rlang::caller_arg(x)) {
  if(is.null(x)) {
    cli::cli_abort("{.arg {x_arg}} is {.val NULL}")
  }

  return(TRUE)
}

