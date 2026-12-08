#' Assert Scalar Types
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
#' @name assert_helpers
NULL

#' @rdname assert_identical
#' @export
assert_identical <- function(x, target) {
  if(!identical(x, target)) {
    cli::cli_abort("The value {.val x} is not identical to the target {.val target}")
  }

  return(TRUE)
}

#' @rdname assert_identical
#' @export
assert_equal <- function(x, target) {
  if(x %not% target) {
    cli::cli_abort("The value {.val x} is not equal to the target {.val target}")
  }

  return(TRUE)
}

#' @rdname assert_identical
#' @export
assert_true <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_true(x)) {
    cli::cli_abort("{.arg {x_arg}} is not {.val TRUE}")
  }

  return(TRUE)
}

#' @rdname assert_identical
#' @export
assert_false <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_false(x)) {
    cli::cli_abort("{.arg {x_arg}} is not {.val FALSE}")
  }

  return(TRUE)
}

#' @rdname assert_identical
#' @export
assert_nonnull <- function(x, x_arg = rlang::caller_arg(x)) {
  if(is.null(x)) {
    cli::cli_abort("{.arg {x_arg}} is {.val NULL}")
  }

  return(TRUE)
}

