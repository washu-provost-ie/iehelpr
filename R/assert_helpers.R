#' Assert Scalar Types
#'
#' Throw an error unless `x` is a scalar of the expected kind:
#' * `assert_scalar()` - `x` has length 1
#' * `assert_scalarish()` - `x` has length 1 or is a single formula (see [is_scalarish()])
#' * `assert_scalar_character()` - `x` is a single string
#' * `assert_scalar_integerish()` - `x` is a single whole number, stored as an integer or a double
#'   (see [rlang::is_scalar_integerish()]). `NA_integer_` and `NA_real_` pass, but logical `NA` does not.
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
assert_scalar_integerish <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_scalar_integerish(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a single whole number")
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

#' Assert Data Types
#'
#' Throw an error unless `x` has the expected type. These check the type only, not the length, so
#' zero-length vectors and vectors containing `NA` pass. To also require a single value, see
#' [assert_scalar()].
#'
#' The checks look at how `x` is stored ([typeof()]), so classed objects pass when their storage type
#' matches: an integer matrix passes `assert_integer()`, and a date-time (`POSIXct`) or `difftime` passes
#' `assert_double()` (and `assert_integerish()` if it holds whole numbers). The exceptions are:
#' * factors (stored as integers), which fail `assert_integer()` and `assert_integerish()`;
#' * dates (`Date` objects, see [lubridate::is.Date()]), which fail `assert_integer()`, `assert_double()`,
#'   and `assert_integerish()`;
#' * data frames (stored as lists), which fail `assert_list()`.
#'
#' The functions:
#' * `assert_character()` - `x` is a character vector (see [rlang::is_character()]). Factors fail.
#' * `assert_characterish()` - `x` is a character vector or a factor (see [is_characterish()]).
#' * `assert_logical()` - `x` is a logical vector (see [rlang::is_logical()]). A plain `NA` is logical,
#'   so it passes.
#' * `assert_integer()` - `x` is an integer vector, not a factor or date (see [rlang::is_integer()]).
#'   Whole-number doubles such as `1` fail (use `1L`); to accept them, use `assert_integerish()`.
#' * `assert_integerish()` - `x` is an integer vector or a double vector of whole numbers, not a factor or
#'   date (see [is_integerish2()]). `NA`, `Inf`, and `NaN` count as whole numbers, so they pass, but a
#'   plain (logical) `NA` fails.
#' * `assert_double()` - `x` is a double vector, not a date (see [rlang::is_double()]). Integers such as
#'   `1L` fail.
#' * `assert_list()` - `x` is a list that is not a data frame (see [rlang::is_list()]). Data frames and
#'   tibbles fail, and so does `NULL`.
#'
#' @param x An object
#' @param x_arg string to label `x` in the error message
#'
#' @returns `TRUE` if the check passes; otherwise an error is thrown.
#' @name assert_type
#'
#' @examples
#' assert_character(c("a", "b"))
#' assert_characterish(factor("a"))
#' assert_integer(1:3)
#' assert_integerish(c(1, 2))
#' assert_list(list(1, "a"))
#'
#' try(assert_integer(1))
#' try(assert_integerish(2.5))
#' try(assert_double(1L))
#' try(assert_double(as.Date("2026-01-01")))
#' try(assert_list(tibble::tibble(id = 1)))
NULL

#' @rdname assert_type
#' @export
assert_character <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_character(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a character vector, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_logical <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_logical(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a logical vector, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_integer <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_integer(x) || is.factor(x) || lubridate::is.Date(x)) {
    cli::cli_abort("{.arg {x_arg}} must be an integer vector, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_double <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_double(x)|| lubridate::is.Date(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a double vector, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_list <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_list(x) || is.data.frame(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a list, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_characterish <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!is_characterish(x)) {
    cli::cli_abort("{.arg {x_arg}} must be a character vector or factor, not {.obj_type_friendly {x}}")
  }

  return(TRUE)
}

#' @rdname assert_type
#' @export
assert_integerish <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!is_integerish2(x)) {
    cli::cli_abort("{.arg {x_arg}} must contain only whole numbers.")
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
#' * `assert_named()` throws an error if an object is not fully named (see [rlang::is_named()]): it has no
#'   names, or any name is empty (`""`) or `NA`. An empty object counts as named only if it has a (zero-length)
#'   names attribute, so `list()` fails but `setNames(list(), character())` passes.
#' * `assert_notempty()` throws an error if an object has length 0 (see [rlang::is_empty()]), e.g. `NULL`,
#'   `character(0)` or `list()`. A data frame's length is its number of columns, so a data frame with
#'   columns but no rows passes.
#' * `assert_indices_valid()` throws an error if `idx` can't be used to index `target` (see
#'   [are_indices_valid()]): names must all be in a fully named `target`, positions must be whole numbers
#'   from 1 to `length(target)`, and a logical `idx` must be the same length as `target`. It also errors if
#'   `target` is empty.
#'
#' @param x An r object
#' @param target For `assert_identical()` and `assert_equal()`, an r object to compare `x` against. For
#'   `assert_indices_valid()`, the object `idx` will be used on, such as a data frame, list, or vector.
#' @param x_arg the name of `x` to use in error messages
#' @param idx The index to check: whole numbers, a character vector of names, or a logical vector.
#' @param idx_arg,target_arg the names of `idx` and `target` to use in error messages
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

#' @rdname assert_helpers
#' @export
assert_named <- function(x, x_arg = rlang::caller_arg(x)) {
  if(!rlang::is_named(x)) {
    cli::cli_abort(c("{.arg {x_arg}} must be named",
                     "i" = "every element needs a name that is not empty or {.val {NA}}"))
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_notempty <- function(x, x_arg = rlang::caller_arg(x)) {
  if(rlang::is_empty(x)) {
    cli::cli_abort("{.arg {x_arg}} must not be empty (length 0)")
  }

  return(TRUE)
}

#' @rdname assert_helpers
#' @export
assert_indices_valid <- function(idx, target,
                                 idx_arg = rlang::caller_arg(idx),
                                 target_arg = rlang::caller_arg(target)) {
  if(!are_indices_valid(idx, target)) {
    n <- length(target)
    cli::cli_abort(c("{.arg {idx_arg}} is not a valid index for {.arg {target_arg}}",
                     "i" = "use names in {.arg {target_arg}}, whole numbers from 1 to {n}, or a logical vector of length {n}"))
  }

  return(TRUE)
}

