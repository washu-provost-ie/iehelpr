#' More Lenient version of `identical()`
#'
#' `identical()` is very strict, requiring all classes and attributes to the exactly the same. `equal()` is a
#' slightly more lenient version that first attempts coerce the two objects to a common [vctrs] ptype before testing
#' whether they are identical. `%is%` is just a convenient inline version of `equal()` and `%not%` a convenient
#' negation of `%is%``
#'
#' @param x,y R objects
#'
#' @returns TRUE or FALSE
#' @export
equal <- function(x, y) {
  ptype <- rlang::catch_cnd(vctrs::vec_ptype2(x, y), classes = "vctrs_error")

  if(rlang::is_error(ptype)) {
    return(FALSE)
  }

  c(x, y) %<-% vctrs::vec_cast_common(x, y)
  identical(x, y)
}

#' @rdname equal
#' @export
`%is%` <- \(x, y) equal(x, y)

#' @rdname equal
#' @export
`%not%` <- \(x, y) !equal(x, y)

#' @rdname equal
#' @export
`%is_in%` <- function(x, table) {
  purrr::map_lgl(x, .f = \(el) {

  })
  x %in% table
}

l <- c("foo", "bar", "baz", "1")
t <- list("foo", 1, "bar")

l %is_in% t


#' Object Length Checks
#'
#' Convenience functions to check important length thresholds, complementing [rlang::is_empty()]
#' * [rlang::is_empty()] - is the length 0?
#' * `not_empty()` - is the length > 0
#' * `is_scalar()` - is the length exactly 1?
#' * `is_multiple()` - is the length > 1?
#' * `is_length()` - is the length equal to a specified target
#' * `are_lengths_equal()` - are two objects of equal length?
#'
#' @param x,y R objects
#' @param len the target length to check for
#'
#' @returns TRUE or FALSE
#' @name length_checks
NULL

#' @rdname length_checks
#' @export
is_length <- function(x, len) {
  identical(length(x), as.integer(len))
}

#' @rdname length_checks
#' @export
not_empty <- function(x) {
  length(x) > 0
}

#' @rdname length_checks
#' @export
is_scalar <- function(x) {
  length(x) == 1
}

#' @rdname length_checks
#' @export
is_multiple <- function(x) {
  length(x) >= 2
}

#' @rdname length_checks
#' @export
are_lengths_equal <- function(x, y) {
  identical(length(x), length(y))
}


#' Is an object characterish or integerish?
#'
#' `is_characterish()` tests whether its input is either character or factor. `is_integerish2()`
#' tests whether its input is either an integer or a double that could be represented as an
#' integer (i.e., a whole number). Unlike [rlang::is_integerish()], `is_integerish2()` returns
#' `FALSE` for factors and dates (`Date` objects; see [lubridate::is.Date()]). Other classed numbers, such
#' as date-times (`POSIXct`) and `difftime`s, are not excluded, so they count if they hold whole numbers.
#'
#' @param x A vector
#'
#' @returns TRUE or FALSE
#' @export
is_characterish  <- function(x) {
  is.character(x) || is.factor(x)
}

#' @rdname is_characterish
#' @export
is_integerish2 <- function(x) {
  if(is.factor(x) || lubridate::is.Date(x)) {
    return(FALSE)
  }

  return(rlang::is_integerish(x))
}


#' Check Whether an Index Is Valid for an Object
#'
#' `are_indices_valid()` checks whether every element of `idx` can be used to index `target`. Returns `TRUE`
#' if `idx` is one of:
#' * a character vector in which all elements are names in `target`
#' * a numeric vector in which all elements are positions in `target` (i.e., whole numbers in the range
#' of 1:length(target))
#' * a logical vector the same length as `target`
#' Returns `FALSE` if none of those criteria for valid indices are met
#'
#' @param idx The index to check: whole numbers, a character vector of names, or a logical vector.
#' @param target The object `idx` will be used on, such as a data frame, list, or vector. For a data frame,
#'   positions, names, and the logical mask refer to columns.
#'
#' @returns A single `TRUE` or `FALSE`. Errors if `target` is empty (length 0, e.g. `NULL` or a data frame
#'   with no columns)
#' @export
#'
#' @examples
#' df <- tibble::tibble(id = 1, name = "a", score = 2)
#'
#' are_indices_valid(c(1, 3), df)
#' are_indices_valid(4, df)
#'
#' are_indices_valid(c("score", "id"), df)
#' are_indices_valid(c("score", "nope"), df)
#'
#' # a logical index must have one value per column
#' are_indices_valid(c(TRUE, FALSE, TRUE), df)
#' are_indices_valid(TRUE, df)
are_indices_valid <- function(idx, target) {
  if(rlang::is_empty(target)) {
    cli::cli_abort("{.arg target} is empty")
  }

  if(is_integerish2(idx)) {
    return(all(idx %in% seq_along(target)))
  }

  if(is.character(idx)) {
    if(!rlang::is_named(target)) {
      return(FALSE)
    }

    return(all(idx %in% names(target)))
  }

  if(is.logical(idx)) {
    return(are_lengths_equal(idx, target))
  }

  return(FALSE)
}

#' Is an Object Scalar or a Formula
#'
#' This test expands the definition of "scalar" to include a single formula. Even though formulas are
#' technically length 2 or 3, it often makes sense to think of them as single element. `is_scalarish()`
#' facilitates this by testing whether something is either a "real scalar" or a formula.
#'
#' @param x An object
#'
#' @returns TRUE or FALSE
#' @export
is_scalarish <- function(x) {
  is_scalar(x) || rlang::is_formula(x)
}

#' Check Whether an Object is "Flat"
#'
#' A flat object is a vector or a list whose elements are all scalar atomic elements and/or individual formulas
#' (although formulas technically have length 2 or 3 this check treats a formula as a single object)
#'
#' @param x A list or vector
#'
#' @returns TRUE or FALSE
#' @export
is_flat <- function(x) {
  for(el in x) {
    if(!rlang::is_scalar_atomic(el) && !rlang::is_formula(el)) {
      return(FALSE)
    }
  }

  return(TRUE)
}

#' Convert A Vector or Flat List
#'
#' Given a vector or a flat list, this function converts to a vector of a given ptype. This is especially
#' useful for combining lists of length-1 elements into a vector. If no ptype provided, the conversion will
#' be to the common ptype.
#'
#' The following variants enforce conversion to specific types of vectors:
#' * as_chr() to character(0)
#' * as_dbl() to double(0)
#' * as_int() to integer(0)
#' * as_lgl() to logical(0)
#' * as_fct() to factor(0)
#'
#' @param x A vector or flat list
#' @param .ptype optional, the target ptype for the conversion
#' @param levels optional character vector specifying factor levels. If not provided, levels will be all
#' values that appear in `x`
#'
#' @returns A vector
#' @export
as_vec <- function(x, .ptype = NULL) {
  if(!is_flat(x)) {
    cli::cli_abort("`x` must be flat")
  }

  vctrs::vec_c(!!!x, .ptype = .ptype)
}

#' @rdname as_vec
#' @export
as_chr <- \(x) as_vec(x, .ptype = character(0))

#' @rdname as_vec
#' @export
as_dbl <- \(x) as_vec(x, .ptype = double(0))

#' @rdname as_vec
#' @export
as_int <- \(x) as_vec(x, .ptype = integer(0))

#' @rdname as_vec
#' @export
as_lgl <- \(x) as_vec(x, .ptype = logical(0))

#' @rdname as_vec
#' @export
as_fct <- function(x, levels = NULL) {
  x <- as_chr(x)

  if(is.null(levels)) {
    return(factor(x))
  }

  if(is_setdiff(x, levels)) {
    cli::cli_abort("{.arg levels} must contain all values of {.arg x}")
  }

  return(factor(x, levels = levels))
}


#' Is There a Set Difference?
#'
#' Test whether there is a setdiff. Returns `TRUE` if `x` has any items that are not in `y`
#'
#' @param x,y vectors
#'
#' @returns TRUE or FALSE
#' @export
is_setdiff <- function(x, y) {
  not_empty(setdiff(x, y))
}


#' Attempt to Return a Single regex match
#'
#' A variant of [stringr::str_subset()] to use when you want or expect to return a single string that
#' matches `pattern`.
#' This function always throws an error when more than one value of `string` matches `pattern`. Use the
#' `empty` argument to control what happens when there are no matches.
#'
#' @param string A character vector
#' @param pattern A single regex pattern
#' @param empty Controls what happens when no matches occur. By default ("error") an error is thrown.
#' You can also choose to return `pattern` or return `NA`
#'
#' @returns A single string
#' @export
str_subset1 <- function(string, pattern, empty = c("error", "return_pattern", "return_na")) {
  empty <- rlang::arg_match(empty)

  assert_scalar_character(pattern)
  string <- unique(string)

  match <- stringr::str_subset(string, pattern = pattern)

  if(is_scalar(match)) {
    return(match)
  }

  if(is_multiple(match)) {
    cli::cli_abort(c("More than one string in {.arg string} matches {.arg pattern}",
                     "i" = "matching strings are {.val {match}}",
                     "i" = "update the {.arg pattern} {.val {pattern}} to match only one string"))
  }

  if(empty %is% "error") {
    cli::cli_abort(c("No strings in {.arg string} match {.arg pattern}",
                     "i" = "the {.arg pattern} is {.val {pattern}}"))
  }

  if(empty %is% "return_pattern") {
    cli::cli_inform("No values match the pattern {.val {pattern}}.")
    out <- pattern
  } else {
    cli::cli_inform("No matches, returning {.val {NA}}")
    out <- NA_character_
  }

  return(out)
}


#' Use a Pattern to "hook" the Matching Value
#'
#' Given a pattern and set of candidate values, `hook()` returns the single matching value. This is
#' designed to be helper function that facilitates users' ability to use a (short) regex pattern as a
#' stand-in for a (possibly long) full value (e.g. a filename). It provides safety by ensuring that the
#' pattern "hooks" a single value (presumably the one the user intended the pattern to represent.)
#' This function always throws an error when `pattern` matches more than one value in `vals`. Use the
#' `empty` argument to control what happens when there are no matches.
#' `hook_each()` is a vectorized function that runs `hook()` on each element of the input vector
#'
#' `hook()` is really just a wrapper for [str_subset1()] with the arguments renamed and
#' rearranged to more intuitively match the use case (using a single pattern to retrieve a
#' single candidate value)
#'
#' @param pattern a single regex pattern
#' @param patterns a character vector of regex patterns
#' @param table a vector of candidate values
#' @param empty Controls what happens when no matches occur. By default ("error") an error is thrown.
#' You can also choose to return `pattern` or return `NA`
#'
#' @returns A single string
#' @export
hook <- function(pattern, table, empty = c("error", "return_pattern", "return_na")) {
  str_subset1(table, pattern = pattern, empty = empty)
}

#' @rdname hook
#' @export
hook_each <- function(patterns, table, empty = c("error", "return_pattern", "return_na")) {
  purrr::map_chr(patterns, .f = \(pattern) hook(pattern, table = table, empty = empty))
}


#' Is an Expression or Quosure evaluable?
#'
#' Tests whether an expression or quosure can be evaluated with [rlang::eval_tidy()].
#'
#' @param expr An expression or quosure
#'
#' @returns TRUE or FALSE
#' @export
is_evaluable <- function(expr) {
  res <- try(rlang::eval_tidy(expr), silent = TRUE)
  !inherits(res, "try-error")
}

#' Check Whether a Quosure is Storing a Waiver Object
#'
#' Check whether an expression or quosure evaluates to `waiver()`. This is useful for arguments
#' captured with [rlang::enexpr()] or [rlang::enquo()] to check whether the captured argument
#' was actually [waiver()]
#'
#' @param quo A quosure or expression
#'
#' @returns TRUE or FALSE
#' @export
quo_is_waiver <- function(quo) {
  if(!is_evaluable(quo)) {
    return(FALSE)
  }

  is_waiver(rlang::eval_tidy(quo))
}


#' Clear Variables from the Global Environment
#'
#' `clear()` clears all variables from the global environment, except for functions and database
#' connections. `clear_all()` removes everything, including functions and database connections.
#' `clear_except()` removes everything (including functions and database connections), except for
#' the objects specific in `...`
#'
#' @param ... For `clear_except()`, variables to retain in the global environment.
#'
#' @returns No return value - updates the global environment
#' @export
clear <- function() {
  env <- rlang::global_env()

  funs <- lsf.str(pos = env)
  connections <- ls.str(pos = env) |>
    stringr::str_subset(pattern = "conn_")

  clear_except(!!!funs, !!!connections, env = env)
}

#' @rdname clear
#' @export
clear_all <- function() {
  e <- rlang::global_env()
  obj <- ls.str(pos = e)

  if("conn_dw" %in% obj) {
    DBI::dbDisconnect(e$conn_dw)
  }

  if("conn_sis" %in% obj) {
    DBI::dbDisconnect(e$conn_sis)
  }

  clear_except()
}

#' @rdname clear
#' @export
clear_except <- function(...) {
  env <- rlang::global_env()

  keep_obj <- rlang::enexprs(...) |>
    purrr::map_chr(.f = rlang::as_name)

  obj <- ls.str(pos = env)
  rm_obj <- setdiff(obj, keep_obj)
  rm(list = rm_obj, pos = env)
}


#' Ensure Elements have a Certain Prefix or Suffix
#'
#' Given a vector and prefix/suffix, these functions add the given prefix/suffix to any items
#' that are missing them. To consider the prefix/suffix to be present, the specified `sep` character
#' e.g., ("_", ".") must also be present, separating the prefix/suffix from the core text
#'
#' @param x a character vector
#' @param prefix,suffix a string. If `sep` is included at the end of prefix or beginning of suffix, it is ignored
#' @param sep a character or string separating the prefix/suffix from the core text
#'
#' @returns a character vector
#' @export
ensure_prefix <- function(x, prefix, sep = "_") {
  # if `sep` was included as part of the prefix, remove it
  sep_pattern <- paste0("\\", sep, "$")
  prefix <- stringr::str_remove_all(prefix, pattern = sep_pattern)

  pattern <- paste0("^", prefix, "\\", sep)
  has_prefix <- stringr::str_detect(x, pattern = pattern)
  x[!has_prefix] <- paste0(prefix, sep, x[!has_prefix])
  return(x)
}

#' @rdname ensure_prefix
#' @export
ensure_suffix <- function(x, suffix, sep = "_") {
  # if `sep` was included as part of the suffix, remove it
  sep_pattern <- paste0("^\\", sep)
  suffix <- stringr::str_remove_all(suffix, pattern = sep_pattern)

  pattern <- paste0("\\", sep, suffix, "$")
  has_suffix <- stringr::str_detect(x, pattern = pattern)
  x[!has_suffix] <- paste0(x[!has_suffix], sep, suffix)
  return(x)
}


#' Scalar `if`/`else` That Returns Any Object
#'
#' `ifelse1()` returns `yes` if `test` is `TRUE` and `no` if `test` is `FALSE`. It is a compact,
#' single-condition alternative to [ifelse()] and [dplyr::if_else()] for choosing between two
#' values. Unlike those functions, it is not vectorized, and `yes` and `no` are returned unchanged,
#' so they can be any R object: vectors of any length, lists, functions, symbols, or `NULL`.
#'
#' @param test A single `TRUE` or `FALSE`. Anything else (including `NA`) is an error.
#' @param yes Object to return when `test` is `TRUE`.
#' @param no Object to return when `test` is `FALSE`.
#'
#' @returns `yes` or `no`, unchanged.
#' @export
#'
#' @examples
#' ifelse1(TRUE, "Fall", "Spring")
#'
#' # yes and no can be any object, e.g. functions
#' read_fn <- ifelse1(FALSE, readRDS, utils::read.csv)
#' identical(read_fn, utils::read.csv)
#'
#' # only the chosen branch is evaluated
#' ifelse1(FALSE, stop("never evaluated"), "no")
ifelse1 <- function(test, yes, no) {
  assert_flag(test)

  if(test %is% TRUE) {
    return(yes)
  } else {
    return(no)
  }
}

#' Which Elements Are Exactly `TRUE` or `FALSE`
#'
#' Element-wise versions of [rlang::is_true()] and [rlang::is_false()]. `are_true()` tests whether each element
#' of `x` is exactly `TRUE`, and `are_false()` whether each element is exactly `FALSE`. Unlike `x == TRUE`, they
#' never return `NA`, and they work on lists as well as atomic vectors.
#'
#' An element counts only if it is identical to a single `TRUE` (or `FALSE`). So `NA`, `NULL`, numbers like `1`
#' or `0`, strings like `"TRUE"`, factors, logical vectors of length 2 or more (in a list), and values with extra
#' attributes all give `FALSE`.
#'
#' @param x A vector or list. For a data frame, each column is one element.
#'
#' @returns A logical vector the same length as `x`, with no `NA`s, keeping the names of `x`.
#' @export
#'
#' @examples
#' are_true(c(TRUE, FALSE, NA))
#' are_false(c(TRUE, FALSE, NA))
#'
#' # lists: only a single TRUE/FALSE counts
#' are_true(list(TRUE, 1, "TRUE", c(TRUE, TRUE), NULL))
are_true <- function(x) {
  out <- purrr::map_lgl(x, .f = rlang::is_true)
  return(out)
}

#' @rdname are_true
#' @export
are_false <- function(x) {
  out <- purrr::map_lgl(x, .f = rlang::is_false)
  return(out)
}


#' Convert Between Column Positions and Names
#'
#' `i_to_nm()` returns the name at position `i` of `data`, and `nm_to_i()` returns the position(s) of the name
#' `nm`. They are small helpers for moving between the two ways of referring to a column (or any named
#' element). Each takes a single position or name; use [pos_select()] to work with several columns at once.
#'
#' @param i A single position: a whole number from 1 to the number of names in `data`.
#' @param nm A single name (a string).
#' @param data A data frame or named vector/list
#'
#' @returns `i_to_nm()` returns a string, `nm_to_i()` returns an integer vector - usually length 1 but could be
#' longer if `nm` is the name of more than one element in `data` or length 0 if the name doesn't appear in `data`
#' @export
#'
#' @examples
#' df <- tibble::tibble(id = 1, name = "a", score = 2)
#'
#' i_to_nm(3, df)
#' nm_to_i("score", df)
#'
#' # no match
#' nm_to_i("nope", df)
i_to_nm <- function(i, data) {
  assert_named(data)
  assert_scalar_integerish(i)

  nms <- names(data)
  n <- length(nms)
  if(is.na(i) || i < 1 || i > n) {
    cli::cli_abort("{.arg i} must be a whole number between 1 and {n} (the number of elements), not {.val {i}}.")
  }

  return(nms[i])
}

#' @rdname i_to_nm
#' @export
nm_to_i <- function(nm, data) {
  assert_named(data)
  assert_scalar_character(nm)

  out <- which(names(data) == nm)
  return(out)
}
