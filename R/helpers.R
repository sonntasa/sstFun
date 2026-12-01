#' Check that required columns exist in a data frame
#'
#' @description Internal helper that verifies that the columns a user
#'  supplied (typically captured with `rlang::as_name(rlang::enquo(...))`)
#'  are present in `dat`. If any are missing, it aborts with an informative
#'  error that lists each missing argument, the column name it was mapped to,
#'  and the columns that are actually available.
#'
#' @param cols a named character vector. Names are the argument names of the
#'  calling function (e.g. `participant`, `trial_type`) and values are the
#'  column names the user supplied for them.
#' @param dat a data frame whose column names are checked against `cols`.
#'
#' @return `NULL`, invisibly, if all columns are present. Otherwise the
#'  function aborts via [rlang::abort()] and does not return.
#'
#' @examples
#' dat <- data.frame(id = 1, rt = 500)
#' check_cols(c(participant = "id", rt = "rt"), dat)
#' \dontrun{
#' check_cols(c(participant = "id", ssd = "ssd"), dat)
#' }
#'
#' @keywords internal
#' @noRd
check_cols <- function(cols, dat) {
  bad_cols <- cols[!cols %in% names(dat)]
  if (length(bad_cols) > 0) {
    cli::cli_abort(c(
      "Column(s) not found in {.arg dat}.",
      "x" = paste0(
        "{.arg", names(bad_cols), "} maps to missing column {.val ",
        bad_cols, "}."
      ),
      "i" = paste("Available columns:", paste(names(dat), collapse = ", "))
    ))
  }
  invisible(NULL)
}

#' Check that an argument is a single logical value
#'
#' @description Internal helper that verifies that a supplied argument is
#'  a single, non-missing logical value (`TRUE` or `FALSE`). If the argument
#'  does not meet these requirements, it aborts with an informative error
#'  message identifying the argument.
#'
#' @param x The value to check.
#' @param arg A character string giving the name of the argument being checked.
#'
#' @return `NULL`, invisibly, if the value is valid. Otherwise, the function
#'  aborts via [cli::cli_abort()] and does not return.
#'
#' @keywords internal
#' @noRd
check_logical <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be TRUE or FALSE."
    )
  }
  invisible(NULL)
}
