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
    rlang::abort(c(
      "Column(s) not found in `dat`.",
      x = paste0("`", names(bad_cols), "` -> `", bad_cols, "`"),
      i = paste("Available:", paste(names(dat), collapse = ", "))
    ))
  }
}
