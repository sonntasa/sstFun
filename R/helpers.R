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
#'  function aborts via [cli::cli_abort()] and does not return.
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
check_cols <- function(cols, dat, call = rlang::caller_env()) {
  bad <- cols[!cols %in% names(dat)]
  if (length(bad) == 0) {
    return(invisible(NULL))
  }

  esc <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  msgs <- paste0("{.arg ", names(bad), "} maps to missing column {.val ", esc(bad), "}.")

  cli::cli_abort(
    c(
      "Column(s) not found in {.arg dat}.",
      rlang::set_names(msgs, rep("x", length(msgs))),
      "i" = "Available columns: {.field {names(dat)}}"
    ),
    call = call
  )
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
check_logical <- function(x, arg, call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort("{.arg {arg}} must be `TRUE` or `FALSE`.", call = call)
  }
  invisible(NULL)
}

#' Check that RT limits are sensible
#'
#' @description Internal helper that verifies that supplied RT limits are
#'  sensible values. If the supplied values
#'  do not meet these requirements, it aborts with an informative error
#'  message identifying the issue.
#'
#' @param rt_max The max RT value
#' @param rt_min The min RT value
#' @param call The caller env to pass along to the informative error message
#'
#' @return `NULL`, invisibly, if the value is valid. Otherwise, the function
#'  aborts via [cli::cli_abort()] and does not return.
#'
#' @keywords internal
#' @noRd
check_rt_lims <- function(rt_max, rt_min = NULL, call = rlang::caller_env()) {
  ok <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x)
  if (!ok(rt_max) || (!is.null(rt_min) && !ok(rt_min))) {
    cli::cli_abort("{.arg rt_min} and {.arg rt_max} must be single numbers.", call = call)
  }
  if (!is.null(rt_min) && rt_min >= rt_max) {
    cli::cli_abort("{.arg rt_min} must be smaller than {.arg rt_max}.", call = call)
  }
  if (rt_max <= 500 || (!is.null(rt_min) && rt_min >= 300)) {
    cli::cli_warn("RT limits look extreme; consider the defaults.", call = call)
  }
  invisible(NULL)
}

#' Check that trial labels occur in the trial type column
#'
#' @description Internal helper that verifies that every label the user
#'  declared for the trial types (e.g. the codings for go and stop trials)
#'  actually occurs in the trial type column of `dat`. This prevents silent
#'  failures: with a mismatched coding (e.g. `"Stop"` vs. `"stop"`), the
#'  subsetting by trial type would select no rows and every estimate would
#'  become `NaN`. If any label is absent, it aborts with an informative error.
#'
#'  The check only works in one direction: it does not complain about values
#'  in the column that are *not* listed in `trial_labels`.
#'
#' @param dat a data frame with one row per trial. The column given in
#'  `trial_type` must exist in it (see `check_cols()`).
#' @param trial_type column containing the trial type.
#' @param trial_labels a named character vector with the labels that have to occur
#'  in `trial_type` (e.g. `c(go = "go", stop = "stop")`).
#' @param call The caller env to pass along to the informative error message.
#'
#' @return `NULL`, invisibly, if all labels are present. Otherwise, the
#'  function aborts via [cli::cli_abort()] and does not return.
#'
#' @keywords internal
#' @noRd
check_trial_labels <- function(dat,
                               trial_type,
                               trial_labels,
                               call = rlang::caller_env()) {
  structure_ok <- \(labels) all(c("stop", "go") %in% names(labels))
  labels_ok <- \(type, labels) all(unname(labels) %in% as.character(type))

  if (!structure_ok(trial_labels)) {
    cli::cli_abort(
      c("{.arg trial_labels} must be a named character vector.",
        "x" = "It needs elements named {.val go} and {.val stop}",
        "i" = "For example: {.code c(go = \"Go\", stop = \"Stop\")}."
      ),
      call = call
    )
  }

  if (!labels_ok(dplyr::pull(dat, {{ trial_type }}), trial_labels)) {
    cli::cli_abort(
      "{.arg trial_type} must contain all values in {.arg trial_labels}.",
      call = call
    )
  }
  invisible(NULL)
}

#' Check the internal consistency of SSD and SSRT estimation method
#'
#' @description Internal helper that verifies that the chosen SSD estimate is
#'  internally consistent with the chosen estimation method. If the estimators
#'  do not meet these requirements, it gives an informative warning
#'  message identifying the issue.
#'
#' @param mid_run logical indicating whether the mid-run estimate is used
#' @param convention string that holds the convention
#' @param call The caller env to pass along to the informative error message
#'
#' @return `NULL`, invisibly, if the value is valid. Otherwise, the function
#'  warns via [cli::cli_warn()].
#'
#' @keywords internal
#' @noRd
warn_mid_run <- function(mid_run,
                         convention = c("mean", "mid-run"),
                         call = rlang::caller_env()) {
  convention <- match.arg(convention)
  chosen <- if (mid_run) "mid-run" else "mean"

  if (chosen != convention) {
    cli::cli_warn(
      c(
        "You are combining the {chosen} SSD estimate with an SSRT estimator
         that conventionally uses the {convention} SSD.",
        "i" = "This combination is only provided for methodological comparison."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Replace slow and missing go RTs
#'
#' @description Internal helper that implements the replacement of slow and
#'  missing go RTs recommended for the integration and median methods (see
#'  Verbruggen et al., 2019). Within each participant, go trials that are
#'  slower than `rt_max` or that have no RT (go omissions) are assigned the
#'  participant's slowest valid go RT, i.e. the maximum RT over go trials
#'  that are correct and not slow. Stop trials are never modified.
#'
#'  If a participant has no valid go RT to use as a replacement, their slow
#'  and missing go RTs are set to `NA` and a warning lists the affected
#'  participants.
#'
#' @param dat a data frame with one row per trial.
#' @param participant column containing the participant identifier.
#' @param trial_type column containing the trial type (`"go"` vs. `"stop"`).
#' @param corr logical column, `TRUE` if the trial was correct.
#' @param rt column containing the reaction times.
#' @param rt_max a single number; go RTs above this value count as slow.
#' @param call The caller env to pass along to the informative warning message.
#'
#' @return `dat`, ungrouped, with the `rt` column updated. No columns are
#'  added or removed and the row order is unchanged.
#'
#' @keywords internal
#' @noRd
replace_slow_go <- function(dat,
                            participant,
                            trial_type,
                            corr,
                            rt,
                            rt_max,
                            go_label,
                            call = rlang::caller_env()) {
  dat <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::mutate(
      .slow = {{ trial_type }} == go_label & ({{ rt }} > .env$rt_max | is.na({{ rt }})),
      .ref = suppressWarnings(
        max({{ rt }}[!.data$.slow & {{ trial_type }} == go_label & {{ corr }}], na.rm = TRUE)
      ),
      .ref = dplyr::if_else(is.infinite(.data$.ref), NA_real_, .data$.ref),
      {{ rt }} := dplyr::if_else(.data$.slow, .data$.ref, {{ rt }})
    ) |>
    dplyr::ungroup()
  bad <- dat$.slow & is.na(dat$.ref)
  if (any(bad)) {
    ids <- unique(dat[[rlang::as_name(rlang::enquo(participant))]][bad])
    cli::cli_warn(
      c(
        "No valid go RTs to replace slow trials with for {length(ids)} participant{?s}.",
        "i" = "Affected: {.val {ids}}"
      ),
      call = call
    )
  }
  dplyr::select(dat, -".slow", -".ref")
}
