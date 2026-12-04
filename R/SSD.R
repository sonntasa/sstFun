#' @title mid-run average estimation of the SSD
#'
#' @description Estimates the SSD with the mid-run estimates method
#' (Levitt, 1971; Wetherill & Levitt, 1965). To this end, the average mid-point
#' of every second run is used (per participant) to compute the average SSD.
#' @import dplyr
#' @import cli
#' @param dat a dataframe containing id, ssd, trial_type
#' @param participant Name of the column containing the participant identifier.
#' @param trial_type the column that reflects the current trial type (stop vs. go)
#' @param ssd Name of the column containing the current stop signal delay
#' @param trial_labels prevents silent failing, coding of stop and go trials
#' @param every_second boolean use every second run or use all (full) runs
#' @param return_full boolean if TRUE, the full data set is returned.
#' @return returns a mid-run estimate (of the SSD) for each participant. If
#'  return_full is set: a dataframe containing an estimate of the SSD and the
#'  number of runs
#' used to calculate the SSD
#' @examples
#' dat <- data.frame(
#'   id = 1,
#'   trial_type = rep(c(rep("stop", 5), "go"), 10),
#'   ssd = rep(c(100, 150, 200, 150, 100, 100), 10)
#' )
#' mid_run_avg(dat, participant = id, trial_type = trial_type, ssd = ssd)
#' mid_run_avg(dat, participant = id, trial_type = trial_type, ssd = ssd, every_second = FALSE)
#' @export
mid_run_avg <- function(dat,
                        participant = id,
                        trial_type = trial_type,
                        ssd = ssd,
                        trial_labels = c("stop" = "stop", "go" = "go"),
                        every_second = TRUE,
                        return_full = FALSE) {
  # double check dat, needs to be a data frame
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # is every column actually part of dat?
  check_cols(
    cols = c(
      participant = rlang::as_name(rlang::enquo(participant)),
      trial_type  = rlang::as_name(rlang::enquo(trial_type)),
      ssd         = rlang::as_name(rlang::enquo(ssd))
    ),
    dat = dat
  )

  # are all logical items actually of that type
  check_logical(every_second, "every_second")
  check_logical(return_full, "return_full")

  # check the trial_type levels
  check_trial_labels(dat, {{ trial_type }}, trial_labels)

  # saving the stop value
  stop_value <- trial_labels[["stop"]]

  # this does the "heavy-lifting"
  dat <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::filter({{ trial_type }} == .env$stop_value) |>
    dplyr::filter(is.na({{ ssd }} - dplyr::lag({{ ssd }})) | {{ ssd }} != dplyr::lag({{ ssd }})) |>
    dplyr::mutate(
      step_in = {{ ssd }} - dplyr::lag({{ ssd }}),
      step_out = dplyr::lead({{ ssd }}) - {{ ssd }},
      extrema = dplyr::case_when(
        step_in > 0 & step_out < 0 ~ "max",
        step_in < 0 & step_out > 0 ~ "min",
        is.na(step_in) ~ "start",
        TRUE ~ "other"
      )
    ) |>
    dplyr::filter(extrema != "other") |>
    dplyr::mutate(
      run_id  = dplyr::row_number(),
      use_run = if (.env$every_second) run_id %% 2 == 0 else extrema != "start",
      run_avg = dplyr::if_else(use_run, ({{ ssd }} + dplyr::lead({{ ssd }})) / 2, NA_real_)
    ) |>
    dplyr::summarise(
      mid_run_estimate = mean(run_avg, na.rm = TRUE),
      n_runs = sum(!is.na(run_avg))
    )

  return(
    if (return_full) {
      dat
    } else {
      dat |> dplyr::select({{ participant }}, mid_run_estimate)
    }
  )
}
