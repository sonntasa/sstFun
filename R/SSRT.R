#' @title Mean Estimation of the SSRT
#'
#' @description Estimates the SSRT with the mean method: mean go RT minus the
#'  mean SSD. This assumes that p(response | signal) = 0.5.
#' @importFrom rlang := .env .data
#' @import dplyr
#' @import cli
#' @param dat a dataframe with one row per trial.
#' @param participant column containing the participant identifier.
#' @param trial_type column containing the trial type ("go" vs. "stop").
#' @param corr logical column, TRUE if the trial was correct.
#' @param ssd column containing the stop-signal delay.
#' @param rt column containing the reaction times.
#' @param err_exc logical; if TRUE, incorrect trials are excluded from the
#'  analysis
#' @param rt_max maximal bound of the RT window.
#' @param replace_slow boolean that indicates whether slow values should be
#'  replaced with the slowest correct RT, to correct distribution (see
#'  Verbruggen et al., 2019)
#' @param mid_run logical; if TRUE, the mid-run SSD estimate is subtracted
#'  from the mean go RT, otherwise the mean SSD.
#' @param return_full logical; if TRUE the full data set is returned
#' @return a dataframe with one row per participant: `mean_rt` and `SSRT`. If
#'  return_full is set, the full data frame is returned.
#' @param trial_labels labels for go and stop trials
#' @examples
#' set.seed(1)
#' dat <- data.frame(
#'   id = 1,
#'   trial_type = rep(c("go", "stop"), c(60, 20)),
#'   corr = c(rep(TRUE, 60), rep(c(TRUE, FALSE), 10)),
#'   ssd = c(rep(NA, 60), rep(c(100, 150, 200, 150), 5)),
#'   rt = c(round(rnorm(60, 500, 80)), rep(NA, 20))
#' )
#' meanSSRT(dat,
#'   participant = id, trial_type = trial_type, corr = corr,
#'   ssd = ssd, rt = rt
#' )
#' @export
meanSSRT <- function(
  dat,
  participant = id,
  trial_type = trial_type,
  corr = corr,
  ssd = ssd,
  rt = rt,
  rt_max = 600,
  replace_slow = TRUE,
  err_exc = FALSE,
  mid_run = FALSE,
  return_full = FALSE,
  trial_labels = c("stop" = "stop", "go" = "go")
) {
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # check that columns do exist
  check_cols(
    cols = c(
      participant = rlang::as_name(rlang::enquo(participant)),
      trial_type  = rlang::as_name(rlang::enquo(trial_type)),
      corr        = rlang::as_name(rlang::enquo(corr)),
      ssd         = rlang::as_name(rlang::enquo(ssd)),
      rt          = rlang::as_name(rlang::enquo(rt))
    ),
    dat = dat
  )

  # check logical columns
  check_logical(replace_slow, "replace_slow")
  check_logical(err_exc, "err_exc")
  check_logical(mid_run, "mid_run")
  check_logical(return_full, "return_full")

  # RT limits
  check_rt_lims(rt_max)

  # check the trial_type levels
  check_trial_labels(dat, {{ trial_type }}, trial_labels)

  # warning for improper usage
  warn_mid_run(mid_run, convention = "mean")

  # replace slow trials (rt > rt_max or is.na(rt))
  if (replace_slow) {
    dat <- replace_slow_go(
      dat,
      {{ participant }},
      {{ trial_type }},
      {{ corr }},
      {{ rt }},
      rt_max,
      trial_labels[["go"]]
    )
  }

  # column to rule them all, column to find them, bring them all and in the darkness bind them
  by_col <- rlang::as_name(rlang::enquo(participant))

  # mid-run avg
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }},
    stop_value  = trial_labels[["stop"]],
    return_full = return_full
  )

  # exclude errors
  if (err_exc) {
    dat <- dat |> dplyr::filter({{ trial_type }} == .env$trial_labels[["stop"]] | {{ corr }})
  }

  # heavy lifting
  dat <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      mean_rt = mean(
        {{ rt }}[{{ trial_type }} == .env$trial_labels[["go"]]],
        na.rm = TRUE
      ),
      mean_ssd = mean({{ ssd }}[{{ trial_type }} == .env$trial_labels[["stop"]]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(dat_mid_run, by = by_col) |>
    dplyr::mutate(
      ssrt = if (mid_run) mean_rt - mid_run_estimate else mean_rt - mean_ssd,
    ) |>
    dplyr::mutate(
      mean_rt = round(mean_rt),
      mean_ssd = round(mean_ssd),
      ssrt = round(ssrt)
    )

  return(
    if (return_full) {
      dat
    } else {
      dat |> dplyr::select({{ participant }}, ssrt)
    }
  )
}

#' @title Integration Method of computing the SSRT
#'
#' @description utilises the RT distribution of go trials in a
#'  Stop-Signal task to estimate the Stop-Signal Reaction Time using the
#'  distribution of go-trials (with replacement of go-omissions) and the
#'  probability of giving a response when a signal is present for each
#'  participant (see Verbruggen et al., 2019).
#' @importFrom rlang := .env .data
#' @import dplyr
#' @import cli
#' @param dat a dataframe containing id number, rt, accuracy, the conditions
#'  and stop-signal delays
#' @param participant Name of the column containing the personal identifier.
#' @param trial_type the column that reflects the current trial type (stop vs. go)
#' @param corr boolean that reflects whether the current trial is Correct
#' @param rt_max maximum RT boundary to determine slow responses
#' @param ssd Name of the column containing the current stop signal delay
#' @param rt Reaction times
#' @param replace_slow boolean that indicates whether slow values should be
#'  replaced with the slowest correct RT, to correct distribution (see
#'  Verbruggen et al., 2019)
#' @param mid_run boolean whether the mid-run average should be used to compute
#'  the SSD
#' @param return_full boolean that indicates whether the full array of variables
#'  should be returned
#' @return a dataframe containing the id and an estimate of the SSRT. If
#'  return_full is set:  nth reaction time, used to compute the SSRT, the mean
#'  Stop Signal delay, the p(response | signal), (the mid-run estimate of the
#'  SSD, the number of runs that went into the estimation of the SSD) and the
#'  estimated SSRT.
#' @param trial_labels labels for go and stop trials
#' @examples
#' set.seed(1)
#' dat <- data.frame(
#'   id = 1,
#'   trial_type = rep(c("go", "stop"), c(60, 20)),
#'   corr = c(rep(TRUE, 60), rep(c(TRUE, FALSE), 10)),
#'   ssd = c(rep(NA, 60), rep(c(100, 150, 200, 150), 5)),
#'   rt = c(round(rnorm(60, 500, 80)), rep(NA, 20))
#' )
#' intSSRT(dat,
#'   participant = id, trial_type = trial_type, corr = corr,
#'   ssd = ssd, rt = rt, mid_run = FALSE
#' )
#' @export
intSSRT <- function(
  dat,
  participant = id,
  trial_type = trial_type,
  corr = corr,
  ssd = ssd,
  rt = rt,
  replace_slow = TRUE,
  rt_max = 600,
  mid_run = FALSE,
  return_full = FALSE,
  trial_labels = c("stop" = "stop", "go" = "go")
) {
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # check that necessary columns exist in data
  check_cols(
    cols = c(
      participant = rlang::as_name(rlang::enquo(participant)),
      trial_type  = rlang::as_name(rlang::enquo(trial_type)),
      corr        = rlang::as_name(rlang::enquo(corr)),
      ssd         = rlang::as_name(rlang::enquo(ssd)),
      rt          = rlang::as_name(rlang::enquo(rt))
    ),
    dat = dat
  )

  # check logical columns
  check_logical(replace_slow, "replace_slow")
  check_logical(mid_run, "mid_run")
  check_logical(return_full, "return_full")

  # check rt lims
  check_rt_lims(rt_max)

  # check the trial_type levels
  check_trial_labels(dat, {{ trial_type }}, trial_labels)

  # warning for improper usage
  warn_mid_run(mid_run, convention = "mean")

  # column to bind by in the darkness
  by_col <- rlang::as_name(rlang::enquo(participant))

  # replace slow trials (rt > rt_max or is.na(rt))
  if (replace_slow) {
    dat <- replace_slow_go(
      dat,
      {{ participant }},
      {{ trial_type }},
      {{ corr }},
      {{ rt }},
      rt_max,
      trial_labels[["go"]]
    )
  } else {
    cli::cli_warn(
      c(
        "Not replacing slow trials goes against the consensus guide. Slow trials
        (NAs) are excluded from the RT distribution, which may bias the SSRT.",
        "i" = "This function is only provided for methodological comparison."
      )
    )
  }

  # mid-run avg
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }},
    stop_value  = trial_labels[["stop"]],
    return_full = return_full
  )

  # heavy lifting
  dat_ssrt <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      p_resp = mean(!{{ corr }}[{{ trial_type }} == .env$trial_labels[["stop"]]], na.rm = TRUE),
      mean_ssd = mean({{ ssd }}[{{ trial_type }} == .env$trial_labels[["stop"]]], na.rm = TRUE),
      n_go_rt = sum(!is.na({{ rt }}[{{ trial_type }} == .env$trial_labels[["go"]]])),
      nth_rt = sort({{ rt }}[{{ trial_type }} == .env$trial_labels[["go"]]])[max(1L, round(p_resp * n_go_rt))],
      .groups = "drop"
    )
  dat_ssrt <-
    dplyr::left_join(
      x  = dat_ssrt,
      y  = dat_mid_run,
      by = by_col
    ) |>
    dplyr::mutate(
      ssrt = if (mid_run) nth_rt - mid_run_estimate else nth_rt - mean_ssd
    ) |>
    dplyr::mutate(
      p_resp = round(p_resp * 100, 2),
      mean_ssd = round(mean_ssd),
      n_go_rt = n_go_rt,
      nth_rt = round(nth_rt),
      mid_run_estimate = round(mid_run_estimate),
      ssrt = round(ssrt)
    )

  return(
    if (return_full) {
      dat_ssrt
    } else {
      dat_ssrt |> dplyr::select({{ participant }}, ssrt)
    }
  )
}

#' @title Median Method of computing the SSRT
#'
#' @description estimates the SSRT using the median go RT and the mid-run
#'  estimate of the SSD
#' @importFrom rlang := .env .data
#' @import dplyr
#' @import cli
#' @param dat a dataframe containing id number, rt, accuracy, the conditions
#'  and stop-signal delays
#' @param participant Name of the column containing the personal identifier.
#' @param trial_type the column that reflects the current trial type (stop vs. go)
#' @param corr boolean that reflects whether the current trial is Correct
#' @param rt_max maximum RT boundary to determine slow responses
#' @param ssd Name of the column containing the current stop signal delay
#' @param rt Reaction times
#' @param replace_slow boolean that indicates whether slow values should be
#'  replaced with the slowest correct RT, to correct distribution (see
#'  Verbruggen et al., 2019)
#' @param mid_run boolean whether the mid-run average should be used to compute
#'  the SSD
#' @param return_full boolean that indicates whether the full array of variables
#'  should be returned
#' @return a dataframe containing the id, an estimate of the SSRT. If
#'  return_full is set: nth reaction time, used to compute the SSRT, the mean
#'  Stop Signal delay, the p(response | signal), the mid-run estimate of the
#'  SSD, the number of runs that went into the estimation of the SSD and
#'  the estimated SSRT.
#' @param trial_labels labels for go and stop trials
#' @examples
#' set.seed(1)
#' dat <- data.frame(
#'   id = 1,
#'   trial_type = rep(c("go", "stop"), c(60, 20)),
#'   corr = c(rep(TRUE, 60), rep(c(TRUE, FALSE), 10)),
#'   ssd = c(rep(NA, 60), rep(c(100, 150, 200, 150), 5)),
#'   rt = c(round(rnorm(60, 500, 80)), rep(NA, 20))
#' )
#' medSSRT(dat,
#'   participant = id, trial_type = trial_type, corr = corr,
#'   ssd = ssd, rt = rt, mid_run = FALSE
#' )
#' @export
medSSRT <- function(
  dat,
  participant = id,
  trial_type = trial_type,
  corr = corr,
  ssd = ssd,
  rt = rt,
  replace_slow = TRUE,
  rt_max = 600,
  mid_run = TRUE,
  return_full = FALSE,
  trial_labels = c("stop" = "stop", "go" = "go")
) {
  # double check dat, needs to be a data frame
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # check that needed columns exist
  check_cols(
    cols = c(
      participant = rlang::as_name(rlang::enquo(participant)),
      trial_type  = rlang::as_name(rlang::enquo(trial_type)),
      corr        = rlang::as_name(rlang::enquo(corr)),
      ssd         = rlang::as_name(rlang::enquo(ssd)),
      rt          = rlang::as_name(rlang::enquo(rt))
    ),
    dat = dat
  )

  # check logical columns
  check_logical(replace_slow, "replace_slow")
  check_logical(mid_run, "mid_run")
  check_logical(return_full, "return_full")

  # check rt lims
  check_rt_lims(rt_max)

  # check the trial_type levels
  check_trial_labels(dat, {{ trial_type }}, trial_labels)

  # warning for improper usage
  warn_mid_run(mid_run, convention = "mid-run")

  # id column name to bind by later
  by_col <- rlang::as_name(rlang::enquo(participant))

  # replace slow trials (rt > rt_max or is.na(rt))
  if (replace_slow) {
    dat <- replace_slow_go(
      dat,
      {{ participant }},
      {{ trial_type }},
      {{ corr }},
      {{ rt }},
      rt_max,
      trial_labels[["go"]]
    )
  } else {
    cli::cli_warn(
      c(
        "Not replacing slow trials goes against the consensus guide. Slow trials
        (NAs) are excluded from the RT distribution, which may bias the SSRT.",
        "i" = "This function is only provided for methodological comparison."
      )
    )
  }

  # mid-run avg
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }},
    stop_value  = trial_labels[["stop"]],
    return_full = return_full
  )

  # this does the "heavy-lifting"
  dat_ssrt <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      p_resp = mean(!{{ corr }}[{{ trial_type }} == .env$trial_labels[["stop"]]], na.rm = TRUE),
      mean_ssd = mean({{ ssd }}[{{ trial_type }} == .env$trial_labels[["stop"]]], na.rm = TRUE),
      n_go_rt = sum(!is.na({{ rt }}[{{ trial_type }} == .env$trial_labels[["go"]]])),
      med_rt = stats::median({{ rt }}[{{ trial_type }} == .env$trial_labels[["go"]]], na.rm = TRUE),
      .groups = "drop"
    )
  dat_ssrt <-
    dplyr::left_join(
      x  = dat_ssrt,
      y  = dat_mid_run,
      by = by_col
    ) |>
    dplyr::mutate(
      ssrt = if (mid_run) med_rt - mid_run_estimate else med_rt - mean_ssd
    ) |>
    dplyr::mutate(
      p_resp = round(p_resp * 100, 2),
      mean_ssd = round(mean_ssd),
      n_go_rt = n_go_rt,
      med_rt = round(med_rt),
      mid_run_estimate = round(mid_run_estimate),
      ssrt = round(ssrt)
    )

  return(
    if (return_full) {
      dat_ssrt
    } else {
      dat_ssrt |> dplyr::select({{ participant }}, ssrt)
    }
  )
}
