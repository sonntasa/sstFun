#' @title Mean Estimation of the SSRT
#'
#' @description Estimates the SSRT with the mean method: mean go RT minus the
#'  mean SSD. This assumes that p(response | signal) = 0.5.
#' @importFrom rlang := .env .data
#' @param dat a dataframe with one row per trial, containing id, trial_type, a
#'  correct code, the SSD per trial and the RT.
#' @param participant column containing the personal identifier.
#' @param trial_type column containing the trial type ("go" vs. "stop").
#' @param corr boolean that reflects whether the current trial is Correct
#'  (e.g. whether they correctly responded to go trials and omitted responses
#'  on stop trials.)
#' @param ssd column containing the SSD.
#' @param rt column containing the reaction times.
#' @param err_exc logical; if TRUE, incorrect trials are excluded from the
#'  analysis
#' @param rt_max a single number (in ms). Go RTs slower than this value count
#'  as slow and are replaced when `replace_slow = TRUE`. It has no effect
#'  otherwise. The default is an absolute cutoff, so adjust it for populations
#'  with slower responses.
#' @param replace_slow logical; if `TRUE`, go omissions and go RTs slower than
#'  `rt_max` are replaced by the participant's slowest correct go RT that is not
#'  slow. If `FALSE`, omissions are ignored and slow RTs are kept as they are.
#' @param mid_run logical; if TRUE, the mid-run SSD estimate is used to
#'  estimate the SSRT, otherwise the mean SSD.
#' @param return_full logical; if TRUE, the full data set is returned
#'  (e.g. for diagnostic purposes). Otherwise only participant id and SSRT are
#'  returned.
#' @param trial_labels named character vector with elements go and stop
#' @return a dataframe with one row per participant, containing the participant
#'  id and the SSRT. If return_full is set, the full data frame is returned.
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
  dat_mid_run <- if (mid_run || return_full) {
    mid_run_avg(
      dat,
      participant  = {{ participant }},
      trial_type   = {{ trial_type }},
      ssd          = {{ ssd }},
      trial_labels = trial_labels,
      return_full  = return_full
    )
  }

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
    )

  # join by by_col conditional if mid-run is estimated
  if (mid_run || return_full) {
    dat <-
      dplyr::left_join(
        x  = dat,
        y  = dat_mid_run,
        by = by_col
      )
  }

  dat <- dat |>
    dplyr::mutate(
      ssrt = if (mid_run) mean_rt - mid_run_estimate else mean_rt - mean_ssd,
    ) |>
    dplyr::mutate(
      mean_rt = round(mean_rt),
      mean_ssd = round(mean_ssd),
      dplyr::across(dplyr::any_of("mid_run_estimate"), round),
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
#' @inheritParams meanSSRT
#' @param replace_slow logical; if `TRUE`, go omissions and go RTs slower than
#'  `rt_max` are replaced by the participant's slowest correct go RT that is not
#'  slow, as recommended by Verbruggen et al. (2019). If `FALSE`, omissions are
#'  excluded from the go RT distribution and a warning is raised.
#' @return a dataframe containing the id and an estimate of the SSRT. If
#'  return_full is set:  the mean Stop Signal delay, the p(response | signal),
#'  (the mid-run estimate of the SSD, the number of runs that went into the
#'  estimation of the SSD) and the estimated SSRT.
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
  dat_mid_run <- if (mid_run || return_full) {
    mid_run_avg(
      dat,
      participant  = {{ participant }},
      trial_type   = {{ trial_type }},
      ssd          = {{ ssd }},
      trial_labels = trial_labels,
      return_full  = return_full
    )
  }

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

  # join by by_col conditionall if mid-run is estimated
  if (mid_run || return_full) {
    dat_ssrt <-
      dplyr::left_join(
        x  = dat_ssrt,
        y  = dat_mid_run,
        by = by_col
      )
  }

  dat_ssrt <- dat_ssrt |>
    dplyr::mutate(
      ssrt = if (mid_run) nth_rt - mid_run_estimate else nth_rt - mean_ssd
    ) |>
    dplyr::mutate(
      p_resp = round(p_resp * 100, 2),
      mean_ssd = round(mean_ssd),
      nth_rt = round(nth_rt),
      dplyr::across(dplyr::any_of("mid_run_estimate"), round),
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
#' @inheritParams intSSRT
#' @return a dataframe containing the id, an estimate of the SSRT. If
#'  return_full is set: nth reaction time, used to compute the SSRT, the mean
#'  Stop Signal delay, the p(response | signal), the mid-run estimate of the
#'  SSD, the number of runs that went into the estimation of the SSD and
#'  the estimated SSRT.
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
  dat_mid_run <- if (mid_run || return_full) {
    mid_run_avg(
      dat,
      participant  = {{ participant }},
      trial_type   = {{ trial_type }},
      ssd          = {{ ssd }},
      trial_labels = trial_labels,
      return_full  = return_full
    )
  }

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

  # join by by_col conditionall if mid-run is estimated
  if (mid_run || return_full) {
    dat_ssrt <-
      dplyr::left_join(
        x  = dat_ssrt,
        y  = dat_mid_run,
        by = by_col
      )
  }

  dat_ssrt <- dat_ssrt |>
    dplyr::mutate(
      ssrt = if (mid_run) med_rt - mid_run_estimate else med_rt - mean_ssd
    ) |>
    dplyr::mutate(
      p_resp = round(p_resp * 100, 2),
      mean_ssd = round(mean_ssd),
      med_rt = round(med_rt),
      dplyr::across(dplyr::any_of("mid_run_estimate"), round),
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
