#' @title Mean Estimation of the SSRT
#'
#' @description Estimates the SSRT with the mean method: mean go RT minus the
#'  mean SSD. This assumes that p(response | signal) = 0.5.
#' @importFrom rlang :=
#' @import dplyr
#' @import cli
#' @param dat a dataframe with one row per trial.
#' @param participant column containing the participant identifier.
#' @param trial_type column containing the trial type ("go" vs. "stop").
#' @param corr logical column, `TRUE` if the trial was correct.
#' @param ssd column containing the stop-signal delay.
#' @param rt column containing the reaction times.
#' @param RTexc logical; if `TRUE`, go trials with RTs outside
#'  `[RTmin, RTmax]` are excluded from the mean go RT.
#' @param RTrep logical; if `TRUE`, go-omissions are replaced with the
#'  RTmax value.
#' @param ErrExc logical; if `TRUE`, incorrect trials are excluded from the
#'  analysis
#' @param RTmin,RTmax bounds of the RT window used when `RTexc = TRUE`.
#' @param mid_run logical; if `TRUE`, the mid-run SSD estimate is subtracted
#'  from the mean go RT, otherwise the mean SSD. The mid-run estimate is
#'  returned only if used.
#' @param return_full logical; if `TRUE` the full data set is returned
#' @return a dataframe with one row per participant: `meanRT` and `SSRT`. If
#'  return_full is set, the full data frame is returned.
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
  RTexc = FALSE,
  RTrep = FALSE,
  ErrExc = FALSE,
  RTmin = 100,
  RTmax = 600,
  mid_run = FALSE,
  return_full = FALSE
) {
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # warning for improper usage
  if (mid_run) {
    cli::cli_warn(
      paste(
        "You are combining the mid-run SSD estimate with an estimator",
        "that conventionally uses the mean SSD.",
        "This combination is provided for methodological comparison."
      )
    )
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
  check_logical(RTexc, "RTexc")
  check_logical(RTrep, "RTrep")
  check_logical(ErrExc, "ErrExc")
  check_logical(mid_run, "mid_run")
  check_logical(return_full, "return_full")

  # other type checks
  if (!is.numeric(RTmin) || !is.numeric(RTmax)) {
    cli::cli_abort("RTmin and RTmax need to be numeric")
  } else if (RTmin >= RTmax) {
    cli::cli_abort("RTmin needs to be larger than RTmax")
  } else if (RTmin >= 300 || RTmax <= 500) {
    cli::cli_warn("RT lims are extreme, consider using defaults.")
  }

  # column to rule them all, column to find them, bring them all and in the darkness bind them
  by_col <- rlang::as_name(rlang::enquo(participant))

  # mid-run avg
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }}
  )

  # replace omissions
  if (RTrep) {
    dat <- dat |> dplyr::mutate(
      {{ rt }} := dplyr::if_else(
        condition = is.na({{ rt }}) & {{ trial_type }} == "go",
        true      = RTmax,
        false     = {{ rt }}
      )
    )
  }

  # handle exclusions (exclude out of bounds)
  if (RTexc) {
    dat <- dat |> dplyr::mutate(
      {{ rt }} := dplyr::case_when(
        {{ trial_type }} == "stop" ~ {{ rt }},
        {{ rt }} > RTmax ~ NA_integer_,
        {{ rt }} < RTmin ~ NA_integer_,
        TRUE ~ {{ rt }}
      )
    )
  }

  # exclude errors
  if (ErrExc) {
    dat <- dat |> dplyr::filter({{ trial_type }} == "stop" | {{ corr }})
  }

  # heavy lifting
  dat <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      meanRT = mean(
        {{ rt }}[{{ trial_type }} == "go"],
        na.rm = TRUE
      ),
      meanSSD = mean({{ ssd }}[{{ trial_type }} == "stop"], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(dat_mid_run, by = by_col) |>
    dplyr::mutate(
      SSRT = if (mid_run) meanRT - mid_run_estimate else meanRT - meanSSD,
    ) |>
    dplyr::mutate(
      meanRT  = round(meanRT),
      meanSSD = round(meanSSD),
      SSRT    = round(SSRT)
    )

  return(
    if (return_full) {
      dat
    } else {
      dat |> dplyr::select({{ participant }}, SSRT)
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
#' @importFrom rlang :=
#' @import dplyr
#' @import cli
#' @param dat a dataframe containing id number, rt, accuracy, the conditions
#'  and stop-signal delays
#' @param participant Name of the column containing the personal identifier.
#' @param trial_type the column that reflects the current trial type (stop vs. go)
#' @param corr boolean that reflects whether the current trial is Correct
#' @param RTmax maximum RT boundary to determine slow responses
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
  RTmax = 600,
  mid_run = FALSE,
  return_full = FALSE
) {
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # warning for improper usage
  if (mid_run) {
    cli::cli_warn(
      paste(
        "You are combining the mid-run SSD estimate with an estimator",
        "that conventionally uses the mean SSD.",
        "This combination is provided for methodological comparison."
      )
    )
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
  if (!is.numeric(RTmax)) {
    cli::cli_abort("RTmax needs to be numeric")
  } else if (RTmax <= 500) {
    cli::cli_warn("RTmax seems to be extreme, consider using defaults")
  }

  # column to bind by in the darkness
  by_col <- rlang::as_name(rlang::enquo(participant))

  # estimating mid-run average
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }}
  )

  # if wanted, replacing slow trials
  if (replace_slow) {
    dat <- dat |>
      dplyr::mutate(
        slow = dplyr::case_when(
          {{ trial_type }} == "go" & {{ rt }} > RTmax ~ TRUE,
          {{ trial_type }} == "go" & is.na({{ rt }}) ~ TRUE,
          TRUE ~ FALSE
        )
      ) |>
      dplyr::group_by({{ participant }}) |>
      dplyr::mutate(
        {{ rt }} := dplyr::if_else(
          condition = slow,
          true      = max({{ rt }}[!slow & {{ trial_type }} == "go" & {{ corr }}], na.rm = TRUE),
          false     = {{ rt }}
        )
      ) |>
      dplyr::ungroup()
  }

  # heavy lifting
  dat_SSRT <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      pResp   = mean(!{{ corr }}[{{ trial_type }} == "stop"], na.rm = TRUE),
      meanSSD = mean({{ ssd }}[{{ trial_type }} == "stop"], na.rm = TRUE),
      nGOs    = sum({{ trial_type }} == "go", na.rm = TRUE),
      nthRT   = sort({{ rt }}[{{ trial_type }} == "go"])[max(1L, round(pResp * nGOs))],
      .groups = "drop"
    )
  dat_SSRT <-
    dplyr::left_join(
      x  = dat_SSRT,
      y  = dat_mid_run,
      by = by_col
    ) |>
    dplyr::mutate(
      SSRT = if (mid_run) nthRT - mid_run_estimate else nthRT - meanSSD
    ) |>
    dplyr::mutate(
      pResp            = round(pResp * 100, 2),
      meanSSD          = round(meanSSD),
      nGOs             = nGOs,
      nthRT            = round(nthRT),
      mid_run_estimate = round(mid_run_estimate),
      SSRT             = round(SSRT)
    )

  return(
    if (return_full) {
      dat_SSRT
    } else {
      dat_SSRT |> dplyr::select({{ participant }}, SSRT)
    }
  )
}

#' @title Median Method of computing the SSRT
#'
#' @description estimates the SSRT using the median go RT and the mid-run
#'  estimate of the SSD
#' @importFrom rlang :=
#' @import dplyr
#' @import cli
#' @param dat a dataframe containing id number, rt, accuracy, the conditions
#'  and stop-signal delays
#' @param participant Name of the column containing the personal identifier.
#' @param trial_type the column that reflects the current trial type (stop vs. go)
#' @param corr boolean that reflects whether the current trial is Correct
#' @param RTmax maximum RT boundary to determine slow responses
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
  RTmax = 600,
  mid_run = TRUE,
  return_full = FALSE
) {
  # double check dat, needs to be a data frame
  if (!is.data.frame(dat)) {
    cli::cli_abort("{.arg dat} must be a data frame, not {.cls {class(dat)}}.")
  }

  # warning for improper usage
  if (!mid_run) {
    cli::cli_warn(
      paste(
        "You are combining the mean SSD estimate with an estimator",
        "that conventionally uses the mid-run SSD.",
        "This combination is provided for methodological comparison."
      )
    )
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
  if (!is.numeric(RTmax)) {
    cli::cli_abort("RTmax needs to be numeric")
  } else if (RTmax <= 500) {
    cli::cli_warn("RTmax seems to be extreme, consider using defaults")
  }

  # id column name to bind by later
  by_col <- rlang::as_name(rlang::enquo(participant))

  # calculate the mid_run_avg
  dat_mid_run <- mid_run_avg(
    dat,
    participant = {{ participant }},
    trial_type  = {{ trial_type }},
    ssd         = {{ ssd }},
    return_full = return_full
  )

  # replace slow go trials with the maximal go RT
  if (replace_slow) {
    dat <- dat |>
      dplyr::mutate(
        slow = dplyr::case_when(
          {{ trial_type }} == "go" & {{ rt }} > RTmax ~ TRUE,
          {{ trial_type }} == "go" & is.na({{ rt }}) ~ TRUE,
          TRUE ~ FALSE
        )
      ) |>
      dplyr::group_by({{ participant }}) |>
      dplyr::mutate(
        {{ rt }} := dplyr::if_else(
          condition = slow,
          true      = max({{ rt }}[!slow & {{ trial_type }} == "go" & {{ corr }}], na.rm = TRUE),
          false     = {{ rt }}
        )
      ) |>
      dplyr::ungroup()
  }

  # this does the "heavy-lifting"
  dat_SSRT <- dat |>
    dplyr::group_by({{ participant }}) |>
    dplyr::summarise(
      pResp   = mean(!{{ corr }}[{{ trial_type }} == "stop"], na.rm = TRUE),
      meanSSD = mean({{ ssd }}[{{ trial_type }} == "stop"], na.rm = TRUE),
      nGOs    = sum({{ trial_type }} == "go", na.rm = TRUE),
      medRT   = stats::median({{ rt }}[{{ trial_type }} == "go"]),
      .groups = "drop"
    )
  dat_SSRT <-
    dplyr::left_join(
      x  = dat_SSRT,
      y  = dat_mid_run,
      by = by_col
    ) |>
    dplyr::mutate(
      SSRT = if (mid_run) medRT - mid_run_estimate else medRT - meanSSD
    ) |>
    dplyr::mutate(
      pResp            = round(pResp * 100, 2),
      meanSSD          = round(meanSSD),
      nGOs             = nGOs,
      medRT            = round(medRT),
      mid_run_estimate = round(mid_run_estimate),
      SSRT             = round(SSRT)
    )

  return(
    if (return_full) {
      dat_SSRT
    } else {
      dat_SSRT |> dplyr::select({{ participant }}, SSRT)
    }
  )
}
