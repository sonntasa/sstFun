# Hand-worked example. For ssd_stair = 100,150,200,150,100,150,300,200,150,200
# the extrema (after dropping repeated SSDs) are, with run ids:
#   1: 100 (start)  2: 200 (max)  3: 100 (min)  4: 300 (max)  5: 150 (min)
# Midpoints between consecutive extrema: run 2 -> 150, run 3 -> 200,
# run 4 -> 225, run 5 -> NA (no following extremum).
#   every_second = TRUE : runs 2, 4        -> mean(150, 225) = 187.5, 2 runs
#   every_second = FALSE: runs 2, 3, 4     -> mean(150, 200, 225), 3 runs
# These values pin the CURRENT convention; check them against the literature.

est <- function(dat, ...) {
  mid_run_avg(dat, participant = id, trial_type = trial_type, ssd = ssd, ...)
}

test_that("mid-run estimate matches the hand-worked example (every second run)", {
  res <- est(make_stair_dat(ssd_stair), return_full = TRUE)
  expect_equal(res$mid_run_estimate, 187.5)
  expect_equal(res$n_runs, 2)
})

test_that("mid-run estimate matches the hand-worked example (all runs)", {
  res <- est(make_stair_dat(ssd_stair), every_second = FALSE, return_full = TRUE)
  expect_equal(res$mid_run_estimate, mean(c(150, 200, 225)))
  expect_equal(res$n_runs, 3)
})

test_that("output shape depends on return_full", {
  dat <- make_stair_dat(ssd_stair)
  expect_named(est(dat), c("id", "mid_run_estimate"))
  expect_named(est(dat, return_full = TRUE), c("id", "mid_run_estimate", "n_runs"))
})

test_that("repeated SSDs are collapsed", {
  with_repeats <- c(100, 150, 150, 200, 150, 100, 150, 300, 300, 200, 150, 200)
  expect_equal(
    est(make_stair_dat(with_repeats))$mid_run_estimate,
    est(make_stair_dat(ssd_stair))$mid_run_estimate
  )
})

test_that("go trials interleaved with stop trials are ignored", {
  dat <- data.frame(
    id = 1,
    trial_type = rep(c("go", "stop"), 10),
    ssd = as.vector(rbind(NA_real_, ssd_stair))
  )
  expect_equal(est(dat)$mid_run_estimate, 187.5)
})

test_that("participants are estimated separately", {
  dat <- rbind(make_stair_dat(ssd_stair, id = 1), make_stair_dat(ssd_stair + 10, id = 2))
  res <- est(dat)
  expect_equal(res$id, c(1, 2))
  expect_equal(res$mid_run_estimate, c(187.5, 197.5))
  expect_false(dplyr::is_grouped_df(res))
})

test_that("custom trial labels and column names work", {
  dat <- make_stair_dat(ssd_stair)
  dat$trial_type <- ifelse(dat$trial_type == "stop", "S", "G")
  names(dat) <- c("pid", "tt", "delay")
  res <- mid_run_avg(dat,
    participant = pid, trial_type = tt, ssd = delay,
    trial_labels = c(stop = "S", go = "G")
  )
  expect_named(res, c("pid", "mid_run_estimate"))
  expect_equal(res$mid_run_estimate, 187.5)
})

test_that("a user column named every_second does not interfere", {
  dat <- make_stair_dat(ssd_stair)
  dat$every_second <- FALSE
  expect_equal(est(dat)$mid_run_estimate, 187.5)
})

test_that("no usable runs gives a missing estimate and zero runs", {
  res <- est(make_stair_dat(rep(100, 5)), return_full = TRUE)
  expect_true(is.na(res$mid_run_estimate)) # NaN today; passes for NA too
  expect_equal(res$n_runs, 0)
})

test_that("invalid input is rejected", {
  dat <- make_stair_dat(ssd_stair)
  expect_error(mid_run_avg(1:3), "data frame")
  expect_error(est(dat, every_second = NA), "every_second")
  expect_error(est(dat, return_full = "yes"), "return_full")
  expect_error(mid_run_avg(dat, participant = id, trial_type = trial_type, ssd = nope), "not found")
  expect_error(est(dat, trial_labels = c(stop = "Stop", go = "go")), "must contain all values")
  expect_error(est(dat, trial_labels = c("stop", "go")), "named character vector")
})
