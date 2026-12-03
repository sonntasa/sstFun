# Fixture (see helper-fixtures.R): go RTs 401:460, mean SSD 170, mid-run SSD 180,
# p(respond | signal) = .5, no slow or missing RTs.
go_rt <- 401:460
dat <- make_ssrt_dat()

run <- function(f, d = dat, ...) {
  f(d, participant = id, trial_type = trial_type, corr = corr, ssd = ssd, rt = rt, ...)
}

estimators <- list(meanSSRT = meanSSRT, intSSRT = intSSRT, medSSRT = medSSRT)

# ---- meanSSRT ----------------------------------------------------------------
test_that("meanSSRT: mean go RT minus mean SSD", {
  res <- run(meanSSRT)
  expect_named(res, c("id", "ssrt"))
  expect_equal(res$ssrt, round(mean(go_rt) - 170))
})

test_that("meanSSRT: mid-run SSD is used on request, with a warning", {
  expect_warning(res <- run(meanSSRT, mid_run = TRUE), "combining")
  expect_equal(res$ssrt, round(mean(go_rt) - 180))
})

test_that("meanSSRT: return_full holds all components", {
  res <- run(meanSSRT, return_full = TRUE)
  expect_setequal(
    names(res),
    c("id", "mean_rt", "mean_ssd", "mid_run_estimate", "n_runs", "ssrt")
  )
  expect_equal(res$mean_ssd, 170)
  expect_equal(res$mid_run_estimate, 180)
  expect_equal(res$n_runs, 5)
})

test_that("meanSSRT: slow go RTs are replaced by the slowest valid RT", {
  d <- dat
  d$rt[60] <- 900
  expect_equal(run(meanSSRT, d)$ssrt, round(mean(c(401:459, 459)) - 170))
  expect_equal(run(meanSSRT, d, replace_slow = FALSE)$ssrt, round(mean(c(401:459, 900)) - 170))
})

test_that("meanSSRT: omissions are replaced, or dropped when replace_slow = FALSE", {
  d <- dat
  d$rt[1] <- NA
  d$corr[1] <- FALSE
  expect_equal(run(meanSSRT, d)$ssrt, round(mean(c(460, 402:460)) - 170))
  expect_no_warning(res <- run(meanSSRT, d, replace_slow = FALSE))
  expect_equal(res$ssrt, round(mean(402:460) - 170))
})

test_that("meanSSRT: err_exc drops incorrect go trials", {
  d <- dat
  d$corr[1] <- FALSE # RT 401
  expect_equal(run(meanSSRT, d, err_exc = TRUE)$ssrt, round(mean(402:460) - 170))
})

# ---- intSSRT -----------------------------------------------------------------
test_that("intSSRT: nth go RT minus mean SSD", {
  res <- run(intSSRT)
  expect_named(res, c("id", "ssrt"))
  # p(respond) = .5, 60 go trials -> 30th fastest RT
  expect_equal(res$ssrt, sort(go_rt)[30] - 170)
})

test_that("intSSRT: mid-run SSD is used on request, with a warning", {
  expect_warning(res <- run(intSSRT, mid_run = TRUE), "combining")
  expect_equal(res$ssrt, sort(go_rt)[30] - 180)
})

test_that("intSSRT: return_full reports p_resp (percent) and counts", {
  res <- run(intSSRT, return_full = TRUE)
  expect_equal(res$p_resp, 50)
  expect_equal(res$n_go_rt, 60)
  expect_equal(res$nth_rt, 430)
  expect_equal(res$mean_ssd, 170)
  expect_equal(res$mid_run_estimate, 180)
  expect_equal(res$n_runs, 5)
})

test_that("intSSRT: replace_slow = FALSE warns", {
  expect_warning(run(intSSRT, replace_slow = FALSE), "consensus guide")
})

test_that("intSSRT: rank uses non-missing RTs when omissions are kept", {
  d <- make_ssrt_dat(corr_stop = rep(FALSE, 20)) # p(respond) = 1
  d$rt[1:2] <- NA
  d$corr[1:2] <- FALSE
  expect_warning(res <- run(intSSRT, d, replace_slow = FALSE, return_full = TRUE), "consensus guide")
  expect_equal(res$n_go_rt, 58)
  expect_equal(res$p_resp, 100)
  expect_equal(res$nth_rt, 460) # would be NA if the rank came from 60
  expect_equal(res$ssrt, 460 - 170)
})

# ---- medSSRT -----------------------------------------------------------------
test_that("medSSRT: defaults to the mid-run SSD", {
  expect_no_warning(res <- run(medSSRT))
  expect_named(res, c("id", "ssrt"))
  expect_equal(res$ssrt, round(median(go_rt) - 180))
})

test_that("medSSRT: mean SSD warns", {
  expect_warning(res <- run(medSSRT, mid_run = FALSE), "combining")
  expect_equal(res$ssrt, round(median(go_rt) - 170))
})

test_that("medSSRT: replace_slow = FALSE warns and tolerates omissions", {
  d <- dat
  d$rt[1] <- NA
  d$corr[1] <- FALSE
  expect_warning(res <- run(medSSRT, d, replace_slow = FALSE), "consensus guide")
  expect_equal(res$ssrt, round(median(402:460) - 180))
})

# ---- all estimators ----------------------------------------------------------
for (nm in names(estimators)) {
  f <- estimators[[nm]]

  test_that(paste0(nm, ": multiple participants are estimated independently"), {
    d <- rbind(make_ssrt_dat(id = 1), make_ssrt_dat(id = 2, go_rt = go_rt + 100L))
    res <- run(f, d)
    expect_equal(nrow(res), 2)
    expect_equal(res$id, c(1, 2))
    single <- c(run(f, make_ssrt_dat(id = 1))$ssrt, run(f, make_ssrt_dat(id = 2, go_rt = go_rt + 100L))$ssrt)
    expect_equal(res$ssrt, single)
    expect_false(dplyr::is_grouped_df(res))
  })

  test_that(paste0(nm, ": custom trial labels give the same result"), {
    d <- dat
    d$trial_type <- ifelse(d$trial_type == "go", "G", "S")
    expect_equal(run(f, d, trial_labels = c(stop = "S", go = "G")), run(f))
  })

  test_that(paste0(nm, ": custom column names work"), {
    d <- dat
    names(d) <- c("pid", "tt", "acc", "delay", "rt_ms")
    res <- f(d, participant = pid, trial_type = tt, corr = acc, ssd = delay, rt = rt_ms)
    expect_named(res, c("pid", "ssrt"))
    expect_equal(res$ssrt, run(f)$ssrt)
  })

  test_that(paste0(nm, ": a user column named rt_max does not interfere"), {
    d <- dat
    d$rt[60] <- 900
    d_col <- d
    d_col$rt_max <- 1
    expect_equal(run(f, d_col), run(f, d))
  })

  test_that(paste0(nm, ": invalid input is rejected"), {
    expect_error(f(1:3), "data frame")
    expect_error(
      f(dat, participant = id, trial_type = trial_type, corr = corr, ssd = ssd, rt = nope),
      "not found"
    )
    expect_error(run(f, replace_slow = NA), "replace_slow")
    expect_error(run(f, mid_run = "yes"), "mid_run")
    expect_error(run(f, return_full = 1), "return_full")
    expect_error(run(f, rt_max = "600"), "single number")
    expect_error(run(f, trial_labels = c(stop = "Stop", go = "go")), "must contain all values")
    expect_error(run(f, trial_labels = c("stop", "go")), "named character vector")
  })

  test_that(paste0(nm, ": results without mid-run do not depend on row order"), {
    d <- dat
    d[d$trial_type == "go", ] <- d[rev(which(d$trial_type == "go")), ]
    expect_equal(
      suppressWarnings(run(f, d, mid_run = FALSE)),
      suppressWarnings(run(f, dat, mid_run = FALSE))
    )
  })
}

# ---- mid-run only on demand --------------------------------------------------
test_that("mid_run_avg() is only called when needed", {
  testthat::local_mocked_bindings(
    mid_run_avg = function(...) stop("mid_run_avg() was called")
  )
  expect_no_error(run(meanSSRT))
  expect_no_error(run(intSSRT))
  expect_no_error(suppressWarnings(run(medSSRT, mid_run = FALSE)))

  expect_error(run(meanSSRT, return_full = TRUE), "was called")
  expect_error(suppressWarnings(run(intSSRT, mid_run = TRUE)), "was called")
  expect_error(run(medSSRT), "was called")
})
