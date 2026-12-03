# ---- check_cols --------------------------------------------------------------
test_that("check_cols passes silently when all columns exist", {
  dat <- data.frame(id = 1, rt = 500)
  expect_no_error(check_cols(c(participant = "id", rt = "rt"), dat))
  expect_null(check_cols(c(participant = "id", rt = "rt"), dat))
})

test_that("check_cols names the missing argument and column", {
  dat <- data.frame(id = 1, rt = 500)
  expect_error(check_cols(c(participant = "id", ssd = "delay"), dat), "not found")
  expect_error(check_cols(c(participant = "id", ssd = "delay"), dat), "delay")
})

test_that("check_cols copes with braces in column names", {
  # if this fails, interpolate with {.val {bad[i]}} instead of escaping braces
  expect_error(check_cols(c(x = "a{b"), data.frame(y = 1)), "not found")
})

# ---- check_logical -----------------------------------------------------------
test_that("check_logical accepts a single TRUE/FALSE", {
  expect_null(check_logical(TRUE, "x"))
  expect_null(check_logical(FALSE, "x"))
})

test_that("check_logical rejects everything else and names the argument", {
  for (bad in list(NA, 1, "TRUE", c(TRUE, FALSE), NULL)) {
    expect_error(check_logical(bad, "my_arg"), "my_arg")
  }
})

# ---- check_rt_lims -----------------------------------------------------------
test_that("check_rt_lims accepts a sensible limit", {
  expect_no_warning(check_rt_lims(600))
  expect_null(check_rt_lims(600))
})

test_that("check_rt_lims rejects non-scalar or non-numeric limits", {
  for (bad in list("600", NA_real_, c(500, 600), NULL)) {
    expect_error(check_rt_lims(bad), "single number")
  }
})

test_that("check_rt_lims warns about an extreme limit", {
  expect_warning(check_rt_lims(400), "extreme")
})

# ---- check_trial_labels ------------------------------------------------------
test_that("check_trial_labels works with any column name", {
  dat <- data.frame(tt = c("go", "stop", "go"))
  labs <- c(stop = "stop", go = "go")
  expect_null(check_trial_labels(dat, tt, labs))
})

test_that("check_trial_labels works with factors and custom labels", {
  dat <- data.frame(tt = factor(c("G", "S", "G")))
  expect_null(check_trial_labels(dat, tt, c(stop = "S", go = "G")))
})

test_that("check_trial_labels errors when a label is absent from the data", {
  dat <- data.frame(tt = c("go", "stop"))
  expect_error(
    check_trial_labels(dat, tt, c(stop = "Stop", go = "go")),
    "must contain all values"
  )
})

test_that("check_trial_labels requires names go and stop", {
  dat <- data.frame(tt = c("go", "stop"))
  expect_error(check_trial_labels(dat, tt, c("stop", "go")), "named character vector")
  expect_error(check_trial_labels(dat, tt, c(stop = "stop")), "named character vector")
})

# ---- warn_mid_run ------------------------------------------------------------
test_that("warn_mid_run is silent when SSD estimate matches the convention", {
  expect_no_warning(warn_mid_run(FALSE, "mean"))
  expect_no_warning(warn_mid_run(TRUE, "mid-run"))
})

test_that("warn_mid_run warns when they differ", {
  expect_warning(warn_mid_run(TRUE, "mean"), "combining")
  expect_warning(warn_mid_run(FALSE, "mid-run"), "combining")
})

test_that("warn_mid_run rejects an unknown convention", {
  expect_error(warn_mid_run(TRUE, "midrun"))
})

# ---- replace_slow_go ---------------------------------------------------------
test_that("slow and missing go RTs are replaced by the slowest valid go RT", {
  dat <- data.frame(
    id = 1,
    trial_type = c(rep("go", 5), "stop"),
    corr = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    rt = c(400, 450, 500, 700, NA, NA)
  )
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go")
  expect_equal(res$rt, c(400, 450, 500, 500, 500, NA)) # stop row untouched
})

test_that("replace_slow_go keeps the structure of the data", {
  dat <- make_ssrt_dat()
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go")
  expect_named(res, names(dat))
  expect_equal(nrow(res), nrow(dat))
  expect_false(dplyr::is_grouped_df(res))
})

test_that("replace_slow_go works per participant", {
  dat <- rbind(
    data.frame(id = 1, trial_type = "go", corr = TRUE, rt = c(400, 800)),
    data.frame(id = 2, trial_type = "go", corr = TRUE, rt = c(500, 900))
  )
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go")
  expect_equal(res$rt, c(400, 400, 500, 500))
})

test_that("a participant without a valid reference RT gets NA and a warning", {
  dat <- rbind(
    data.frame(id = 1, trial_type = "go", corr = TRUE, rt = c(700, 800)),
    data.frame(id = 2, trial_type = "go", corr = TRUE, rt = c(400, 500))
  )
  expect_warning(
    res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go"),
    "No valid go RTs"
  )
  expect_true(all(is.na(res$rt[res$id == 1])))
  expect_equal(res$rt[res$id == 2], c(400, 500))
})

test_that("no warning when nothing needs replacing, even without a reference", {
  dat <- data.frame(id = 1, trial_type = "go", corr = FALSE, rt = c(400, 500))
  expect_no_warning(res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go"))
  expect_equal(res$rt, c(400, 500))
})

test_that("custom go labels are respected", {
  dat <- data.frame(
    id = 1, trial_type = c("G", "G", "G", "S"),
    corr = c(TRUE, TRUE, TRUE, FALSE), rt = c(400, 500, 900, NA)
  )
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "G")
  expect_equal(res$rt, c(400, 500, 500, NA))
})

test_that("user columns named like arguments do not interfere", {
  dat <- data.frame(
    id = 1, trial_type = "go", corr = TRUE, rt = c(400, 500, 900),
    rt_max = 1e6
  )
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go")
  expect_equal(res$rt, c(400, 500, 500))
})

test_that("a user column named go_label does not interfere", {
  # fails until go_label is referenced as .env$go_label inside mutate()
  dat <- data.frame(
    id = 1, trial_type = "go", corr = TRUE, rt = c(400, 500, 900),
    go_label = "x"
  )
  res <- replace_slow_go(dat, id, trial_type, corr, rt, 600, "go")
  expect_equal(res$rt, c(400, 500, 500))
})
