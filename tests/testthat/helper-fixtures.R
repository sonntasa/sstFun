# Shared fixtures (sourced automatically by testthat before the tests run).

# Short SSD staircase with hand-worked mid-run estimates (see test-mid_run_avg.R).
ssd_stair <- c(100, 150, 200, 150, 100, 150, 300, 200, 150, 200)

# Staircase data for mid_run_avg(): the stop rows plus one go row, because
# check_trial_labels() requires both labels to occur in the data.
make_stair_dat <- function(ssd, id = 1) {
  data.frame(
    id = id,
    trial_type = c(rep("stop", length(ssd)), "go"),
    ssd = c(ssd, NA_real_)
  )
}

# One participant for the SSRT estimators:
#  - 60 go trials, RTs 401:460, all correct
#  - 20 stop trials, the staircase above repeated twice, half inhibited
# Known values: mean SSD = 170, mid-run SSD = 180 (5 runs), p(respond) = .5
make_ssrt_dat <- function(id = 1,
                          go_rt = 401:460,
                          ssd = rep(ssd_stair, 2),
                          corr_stop = rep(c(TRUE, FALSE), length(ssd) / 2)) {
  n_go <- length(go_rt)
  n_stop <- length(ssd)
  data.frame(
    id = id,
    trial_type = rep(c("go", "stop"), c(n_go, n_stop)),
    corr = c(rep(TRUE, n_go), corr_stop),
    ssd = c(rep(NA_real_, n_go), ssd),
    rt = c(as.numeric(go_rt), rep(NA_real_, n_stop))
  )
}
