# Generates the example data shipped with the package (`sst_example`).
#
# Simulate one participant ------------------------------------------------------
#
# Independent race model with a 1-up/1-down tracking staircase.
# * go RT: ex-Gaussian (normal + exponential), drawn for every trial
# * stop latency: normal, drawn for every trial
# * a stop trial is a failed stop (response) if the go process finishes before
#   the stop process, i.e. go_rt <= ssrt_true + ssd
# * SSD moves up by `ssd_step` after a successful stop and down after a failed
#   one, bounded by `ssd_min` and `ssd_max`
# * go omissions occur with probability `p_omit`
#
# Returns the observed data (trl, trial_type, ssd, rt, corr) plus the latent go
# RT (go_rt) and stop latency (ssrt_true) that generated the responses.
simulate_sst <- function(n_go = 360,
                         n_stop = 120,
                         mu_ssrt_true = 220,
                         sd_ssrt_true = 30,
                         mu_go_rt = 350,
                         sd_go_rt = 40,
                         tau_go_rt = 70,
                         ssd_start = 150,
                         ssd_step = 50,
                         ssd_min = 0,
                         ssd_max = 600,
                         p_omit = .01) {
  n <- n_go + n_stop
  curr_ssd <- ssd_start

  dat <- data.frame(
    trl        = seq_len(n),
    go_rt      = rnorm(n = n, mean = mu_go_rt, sd = sd_go_rt) + rexp(n = n, rate = 1 / tau_go_rt),
    ssrt_true  = rnorm(n = n, mean = mu_ssrt_true, sd = sd_ssrt_true),
    trial_type = sample(rep(c("stop", "go"), c(n_stop, n_go))),
    ssd        = NA_real_,
    corr       = NA
  )

  for (trial in dat$trl) {
    dat$ssd[trial] <- curr_ssd

    if (dat$trial_type[trial] == "go") {
      dat$corr[trial] <- runif(1) > p_omit # include go omissions
    } else {
      dat$corr[trial] <- dat$go_rt[trial] > dat$ssrt_true[trial] + dat$ssd[trial]
      curr_ssd <- if (dat$corr[trial]) curr_ssd + ssd_step else curr_ssd - ssd_step
    }

    curr_ssd <- max(min(ssd_max, curr_ssd), ssd_min)
  }

  # observed data: an RT exists only if the participant responded
  # (go trial without omission, or failed stop)
  responded <- (dat$trial_type == "go" & dat$corr) |
    (dat$trial_type == "stop" & !dat$corr)
  dat$rt <- ifelse(responded, round(dat$go_rt), NA_real_)
  dat$ssd[dat$trial_type == "go"] <- NA_real_

  dat[c("trl", "trial_type", "ssd", "rt", "corr", "go_rt", "ssrt_true")]
}

# Simulate several participants --------------------------------------------------
#
# All participants share the same parameters; the arguments are passed on to
# simulate_sst(). The seed is set inside, so the result is reproducible.
generate_sst <- function(n_id,
                         n_go = 360,
                         n_stop = 120,
                         mu_ssrt_true = 220,
                         sd_ssrt_true = 30,
                         mu_go_rt = 350,
                         sd_go_rt = 40,
                         tau_go_rt = 70,
                         ssd_start = 150,
                         ssd_step = 50,
                         ssd_min = 0,
                         ssd_max = 600,
                         p_omit = .01) {
  set.seed(1223)

  dplyr::bind_rows(
    lapply(seq_len(n_id), \(id) {
      data.frame(
        id = id,
        simulate_sst(
          n_go,
          n_stop,
          mu_ssrt_true,
          sd_ssrt_true,
          mu_go_rt,
          sd_go_rt,
          tau_go_rt,
          ssd_start,
          ssd_step,
          ssd_min,
          ssd_max,
          p_omit
        )
      )
    })
  )
}

sst_example <- generate_sst(12)

# sanity checks
stopifnot(
  all(tapply(sst_example$trl, sst_example$id, function(x) !is.unsorted(x))),
  all(is.na(sst_example$ssd[sst_example$trial_type == "go"])),
  !anyNA(sst_example$ssd[sst_example$trial_type == "stop"]),
  is.logical(sst_example$corr), !anyNA(sst_example$corr),
  # no RT without a response, and an RT for every response
  all(is.na(sst_example$rt[sst_example$trial_type == "stop" & sst_example$corr])),
  !anyNA(sst_example$rt[sst_example$trial_type == "stop" & !sst_example$corr])
)
# p(respond | signal) per participant should sit near .5:
# with(subset(sst_example, trial_type == "stop"), tapply(!corr, id, mean))

usethis::use_data(sst_example, overwrite = TRUE, compress = "xz")
# usethis::use_build_ignore("data-raw")
