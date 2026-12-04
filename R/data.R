#' Simulated stop-signal task data
#'
#' @description Trial-level data from 12 simulated participants, each with one
#'  block of 480 trials (360 go, 120 stop) and one continuous stop-signal delay
#'  (SSD) tracking staircase. The column names match the defaults of
#'  [meanSSRT()], [intSSRT()], [medSSRT()] and [mid_run_avg()], so the
#'  estimators can be called directly on the data.
#'
#'  Besides the observed data, the simulated latent variables are included
#'  (`go_rt` and `ssrt_true`). They are not available in real data, but allow
#'  the accuracy of the estimators to be investigated at the level of
#'  participants and trials.
#'
#' @details The data come from an independent race model. On every trial a go
#'  RT and a stop latency are drawn; the participant responds if the go process
#'  finishes first. On go trials only the go process runs, and an omission
#'  occurs with probability .01.
#'
#'  All participants share the same parameters:
#'  \itemize{
#'    \item Go RT: ex-Gaussian with mu = 350 ms, sigma = 40 ms and tau = 70 ms
#'      (mean 420 ms). The right skew means that a small share of go RTs is
#'      slower than the default `rt_max` of the estimators.
#'    \item Stop latency: normal with a mean of 220 ms and an SD of 30 ms, so
#'      the true mean SSRT is 220 ms for every participant.
#'    \item Staircase: starts at 150 ms, moves up by 50 ms after a successful
#'      stop and down by 50 ms after a failed stop, bounded between 0 and
#'      600 ms. It therefore converges towards p(respond | signal) of about .5.
#'  }
#'
#'  **Latent versus observed variables.** `go_rt` is the latent go finishing
#'  time on *every* trial, including trials without a response: inhibited stop
#'  trials and go omissions. It is not an observed RT and should never be passed
#'  as `rt` to an estimator, since this would give inhibited trials an RT and
#'  hide the omissions. The observed RT is `rt`, which equals the rounded
#'  `go_rt` if the participant responded and is `NA` otherwise. Likewise,
#'  `ssrt_true` is the latent stop latency of each trial. It is drawn for go
#'  trials too, but only matters on stop trials.
#'
#'  **A target for the estimators.** Because the stop latencies of the sample
#'  vary, the mean of `ssrt_true` over a participant's stop trials differs
#'  somewhat from the generating value of 220 ms. This realised mean is the
#'  more appropriate benchmark when evaluating the estimate of one participant;
#'  see the examples.
#'
#' @format A data frame with 5760 rows and 8 variables. The first six columns
#'  are observed data. `go_rt` and `ssrt_true` are latent simulation variables
#'  that cannot be observed in real data.
#' \describe{
#'   \item{id}{participant identifier (integer, 1 to 12).}
#'   \item{trl}{trial number within participant. Rows are in trial order, which
#'     [mid_run_avg()] relies on.}
#'   \item{trial_type}{`"go"` or `"stop"`.}
#'   \item{ssd}{stop-signal delay in ms; `NA` on go trials.}
#'   \item{rt}{reaction time in ms, rounded; `NA` for go omissions and for
#'     successful stops.}
#'   \item{corr}{logical. On go trials `TRUE` if the participant responded
#'     (`FALSE` is an omission). On stop trials `TRUE` if the response was
#'     successfully inhibited, so `FALSE` means the participant responded.}
#'   \item{go_rt}{**latent.** Go finishing time in ms (unrounded), drawn on
#'     every trial. Equals `rt` before rounding whenever a response occurred.}
#'   \item{ssrt_true}{**latent.** Stop latency in ms, drawn on every trial; only
#'     relevant on stop trials.}
#' }#'
#'  Latent variables (simulation internals, not observable in real data):
#' \describe{
#'   \item{go_rt}{latent go finishing time in ms (unrounded), drawn on every
#'     trial. Equals `rt` before rounding whenever a response occurred.}
#'   \item{ssrt_true}{latent stop latency in ms, drawn on every trial; only
#'     relevant on stop trials.}
#' }
#'
#' @source Simulated; see \url{https://github.com/sonntasa/sstFun/blob/main/data-raw/sst_example.R}
#'
#' @seealso [meanSSRT()], [intSSRT()], [medSSRT()], [mid_run_avg()]
#'
#' @examples
#' head(sst_example)
#'
#' # estimates per participant
#' meanSSRT(sst_example)
#' intSSRT(sst_example, return_full = TRUE)
#'
#' # compare with the realised mean stop latency of each participant
#' truth <- aggregate(
#'   ssrt_true ~ id,
#'   data = subset(sst_example, trial_type == "stop"),
#'   FUN = mean
#' )
#' merge(intSSRT(sst_example), truth, by = "id")
"sst_example"
