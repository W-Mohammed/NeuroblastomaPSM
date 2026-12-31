# Two arms with different state shares at year 10. Later input curves are
# deliberately different from the extrapolations that should replace them.
cure_example <- function(times, age = 4, q = c(0.12, 0.24), smr = 2) {
  params <- list(
    time_horizon = max(times), age = age, cure_threshold = 10,
    cycle_length = times[2] - times[1], smr_EFS = 1, smr_PPS = smr,
    df_life_table = data.frame(age = 13 + seq_along(q), probs = q)
  )
  curves <- expand.grid(
    time = times, treatment = c("GD2", "TT"), end_point = c("EFS", "OS"),
    stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE
  )
  curves$survival <- with(curves, ifelse(
    end_point == "EFS", ifelse(treatment == "GD2", 0.5, 0), 0.75
  ))
  curves$survival[curves$time > 10] <- 0
  NeuroblastomaPSM::calculate_markov_trace(curves, params)
}

testthat::test_that("mortality starts at the threshold and accumulates only once", {
  x <- cure_example(10 + (0:24) / 12)
  a <- x[x$treatment == "GD2", ]
  b <- x[x$treatment == "TT", ]

  # Compare complete years, the first two months and a change in annual risk.
  survival <- c(1, 0.88^(1/12), 0.88^(2/12), 0.88, 0.88 * 0.76^(1/12), 0.88 * 0.76)
  i <- c(1, 2, 3, 13, 14, 25)
  testthat::expect_equal(a$EFS[i], 0.50 * survival, tolerance = 1e-12)
  testthat::expect_equal(a$PPS[i], 0.25 * survival^2, tolerance = 1e-12)
  testthat::expect_equal(b$PPS[i], 0.75 * survival^2, tolerance = 1e-12)
  testthat::expect_true(all(b$EFS == 0))
  testthat::expect_equal(a$D[1], 0.25)
  testthat::expect_true(all(diff(a$D) >= 0))
  testthat::expect_true(all(diff(b$D) >= 0))
  testthat::expect_equal(x$EFS + x$PPS + x$D, rep(1, nrow(x)))
})

testthat::test_that("fractional ages split a cycle at the birthday", {
  # Entry at age 4.75 puts the threshold three months before age 15.
  x <- cure_example(c(10, 10.5, 11), age = 4.75)
  expected <- c(1, 0.88^0.25 * 0.76^0.25, 0.88^0.25 * 0.76^0.75)
  testthat::expect_equal(x$EFS[x$treatment == "GD2"], 0.5 * expected)
  testthat::expect_equal(x$PPS[x$treatment == "TT"], 0.75 * expected^2)
})

testthat::test_that("annual survival is independent of cycle length", {
  annual <- cure_example(10:12)
  monthly <- cure_example(10 + (0:24) / 12)
  testthat::expect_equal(annual$EFS, monthly$EFS[monthly$time %in% 10:12])
  testthat::expect_equal(annual$PPS, monthly$PPS[monthly$time %in% 10:12])
})

testthat::test_that("zero risk and large hazard multipliers give valid occupancy", {
  x <- cure_example(10 + (0:12) / 12, q = 0, smr = 286)
  testthat::expect_true(all(x$D == 0.25))
  x <- cure_example(10 + (0:12) / 12, q = 0.000331, smr = 286)
  pps <- x$PPS[x$treatment == "GD2"]
  testthat::expect_equal(pps / pps[1], (1 - 0.000331)^(286 * (0:12) / 12))
  testthat::expect_true(all(diff(pps) <= 0))
})

testthat::test_that("invalid life tables and absent threshold observations fail clearly", {
  testthat::expect_error(cure_example(10:12, q = 0.1), "required year")
  testthat::expect_error(cure_example(10:11, q = -0.1), "probabilities")
  testthat::expect_error(cure_example(10:11, q = NA_real_), "probabilities")
  testthat::expect_error(cure_example(10:11, q = 1), "probabilities")
  testthat::expect_error(cure_example(10:11, smr = -1), "multiplier")
  testthat::expect_error(cure_example(c(9.5, 10.5, 11.5)), "threshold")
})

testthat::test_that("extending the horizon preserves all observations through the threshold", {
  p <- readRDS(testthat::test_path("testdata", "l_params2.rds"))
  x <- readRDS(testthat::test_path("testdata", "df_survival_curves_long2.rds"))
  long <- NeuroblastomaPSM::calculate_markov_trace(x, p)
  p$time_horizon <- p$cure_threshold
  short <- NeuroblastomaPSM::calculate_markov_trace(x[x$time <= p$time_horizon, ], p)
  testthat::expect_equal(long[long$time <= p$cure_threshold, ], short)
})

testthat::test_that("impossible state shares are rejected at the threshold", {
  p <- readRDS(testthat::test_path("testdata", "l_params2.rds"))
  x <- readRDS(testthat::test_path("testdata", "df_survival_curves_long2.rds"))
  x$survival[x$time == p$cure_threshold & x$end_point == "OS"] <- 0
  testthat::expect_error(
    NeuroblastomaPSM::calculate_markov_trace(x, p), "exceeds overall survival"
  )
})
