# Sessions read by phase (v8.0): phase kinds, fixed windows, readings and the Higuchi fractal dimension
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().
test_that("Higuchi FD is about 2 for white noise and 1.5 for a random walk", {
  set.seed(1); expect_equal(higuchi_fd(rnorm(4000)), 2, tolerance = 0.05); expect_equal(higuchi_fd(cumsum(rnorm(4000))), 1.5, tolerance = 0.08)
  expect_true(is.na(higuchi_fd(rnorm(20))))
})
mk <- function(phase = TRUE) { t <- 1:1500; ph <- c(rep("pre_baseline", 300), rep(c(rep("squat", 30), rep("rest", 90)), 4), rep("run", 400), rep("recovery", 320))
  set.seed(2); d <- data.frame(time_s = t, segment_id = cumsum(c(1, ph[-1] != ph[-length(ph)])), phase = ph,
    hr_bpm = 70 + 40 * (ph == "squat") + 80 * (ph == "run") + rnorm(1500, 0, 2), smo2_bf_pct = 60 + rnorm(1500), thb_bf = 12 + rnorm(1500, 0, .1))
  d$rr_ms <- 60000 / d$hr_bpm; if (!phase) d$phase <- d$segment_id <- NULL; d }
test_that("phases are classified and windows placed", {
  df <- read_phase_session(mk()); b <- attr(df, "blocks")
  expect_equal(unique(b$kind[b$phase == "pre_baseline"]), "baseline"); expect_equal(b$kind[nrow(b)], "recovery")
  expect_true(all(b$kind[b$phase == "rest"] == "rest")); expect_true(all(b$kind[b$phase %in% c("squat", "run")] == "exercise"))
  w <- phase_windows(df); expect_equal(w$window, c("Baseline", "Resistance (end)", "Run (end)", "Recovery")); expect_true(all(w$n == 300))
  expect_equal(attr(df, "smo2"), "smo2_bf"); expect_equal(attr(df, "thb"), "thb_bf")
})
test_that("readings use one tolerance and report what is in the file", {
  df <- read_phase_session(mk()); a <- analyse_phase_session(df)
  expect_equal(length(unique(a$sys$tol[a$sys$signal == "HR"])), 1); expect_true(all(c("HR", "RR") %in% a$sys$signal))
  expect_true(all(is.finite(a$sys$DFA_a1))); expect_true(is.finite(a$conv$hrr60)); expect_named(a$conv$smo2, "smo2_bf")
  d0 <- mk(); d0$smo2_bf_pct <- NULL; d0$rr_ms <- NULL; a0 <- analyse_phase_session(read_phase_session(d0))
  expect_length(a0$conv$smo2, 0); expect_null(a0$conv$rr_base); expect_equal(unique(a0$sys$signal), "HR")
})
test_that("a file without phases has its periods found from HR", {
  df <- read_phase_session(mk(FALSE)); b <- attr(df, "blocks"); expect_true(attr(df, "auto_periods"))
  expect_equal(b$kind[1], "baseline"); expect_equal(b$kind[nrow(b)], "recovery"); expect_equal(sum(b$kind == "exercise"), 5)
  expect_equal(b$t0[b$kind == "baseline"], 1); expect_true(abs(max(b$t1[b$kind == "baseline"]) - 300) <= 10)
  run <- b[b$kind == "exercise", ][5, ]; expect_true(run$dur_s >= 370)
  expect_equal(phase_windows(df)$window, c("Baseline", "Resistance (end)", "Long bout (end)", "Recovery"))
  d1 <- mk(FALSE); d1$hr_bpm <- 70 + rnorm(1500); expect_equal(nrow(attr(read_phase_session(d1), "blocks")), 1)
})
test_that("comments describe values without grading", {
  expect_match(comment_dfa(1.0), "persistent"); expect_match(comment_dfa(0.4), "uncorrelated"); expect_match(comment_cont(70, 50), "repeat more")
  expect_match(comment_cont(40, 50), "repeat less"); expect_match(comment_fd(1.95), "uncorrelated")
})
test_that("cross-sample entropy counts match a direct count and is lowest for identical shapes", {
  set.seed(4); x <- sin(seq(0, 6 * pi, length.out = 90)) * 5 + rnorm(90, 0, .3); y <- rev(x)
  a <- xsampen_report(x, x, 1); b <- xsampen_report(x, y + rnorm(90, 0, 2), 1); expect_true(a$value < b$value)
  E <- embed(x, 3)[, 3:1]; B <- sum(outer(1:nrow(E), 1:nrow(E), Vectorize(function(i, j) max(abs(E[i, 1:2] - E[j, 1:2])) <= 1)))
  expect_equal(a$B, B)
})
test_that("the cost index and the perturbation point follow a rise in the cost of the same exercises", {
  t <- 1:1800; ph <- c(rep("pre_baseline", 300), rep(c(rep("squat", 30), rep("rest", 90), rep("row", 30), rep("rest", 90)), 6), rep("recovery", 60))
  r <- cumsum(ph %in% c("squat", "row") & c(TRUE, ph[-1] != ph[-length(ph)]))   # set number
  extra <- ifelse(r >= 7, 25, 0)                                                 # from the 7th set the same work costs 25 bpm more
  hr <- 70 + ifelse(ph %in% c("squat", "row"), 50 + extra, 0); hr <- as.numeric(stats::filter(hr, rep(1 / 15, 15), sides = 1)); hr[is.na(hr)] <- 70
  d <- read_phase_session(data.frame(time_s = t, segment_id = cumsum(c(1, ph[-1] != ph[-length(ph)])), phase = ph, hr_bpm = hr + rnorm(1800, 0, .5)))
  R <- phase_repetitions(d); j <- cost_point(R)
  expect_true(all(abs(R$cost_index[R$rep %in% 2:3]) < 0.1)); expect_equal(R$t_min[j], R$t_min[7]); expect_true(all(R$cost_index[R$rep >= 4] > 0.2))
  flat <- d; flat$hr_bpm <- 70 + ifelse(flat$kind == "exercise", 50, 0); expect_true(is.na(cost_point(phase_repetitions(flat))))
})
