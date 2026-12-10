# Unit tests for R/es_complexity.R (ExerciseSignal v6.7)
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().
test_that("statistical complexity separates noise from chaos", {
  set.seed(1); wn <- stat_complexity(rnorm(2000)); expect_gt(wn["H"], 0.99); expect_lt(wn["C"], 0.01)
  L <- ch_landmarks(1500); ch <- L[L$label == "Chaos (logistic)", ]; expect_gt(ch$C, 0.2); expect_lt(ch$H, 0.85)
})
test_that("rho_DCCA recovers a known cross-correlation and is near zero for independent series", {
  set.seed(2); x <- fgn_sim(3000, 0.7); e <- fgn_sim(3000, 0.7); y <- 0.6 * x + 0.8 * e
  expect_lt(abs(median(dcca_rho(x, y)) - 0.6), 0.1)
  expect_lt(max(abs(dcca_rho(x, fgn_sim(3000, 0.7))[1:6])), 0.2)
})
test_that("cross-SampEn is lower for synchronous than for independent series", {
  set.seed(3); x <- as.numeric(stats::filter(rnorm(1000), 0.7, method = "recursive"))
  expect_lt(cross_sampen(x, x + rnorm(1000, 0, 0.1)), cross_sampen(x, rnorm(1000)))
})
test_that("DFA alpha1 of the profile tracks the Hurst exponent", {
  set.seed(4); m <- cx_metrics(fgn_sim(1500, 0.9), rqa_on = FALSE); expect_lt(abs(m[["DFA_a1"]] - 0.9), 0.15)
  m5 <- cx_metrics(rnorm(1500), rqa_on = FALSE); expect_lt(abs(m5[["DFA_a1"]] - 0.5), 0.12)
  expect_true(all(is.na(cx_metrics(rnorm(100)))))
})
test_that("linear residuals rarely depart from IAAFT surrogates", {
  set.seed(5); p <- complexity_profile(list(HR = as.numeric(stats::filter(rnorm(1200), 0.5, method = "recursive"))), nsurr = 9)
  expect_true(mean(abs(p$z) >= 3, na.rm = TRUE) <= 0.25)
})
test_that("the moving-window view runs end to end with the retained measures (SD, alpha1, SampEn at a stated tolerance)", {
  df <- sim_session(list(hr_H = 0.8), 61); a <- analyse_session(df, test = FALSE); cx <- analyse_complexity(df, a, nsurr = 0)
  expect_true(all(c("HR", "SmO2") %in% cx$profile$signal)); expect_false("Power" %in% cx$profile$signal)
  expect_setequal(unique(cx$profile$metric), c("SD", "DFA_a1", "FD", "Continuation", "SampEn", "Tol", "A", "B"))   # v7.0: SampEn at a stated tolerance
  expect_null(cx$mse); expect_null(cx$mfdfa); expect_true(is.na(cx$coupling$cross_sampen))
  r <- cx$rolling$HR; expect_true(all(c("t_min", "SD", "DFA_a1") %in% names(r))); expect_gt(sum(is.finite(r$DFA_a1)), 10)
  expect_equal(nrow(complexity_summary(cx)), 1); expect_equal(sort(unique(cx$coupling$dcca$pair)), c("HR-SmO2 (beyond load)", "HR-SmO2 (raw signals)"))
  expect_equal(cx$profile$value[cx$profile$signal == "HR" & cx$profile$metric == "SD"], sd(cx_series(df, a)$HR))
})
test_that("the research set is still available to the verification scripts", {
  df <- sim_session(list(hr_H = 0.8), 61); a <- analyse_session(df, test = FALSE); cx <- analyse_complexity(df, a, nsurr = 3, full = TRUE)
  expect_true(all(c("DFA_a2", "MF_width", "SampEn", "MSE_CI") %in% cx$profile$metric)); expect_false(is.null(cx$mse))
  expect_true(all(is.na(cx$profile$z[cx$profile$signal == "Power"])))
})
test_that("HR zones cover the whole session and use the declared HRmax", {
  df <- sim_session(list(), 71); a <- analyse_session(df, test = FALSE); z <- hr_zones(df, a$seg, 190)
  expect_equal(sum(z$session_pct), 100, tolerance = 0.5); expect_equal(attr(z, "hrmax"), 190)
  expect_equal(attr(hr_zones(df, a$seg, NA), "source"), "observed peak")
})
test_that("the didactic athlete has ten dated sessions", {
  A <- athlete_sessions(); expect_length(A, 10); expect_true(all(diff(do.call(c, lapply(A, `[[`, "date"))) > 0))
})
