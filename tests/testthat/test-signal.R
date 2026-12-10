# Unit tests for R/es_signal.R (ExerciseSignal v5.2)
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().

test_that("segmentation recovers simulated work bouts", {
  df <- sim_session(list(), 11); tr <- attr(df, "truth"); sg <- segment_session(df$time_s, df$power_w)
  expect_equal(max(sg$seg$bout), 6)
  expect_gt(mean((tr$segment == "work") == (sg$seg$segment == "work")), 0.99)
  expect_equal(sg$seg$segment[1], "pre"); expect_equal(tail(sg$seg$segment, 1), "post")
})
test_that("no work/recovery contrast is treated as one bout", {
  sg <- segment_session(0:599, 200 + rnorm(600, 0, 3))
  expect_true(all(sg$seg$segment == "work")); expect_match(sg$note, "one bout")
})
test_that("read_session maps aliases, regularises to 1 Hz and keeps sRPE", {
  raw <- data.frame(Time = seq(0, 600, by = 2), HR = 120, SmO2 = 60, Watts = rep(c(100, 250), length.out = 301), RPE = c(7, rep(NA, 300)))
  d <- read_session(raw)
  expect_equal(diff(d$time_s)[1], 1); expect_equal(nrow(d), 601); expect_equal(d$srpe[1], 7)
  expect_error(read_session(data.frame(time = 1:10, hr = 1:10)), "power")
})
test_that("gaps longer than 3 s are not interpolated", {
  raw <- data.frame(time_s = c(0:100, 110:300), power_w = 200, hr_bpm = 120)
  d <- read_session(raw); expect_true(all(is.na(d$hr_bpm[d$time_s > 100 & d$time_s < 110])))
})
test_that("fit_exp recovers a time constant and refuses flat data", {
  t <- 0:119; x <- 100 + 50 * exp(-t / 30) + rnorm(120, 0, 0.5)
  f <- fit_exp(t, x); expect_true(f$ok); expect_lt(abs(f$tau - 30), 4)
  expect_false(fit_exp(t, rep(100, 120) + rnorm(120, 0, 1))$ok)
  expect_false(fit_exp(0:9, 1:10)$ok)
})
test_that("load model recovers gain and asymmetric time constants", {
  df <- sim_session(list(G = 0.40, tau_on = 25, tau_off = 60, hr_sd = 0.8), 21)
  sg <- segment_session(df$time_s, df$power_w)$seg; m <- load_model(df, "hr_bpm", sg)
  expect_lt(abs(m$G - 0.40), 0.03); expect_lt(abs(m$tau_up - 25), 6); expect_lt(abs(m$tau_down - 60), 12)
  expect_gt(m$r2, 0.95); expect_lt(abs(m$decouple_pct), 3)
})
test_that("decoupling responds to HR-per-watt drift", {
  a0 <- analyse_session(sim_session(list(drift_g = 0), 31), test = FALSE)
  a1 <- analyse_session(sim_session(list(drift_g = 0.2), 31), test = FALSE)
  expect_gt(a1$summary$hr_decouple_pct - a0$summary$hr_decouple_pct, 6)
})
test_that("bout-to-bout slowing of recovery is detected and reported", {
  a <- analyse_session(sim_session(list(slow_off = 0.8), 41), test = FALSE)
  expect_gt(a$summary$hr_tau_off_change, 30)
  expect_true(any(grepl("HR recovery time constant lengthened", a$interpretation$signal)))
})
test_that("matched didactic cases share session means with the reference", {
  r <- case_data(ES_SIG_CASES[[1]])
  for (k in 2:4) { d <- case_data(ES_SIG_CASES[[k]])
    expect_equal(mean(d$hr_bpm), mean(r$hr_bpm), tolerance = 0.06); expect_equal(mean(d$smo2_pct), mean(r$smo2_pct), tolerance = 0.06) }
})
test_that("residual structure returns NA below the minimum length and valid p values otherwise", {
  expect_true(is.na(residual_structure(rnorm(100))$DFA))
  r <- residual_structure(rnorm(400), nsurr = 19); expect_true(r$p_SampEn > 0 && r$p_SampEn <= 1)
  expect_lt(abs(r$DFA - 0.5), 0.15)
})
test_that("short bouts disable pacing structure and the statement says so", {
  a <- analyse_session(case_data(ES_SIG_CASES[[5]]), test = FALSE)
  expect_true(is.na(a$summary$power_dfa)); expect_true(any(grepl("too short for pacing", a$interpretation$signal)))
})
test_that("sessions without SmO2 are analysed with HR and power only", {
  df <- sim_session(list(), 51); df$smo2_pct <- NA
  a <- analyse_session(df, test = FALSE); expect_null(a$model_smo2); expect_true(is.finite(a$summary$hr_G))
})

test_that("v6.4: the optional delay term recovers a dead time and leaves the default unchanged", {
  df <- sim_session(list(hr_sd = 0.3, s_sd = 0), 5); sg <- segment_session(df$time_s, df$power_w)$seg
  m0 <- load_model(df, "hr_bpm", sg); m00 <- load_model(df, "hr_bpm", sg, delays = 0)
  expect_equal(m0$residual, m00$residual); expect_equal(m0$delay, 0L)
  lag <- df; lag$hr_bpm <- c(rep(df$hr_bpm[1], 10), df$hr_bpm[seq_len(nrow(df) - 10)])
  md <- load_model(lag, "hr_bpm", sg, delays = seq(0, 20, 2))
  expect_equal(md$delay, 10L)
  expect_lt(md$resid_sd, load_model(lag, "hr_bpm", sg)$resid_sd)
})

test_that("v6.6: the SmO2 model estimates its delay by default; HR stays without delay", {
  df <- sim_session(list(hr_sd = 0.3, s_sd = 0.2), 11)
  lag <- df; lag$smo2_pct <- c(rep(df$smo2_pct[1], 8), df$smo2_pct[seq_len(nrow(df) - 8)])
  a <- analyse_session(lag, test = FALSE)
  expect_equal(a$model_smo2$delay, 8L); expect_equal(a$model_hr$delay, 0L)
})

test_that("the reader does not extrapolate a signal that ends before the session", {
  d <- data.frame(time_s = 0:599, power_w = rep(c(100, 250), each = 300), hr_bpm = c(100 + (0:499) / 10, rep(NA, 100)))
  s <- read_session(d)
  expect_true(all(is.na(s$hr_bpm[501:600]))); expect_equal(s$hr_bpm[500], d$hr_bpm[500])
})
test_that("beat-to-beat intervals are kept beat by beat, cleaned and reported in the moving windows", {
  set.seed(9); df <- sim_session(list(), 91); bt <- cumsum(60 / pmax(df$hr_bpm, 40)); bt <- bt[bt < max(df$time_s)]
  rr <- 1000 * diff(c(0, bt)) * (1 + rnorm(length(bt), 0, 0.02)); rr[c(50, 400)] <- 3000          # two artefacts
  raw <- rbind(transform(df, rr_ms = NA), data.frame(time_s = bt, power_w = NA, hr_bpm = NA, smo2_pct = NA, srpe = NA, rr_ms = rr))
  s <- read_session(raw); r <- attr(s, "rr")
  expect_false(is.null(r)); expect_true(all(r$rr_ms < 2000)); expect_equal(nrow(s), nrow(df))
  expect_equal(s$hr_bpm, df$hr_bpm, tolerance = 1e-8)
  a <- analyse_session(s, test = FALSE); cx <- analyse_complexity(s, a, nsurr = 0)
  expect_true(all(c("t_min", "DFA_a1") %in% names(cx$rolling$RR))); expect_gt(sum(is.finite(cx$rolling$RR$DFA_a1)), 5)
  expect_true(is.finite(cx$rr$DFA_a1)); expect_null(attr(read_session(df), "rr"))
})
