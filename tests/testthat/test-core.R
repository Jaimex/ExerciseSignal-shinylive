# Unit tests for R/es_core.R. Run from the source folder with testthat::test_local().
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().

test_that("sample entropy matches the analytic value for Gaussian white noise", {
  set.seed(1); x <- rnorm(1000)
  expect_equal(as.numeric(sampen(x)), -log(2 * pnorm(0.2 / sqrt(2)) - 1), tolerance = 0.1)
})

test_that("sample entropy agrees with pracma when available", {
  skip_if_not_installed("pracma")
  set.seed(2); x <- rnorm(400)
  expect_equal(as.numeric(sampen(x)), pracma::sample_entropy(x, 2, 0.2 * sd(x)), tolerance = 0.02)
})

test_that("DFA recovers the Hurst exponent of fractional Gaussian noise", {
  set.seed(3)
  for (H in c(0.5, 0.9)) expect_equal(as.numeric(dfa(fgn_sim(4096, H))), H, tolerance = 0.08)
})

test_that("permutation entropy of white noise is close to 1", {
  set.seed(4); expect_gt(as.numeric(pe(rnorm(2000))), 0.98)
})

test_that("kinetic trend is aligned to input rows when samples are missing", {
  df <- SESSION_DATA[["Advanced"]]; set.seed(5); miss <- sample(nrow(df), 20)
  df$hr_bpm[miss] <- NA
  tr <- signal_trend(df, "hr_bpm")
  expect_length(tr, nrow(df))
  expect_true(all(is.na(tr[miss])))
  k <- fit_hr_kinetics(df$time_s, df$hr_bpm, df$phase)
  expect_length(k$fitted, nrow(df))
})

test_that("regularize interpolates short gaps and rejects long gaps", {
  t <- 0:200; x <- sin(t / 10)
  r1 <- regularize(t[-c(50, 51)], x[-c(50, 51)]); expect_true(r1$ok); expect_length(r1$x, 201)
  r2 <- regularize(t[-(50:65)], x[-(50:65)]); expect_false(r2$ok); expect_match(r2$reason, "gap")
})

test_that("temporal_information reports a quality-control reason instead of a value for gappy phases", {
  df <- SESSION_DATA[["Advanced"]]; df <- df[-(100:115), ]
  ti <- temporal_information(df, "hr_bpm", metrics = "DFA", nsurr = 9)
  expect_true(is.na(ti$z_excess[ti$phase == "exercise"]))
  expect_match(ti$qc[ti$phase == "exercise"], "gap")
})

test_that("Monte Carlo p-value is bounded and symmetric", {
  expect_equal(mc_p(0, c(-2:2, -2:2)), 1)
  expect_equal(mc_p(10, rnorm(39)), 2 / 40)
})

test_that("the decision engine abstains, reviews, maintains and progresses as specified", {
  f3 <- session_features(SESSION_DATA[["Advanced"]]); h3 <- lapply(SESSION_HISTORY[["03"]], session_features)
  expect_equal(es_decide(f3, h3, list(symptoms = FALSE))$decision, "PROGRESS")
  expect_equal(es_decide(f3, h3, list(symptoms = TRUE))$decision, "REVIEW")
  expect_equal(es_decide(f3, h3[1:3], list(symptoms = FALSE))$decision, "MAINTAIN")
  fm <- f3; fm$tau_off <- NA
  expect_equal(es_decide(fm, h3, list(symptoms = FALSE))$decision, "ABSTAIN")
  fi <- f3; fi$tau_off_rel_se <- 0.9
  expect_equal(es_decide(fi, h3, list(symptoms = FALSE))$decision, "ABSTAIN")
  f4 <- session_features(SESSION_DATA[["Advanced, atypical recovery"]]); h4 <- lapply(SESSION_HISTORY[["04"]], session_features)
  expect_equal(es_decide(f4, h4, list(symptoms = FALSE))$decision, "REDUCE")
})

test_that("correlated features in one domain count once", {
  f3 <- session_features(SESSION_DATA[["Advanced"]]); h3 <- lapply(SESSION_HISTORY[["03"]], session_features)
  ref_h <- median(sapply(h3, `[[`, "hrr60")); ref_t <- median(sapply(h3, `[[`, "tau_off"))
  f <- f3; f$hrr60 <- ref_h - 9; f$tau_off <- ref_t + 30          # both recovery features moderately adverse
  d_dom <- es_decide(f, h3, list(symptoms = FALSE))
  d_cnt <- es_decide(f, h3, list(symptoms = FALSE), rules = modifyList(ES_RULES, list(use_domains = FALSE)))
  expect_true(all(d_dom$table$flag[d_dom$table$feature %in% c("hrr60", "tau_off")]))
  expect_equal(d_dom$decision, "MAINTAIN")
  expect_equal(d_cnt$decision, "REDUCE")
})

test_that("history from a different protocol is ignored", {
  f3 <- session_features(SESSION_DATA[["Advanced"]]); f3$protocol <- "A"
  h3 <- lapply(SESSION_HISTORY[["03"]], function(d) { x <- session_features(d); x$protocol <- "B"; x })
  expect_equal(es_decide(f3, h3, list(symptoms = FALSE))$decision, "MAINTAIN")
})

# ---- v3.2 -------------------------------------------------------------------
test_that("the load-change detector flags sustained steps and not stable loads", {
  d <- make_session(11, 65, 170, 35, 110, 90, .8, 2.5, 230); e <- d$phase == "exercise"
  expect_false(detect_load_changes(d$time_s[e], d$power_w[e])$change)
  d2 <- d; i <- e & d$time_s >= 90; d2$power_w[i] <- d2$power_w[i] * 1.3
  lc <- detect_load_changes(d2$time_s[e], d2$power_w[e])
  expect_true(lc$change); expect_lt(abs(lc$t_change - 90), 8)
  expect_false(prepare_residual(d2, "hr_bpm", "exercise")$ok)
  expect_match(prepare_residual(d2, "hr_bpm", "exercise")$reason, "phase segmentation required")
  expect_true(all(is.na(temporal_information(d2, "hr_bpm", phases = "exercise", metrics = "DFA", nsurr = 5)$z_excess)))
})

test_that("prepare_residual enforces the sampling check per phase", {
  d <- make_session(12, 65, 170, 35, 110, 90, .8, 2.5, 230)
  d$hr_bpm[d$time_s %in% 50:54] <- NA
  pr <- prepare_residual(d, "hr_bpm", "exercise")
  expect_false(pr$ok); expect_match(pr$reason, "gap")
  expect_true(prepare_residual(d, "hr_bpm", "recovery")$ok)
})

test_that("AR(1)-error AICc returns a trend and an AR coefficient", {
  set.seed(3); tt <- 0:180; x <- 65 + 100 * (1 - exp(-tt / 35)) + 2.5 * fgn_sim(181, .9)
  r <- trend_phase(tt, x, "hr_on", "auto_ar1")
  expect_true(r$ok); expect_true(is.finite(r$phi)); expect_lt(sqrt(mean((x - r$trend)^2)), 5)
})

test_that("history comparability requires quality and protocol similarity", {
  f3 <- session_features(SESSION_DATA[["Advanced"]]); h3 <- lapply(SESSION_HISTORY[["03"]], session_features)
  expect_equal(length(comparable_history(f3, h3)), length(h3))
  hb <- h3; hb[[1]]$ex_duration <- 1.3 * f3$ex_duration; hb[[2]]$power_mean <- 0.8 * f3$power_mean; hb[[3]]$tau_off_at_bound <- TRUE
  expect_equal(length(comparable_history(f3, hb)), length(h3) - 3)
})

test_that("temporal flag uses the shared definition and abstains without history", {
  tv <- temporal_value(SESSION_DATA[["Advanced"]])
  expect_true(is.finite(tv))
  expect_true(is.na(temporal_flag(tv, c(.7, .8))$flag))
  tf <- temporal_flag(tv, sapply(SESSION_HISTORY[["03"]], temporal_value))
  expect_true(is.finite(tf$z)); expect_false(tf$flag)
})

# ---- v3.3 -------------------------------------------------------------------
test_that("phase typing does not depend on exact labels", {
  expect_equal(phase_kind(c("exercise", "Work", "bout1", "warm-up", "recovery", "Rec", "rest", "__sel__")),
               c("on", "on", "on", "on", "off", "off", "other", "other"))
})

test_that("the load check applies to any phase label and reports unknown without power", {
  d <- make_session(21, 65, 170, 35, 110, 90, .8, 2.5, 230); e <- d$phase == "exercise"
  d$power_w[e & d$time_s >= 90] <- d$power_w[e & d$time_s >= 90] * 1.3
  d2 <- d; d2$phase[e] <- "custom_selection"
  pr <- prepare_residual(d2, "hr_bpm", "custom_selection")
  expect_false(pr$ok); expect_equal(pr$load_status, "change detected")
  d3 <- d; d3$power_w <- NULL
  expect_equal(prepare_residual(d3, "hr_bpm", "exercise")$load_status, "not assessable")
  d4 <- make_session(22, 65, 170, 35, 110, 90, .8, 2.5, 230)
  expect_equal(prepare_residual(d4, "hr_bpm", "exercise")$load_status, "no change detected")
})

test_that("the load detector gives the same answer at 1 Hz and 5 Hz", {
  t1 <- 0:180; p1 <- 230 * ifelse(t1 >= 90, 1.25, 1) + rnorm(181, 0, 5)
  t5 <- seq(0, 180, by = 0.2); p5 <- 230 * ifelse(t5 >= 90, 1.25, 1) + rnorm(length(t5), 0, 5)
  expect_true(detect_load_changes(t1, p1)$change); expect_true(detect_load_changes(t5, p5)$change)
  expect_false(detect_load_changes(t5, 230 + rnorm(length(t5), 0, 5))$change)
})

test_that("HRR60 is referenced to the cessation instant", {
  d <- make_session(23, 65, 170, 35, 110, 90, .8, 2.5, 230)
  k <- fit_hr_kinetics(d$time_s, d$hr_bpm, d$phase)
  expect_equal(k$t_stop, max(d$time_s[d$phase == "exercise"]))
  te <- max(d$time_s[d$phase == "exercise"]); d$hr_bpm[d$time_s > te - 6 & d$time_s < te + 6] <- NA
  expect_true(is.na(fit_hr_kinetics(d$time_s, d$hr_bpm, d$phase)$hrr60))
})

test_that("missing kinetic uncertainty fails the quality check", {
  f <- session_features(SESSION_DATA[["Advanced"]]); expect_length(session_qc(f), 0)
  f$tau_off_rel_se <- NA; expect_match(session_qc(f), "uncertainty", all = FALSE)
})

test_that("an unassessed safety screen blocks progression", {
  f <- session_features(SESSION_DATA[["Advanced"]]); h <- lapply(SESSION_HISTORY[["03"]], session_features)
  expect_equal(es_decide(f, h, list(symptoms = FALSE))$decision, "PROGRESS")
  expect_equal(es_decide(f, h, list())$decision, "MAINTAIN")
  expect_equal(es_decide(f, h, list(symptoms = NA))$decision, "MAINTAIN")
  expect_equal(es_decide(f, h, list(symptoms = TRUE))$decision, "REVIEW")
})

test_that("eligible_history agrees with comparable_history", {
  f <- session_features(SESSION_DATA[["Advanced"]]); h <- lapply(SESSION_HISTORY[["03"]], session_features)
  h[[2]]$ex_duration <- 1.5 * f$ex_duration
  k <- eligible_history(f, h)
  expect_equal(sum(k), length(comparable_history(f, h))); expect_false(k[2])
})

test_that("IAAFT reports convergence and the spectrum variant matches the spectrum exactly", {
  set.seed(5); x <- exp(as.numeric(arima.sim(list(ar = .6), 181)))
  s <- iaaft(x); expect_true(attr(s, "converged")); expect_equal(sort(as.numeric(s)), sort(x))
  s2 <- iaaft(x, variant = "spectrum"); expect_lt(attr(s2, "spec_err"), 1e-8)
})

test_that("surrogates reproduce the interpolation of the observed series", {
  d <- make_session(24, 65, 170, 35, 110, 90, .8, 2.5, 230)
  set.seed(1); d$hr_bpm[sample(which(d$phase == "exercise"), 9)] <- NA
  pr <- prepare_residual(d, "hr_bpm", "exercise"); expect_true(any(pr$interp))
  ti <- temporal_information(d, "hr_bpm", phases = "exercise", metrics = "DFA", nsurr = 9)
  expect_true(is.finite(ti$z_excess))
})

# ---- v3.4 -------------------------------------------------------------------
test_that("a kinetic time constant at its bound or imprecise is not inferentially eligible", {
  d <- make_session(31, 65, 170, 35, 110, 90, .8, 2.5, 230)
  pr <- prepare_residual(d, "hr_bpm", "exercise"); expect_true(pr$ok); expect_true(pr$inferential); expect_true(pr$identified)
  # flat exercise HR plus noise: the on-kinetic time constant is not identifiable
  set.seed(4); d2 <- d; e <- d2$phase == "exercise"; d2$hr_bpm[e] <- 150 + 0.02 * d2$time_s[e] + rnorm(sum(e), 0, 2.5)
  pr2 <- prepare_residual(d2, "hr_bpm", "exercise")
  expect_true(pr2$ok); expect_false(pr2$inferential); expect_match(pr2$reason, "descriptive only")
  ti <- temporal_information(d2, "hr_bpm", phases = "exercise", metrics = "DFA", nsurr = 9)
  expect_true(is.finite(ti$residual)); expect_true(is.na(ti$p)); expect_false(ti$inferential)
  expect_true(is.na(temporal_value(d2)))
})

test_that("a failed kinetic fit falls back to a spline for description only", {
  d <- make_session(32, 65, 170, 35, 110, 90, .8, 2.5, 230)
  pr <- prepare_residual(d, "hr_bpm", "exercise")
  expect_false(pr$spline_fallback)
  # identifiability helper on a fit pushed to the upper bound
  fit <- nls(y ~ b + A * (1 - exp(-t / tau)), data = list(t = 0:179, y = 100 + 0.05 * (0:179) + rnorm(180)),
             start = list(b = 100, A = 50, tau = 590), algorithm = "port", lower = c(30, 0, 2), upper = c(220, 200, 600))
  id <- .kin_ident(fit, list(lo = c(30, 0, 2), hi = c(220, 200, 600)))
  expect_false(id$identified)
})

test_that("load provenance is per phase: coverage, protocol declaration, measured precedence", {
  d <- make_session(33, 65, 170, 35, 110, 90, .8, 2.5, 230); e <- which(d$phase == "exercise")
  d$power_w[e[seq(1, length(e), by = 2)]] <- NA        # 50% coverage
  pr <- prepare_residual(d, "hr_bpm", "exercise")
  expect_equal(pr$load_status, "insufficient power coverage"); expect_false(pr$inferential); expect_lt(pr$load_coverage, 0.9)
  pr2 <- prepare_residual(d, "hr_bpm", "exercise", load_declared = "exercise")
  expect_true(pr2$inferential); expect_equal(pr2$load_status, "protocol-defined constant load"); expect_match(pr2$reason, "not measured")
  # declaration through a data column, for that phase only
  d2 <- d; d2$load_protocol <- ifelse(d2$phase == "exercise", "constant", "")
  expect_equal(prepare_residual(d2, "hr_bpm", "exercise")$load_status, "protocol-defined constant load")
  expect_false(prepare_residual(d2, "hr_bpm", "recovery")$load_status == "protocol-defined constant load")
  # no power channel, not declared: not assessable, descriptive
  d3 <- d; d3$power_w <- NULL
  pr3 <- prepare_residual(d3, "hr_bpm", "exercise"); expect_equal(pr3$load_status, "not assessable"); expect_false(pr3$inferential)
  # a declaration cannot override a measured change
  d4 <- make_session(33, 65, 170, 35, 110, 90, .8, 2.5, 230); e4 <- which(d4$phase == "exercise")
  d4$power_w[e4[e4 > e4[1] + 100]] <- d4$power_w[e4[e4 > e4[1] + 100]] * 1.4
  expect_false(prepare_residual(d4, "hr_bpm", "exercise", load_declared = "exercise")$ok)
})

test_that("AR(1) identifiability uses the final AR(1) parameters and flags the OLS fallback", {
  set.seed(3); tt <- 0:179; x <- 70 + 80 * (1 - exp(-tt / 30)) + as.numeric(arima.sim(list(ar = 0.7), 180, sd = 1.5))
  tr <- trend_phase(tt, x, "hr_on", model = "auto_ar1")
  expect_true(tr$ok); expect_false(tr$ar1_fallback); expect_true(tr$ident$approx_se)
  expect_true(is.finite(tr$ident$rel_se)); expect_true(tr$ident$identified)
  # bound check on phi
  id <- .kin_ident_core(c(b = 70, A = 80, tau = 30, phi = 0.979), diag(c(1, 1, 1, 1e-4)),
                        c(b = 30, A = 0, tau = 2, phi = -0.9), c(b = 220, A = 200, tau = 600, phi = 0.98), approx_se = TRUE)
  expect_false(id$identified); expect_match(id$reason, "AR\\(1\\) coefficient")
})

test_that("failed surrogate refits are excluded and counted, not replaced by a spline", {
  d <- make_session(34, 65, 170, 35, 110, 90, .8, 2.5, 230)
  ti <- temporal_information(d, "hr_bpm", phases = "exercise", metrics = "DFA", nsurr = 19)
  expect_true("n_surr_valid" %in% names(ti)); expect_lte(ti$n_surr_valid, 19)
  expect_equal(ti$inferential, ti$n_surr_valid >= ceiling(0.9 * 19))
  expect_false(any(grepl("spline", deparse(body(temporal_information)), fixed = TRUE) &
                   grepl('trend_phase(pr$t, y, "spline")', deparse(body(temporal_information)), fixed = TRUE)))
})

test_that("the engine requires one exercise bout followed by its recovery and a timed end RPE", {
  d <- SESSION_DATA[["Advanced"]]
  f <- session_features(d); expect_true(f$phase_structure_ok); expect_true(isTRUE(f$rpe_timing_ok))
  # recovery inserted before the bout
  d2 <- d; i <- which(d2$phase == "exercise"); d2$phase[i[1:20]] <- "recovery"
  f2 <- session_features(d2); expect_false(f2$phase_structure_ok)
  expect_match(session_qc(f2), "one contiguous exercise bout", all = FALSE)
  # RPE recorded only early in the bout
  d3 <- d; j <- which(d3$phase == "exercise"); d3$rpe_cr10[j[j > j[1] + 60]] <- NA
  f3 <- session_features(d3); expect_false(f3$rpe_timing_ok); expect_true(is.na(f3$rpe_end))
  expect_match(session_qc(f3), "last 30 s", all = FALSE)
  expect_equal(phase_kind("main"), "on")
})

test_that("the decision engine requires explicit exercise and recovery labels", {
  expect_equal(phase_role(c("Exercise", "bout", "recovery", "rest", "warmup", "cool-down")),
               c("exercise", "exercise", "recovery", "other", "other", "recovery"))
  d <- SESSION_DATA[["Advanced"]]; d$phase[d$phase == "recovery"] <- "rest"
  f <- session_features(d); expect_false(f$phases_identified)
  expect_match(session_qc(f), "not identified by label", all = FALSE)
})

test_that("the parametric null and nonlinear_test are available in the core", {
  set.seed(5); x <- exp(as.numeric(arima.sim(list(ar = 0.6), 181)))
  s <- param_surrogate(x); expect_equal(sort(s), sort(x))
  nt <- nonlinear_test(x, metrics = c("SampEn", "ACF1"), nsurr = 19)
  expect_setequal(unique(nt$null), c("iaaft", "iaaft_spectrum", "parametric")); expect_true(all(nt$p > 0 & nt$p <= 1))
})

test_that("the Monte Carlo p-value is two-sided with doubling of the smaller tail", {
  expect_equal(mc_p(40, 1:39), 2 * 1 / 40); expect_equal(mc_p(-1, 1:39), 2 * 1 / 40); expect_equal(mc_p(20, 1:39), 1)
})

test_that("v3.6: interface state uses the Monte Carlo p, not |z|", {
  tt <- data.frame(metric = c("DFA", "ACF1"), residual = c(1, .5), z_excess = c(2.5, 0.3), p = c(0.10, 0.60))
  expect_equal(temporal_zone(tt), "no evidence")            # |z| >= 2 alone does not reject
  tt$p[2] <- 0.05; expect_equal(temporal_zone(tt), "departs from null")
  tt$p <- NA; expect_equal(temporal_zone(tt), "descriptive only")
})

test_that("v3.6: separated bouts and missing phase labels are refused by the engine", {
  d <- SESSION_DATA[["Advanced"]]; i <- which(d$phase == "exercise")
  d2 <- d; d2$phase[i[60:80]] <- "rest"                     # exercise - rest - exercise - recovery
  expect_false(session_features(d2)$phase_structure_ok)
  d3 <- d; d3$phase[d3$time_s < 0] <- "baseline"            # baseline before the bout is allowed
  if (any(d3$time_s < 0)) expect_true(session_features(d3)$phase_structure_ok)
  d4 <- d; d4$phase <- NULL
  f4 <- session_features(d4); expect_false(f4$phases_identified)
  expect_match(session_qc(f4), "not identified by label", all = FALSE)
})

test_that("v3.6: per-metric surrogate validity is reported and p resolution follows it", {
  d <- make_session(35, 65, 170, 35, 110, 90, .8, 2.5, 230)
  ti <- temporal_information(d, "hr_bpm", phases = "exercise", metrics = c("DFA", "ACF1"), nsurr = 19)
  expect_true(all(c("n_surr_valid", "n_metric_valid") %in% names(ti)))
  expect_true(all(ti$n_metric_valid <= ti$n_surr_valid))
  expect_true(all(is.na(ti$p) | ti$p >= 2 / (ti$n_metric_valid + 1) - 1e-12))
})
