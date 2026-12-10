# Study R (v6.8: sign tests on untied pairs only; public aggregates; RR alpha1 with boxes matched to 4-16 s.
# v6.6: SmO2 delay estimated by default, RR comparison and derivative-regression benchmark): ExerciseSignal on 18 real incremental cycling tests with HR, vastus lateralis SmO2 and power
# (HEALTH-UNORTE II). Data in inst/extdata/project/hu2 (de-identified). For each test: segmentation, power model for HR and
# SmO2 (standard, with dead time, extended), recovery kinetics after cessation, load-adjustment controls on the
# residuals (raw, smoothness priors, power shifted within the record, recorded power, recorded power + delay),
# HR-SmO2 coupling before and after removing the load, and model-based responses at 70% of peak power.
suppressPackageStartupMessages(library(parallel))
source("R/es_paths.R"); source("R/es_core.R"); source("R/es_signal.R"); source("R/es_complexity.R"); source("analysis/controls_lib.R")
fs <- Sys.glob("inst/extdata/project/hu2/HU2_test*.csv"); if (!length(fs)) stop("inst/extdata/project/hu2 not found: run from the root of the ExerciseSignal source folder.")
QC <- read.csv("inst/extdata/project/hu2/_qc.csv")
CORES <- as.integer(Sys.getenv("ES_CORES", "2"))
# RR alpha1 with box sizes matched in duration to 4-16 s: boxes from round(4 / mean RR) to round(16 / mean RR) beats
A1_rr_sec <- function(rr_ms) { m <- mean(rr_ms, na.rm = TRUE) / 1000; as.numeric(dfa(rr_ms, smin = max(4, round(4 / m)), smax = round(16 / m), k = 8)) }
longest <- function(ok) { r <- runs_of(which(ok)); if (!length(r)) integer(0) else r[[which.max(lengths(r))]] }
# doremi-style benchmark (Mongin et al.): first-order model estimated by regressing the derivative of the signal on the
# signal and the excitation, dy/dt = b0 + b1*y + b2*u, with derivatives from generalised local linear approximation
# (embedding 5 s), single subject; tau = -1/b1, gain = -b2/b1. Re-implemented here from the package documentation.
glla_d1 <- function(y, e = 5) { h <- (e - 1) / 2; t <- -h:h; w <- t / sum(t^2); n <- length(y)
  out <- rep(NA_real_, n); for (i in (h + 1):(n - h)) out[i] <- sum(w * y[(i - h):(i + h)]); out }
doremi_like <- function(df, sig, used) {
  y <- df[[sig]]; u <- df$power_w; dy <- glla_d1(y); ok <- used & is.finite(dy) & is.finite(y) & is.finite(u)
  if (sum(ok) < 200) return(NULL); f <- lm(dy[ok] ~ y[ok] + u[ok]); b <- coef(f); tau <- -1 / b[2]; k <- -b[3] / b[2]; yeq <- -b[1] / b[2]
  if (!is.finite(tau) || tau <= 0) return(list(tau = NA, r2 = NA, resid = rep(NA_real_, length(y))))
  # integrate the fitted equation from the first used sample to obtain the estimated signal
  i0 <- which(used)[1]; yh <- rep(NA_real_, length(y)); yh[i0] <- y[i0]; uu <- u; uu[!is.finite(uu)] <- 0
  for (i in (i0 + 1):length(y)) yh[i] <- yh[i - 1] + (yeq + k * uu[i - 1] - yh[i - 1]) * (1 - exp(-1 / tau))
  r <- y - yh; r[!used] <- NA
  list(tau = unname(tau), k = unname(k), r2 = 1 - sum(r^2, na.rm = TRUE) / sum((y[used] - mean(y[used], na.rm = TRUE))^2, na.rm = TRUE), resid = r) }
ctrl <- function(df, a, sig, m) {
  if (is.null(m)) return(NULL)
  dl <- if (sig == "smo2_pct") ES_SIG_RULES$model_delays_smo2 else 0
  j <- longest(m$used & is.finite(m$residual)); if (length(j) < 200) return(NULL)
  raw <- df[[sig]][j]; df2 <- df
  sh <- sapply(c(.25, .5, .75), function(f) { df2$power_w <- shift_power(df$power_w, f); ms <- load_model(df2, sig, a$seg, delays = dl); A1(ms$residual[j]) })
  md <- load_model(df, sig, a$seg, delays = seq(0, 20, 2)); m0 <- load_model(df, sig, a$seg, delays = 0); mx <- load_model_ext(df, a$seg, sig)
  dr <- doremi_like(df, sig, m$used)
  data.frame(n = length(j), raw_a1 = A1(raw), sp_a1 = A1(smoothness_priors(raw, 500)), shift_a1 = median(sh), adj_a1 = A1(m$residual[j]),
             nodelay_a1 = A1(m0$residual[j]), r2_nodelay = m0$r2, model_delay = m$delay %||% 0,
             doremi_a1 = if (is.null(dr)) NA else A1(dr$resid[j]), doremi_r2 = if (is.null(dr)) NA else dr$r2, doremi_tau = if (is.null(dr)) NA else dr$tau,
             delay_a1 = A1(md$residual[j]), delay = md$delay, ext_a1 = A1(mx$residual[j]), r2 = m$r2, r2_delay = md$r2, r2_ext = mx$r2,
             tau_up = m$tau_up, tau_down = m$tau_down, G = m$G, resid_sd = m$resid_sd, decouple = m$decouple_pct,
             raw_se_fixed = as.numeric(sampen(raw, r_abs = 0.2 * sd(m$residual[j]))), adj_se = as.numeric(sampen(m$residual[j])))
}
one <- function(f) {
  df <- read_session(read.csv(f)); ph <- read.csv(f)$phase; case <- sub("HU2_test", "", sub("\\.csv$", "", basename(f)))
  a <- analyse_session(df, test = FALSE); kin <- a$kinetics; lastb <- max(a$seg$bout)
  pk <- max(stats::filter(df$power_w, rep(1 / 30, 30), sides = 2), na.rm = TRUE); iwu <- which(ph == "warm-up"); iwu <- tail(iwu, 60)
  hr <- ctrl(df, a, "hr_bpm", a$model_hr); sm <- ctrl(df, a, "smo2_pct", a$model_smo2)
  # coupling on the longest stretch where both residuals exist
  cp <- c(raw16 = NA, raw32 = NA, raw64 = NA, res16 = NA, res32 = NA, res64 = NA, nd16 = NA, nd32 = NA, nd64 = NA)
  if (!is.null(a$model_smo2)) { j <- longest(a$model_hr$used & a$model_smo2$used & is.finite(a$model_hr$residual) & is.finite(a$model_smo2$residual))
    if (length(j) >= 256) { sc <- c(16, 32, 64); r1 <- dcca_rho(df$hr_bpm[j], df$smo2_pct[j], sc); r2 <- dcca_rho(a$model_hr$residual[j], a$model_smo2$residual[j], sc)
      ms0 <- load_model(df, "smo2_pct", a$seg, delays = 0); r3 <- dcca_rho(a$model_hr$residual[j], ms0$residual[j], sc)
      cp <- c(raw16 = r1[1], raw32 = r1[2], raw64 = r1[3], res16 = r2[1], res32 = r2[2], res64 = r2[3], nd16 = r3[1], nd32 = r3[2], nd64 = r3[3]) } }
  # model steady-state response at 70% of peak power, relative to the warm-up level and to the observed range
  hr_wu <- mean(df$hr_bpm[iwu], na.rm = TRUE); hr_pk <- max(stats::filter(df$hr_bpm, rep(1 / 30, 30), sides = 2), na.rm = TRUE); p_wu <- mean(df$power_w[iwu])
  hr70 <- if (!is.null(a$model_hr)) (a$model_hr$G * (0.7 * pk - p_wu)) / (hr_pk - hr_wu) else NA
  s_wu <- mean(df$smo2_pct[iwu], na.rm = TRUE); s_min <- suppressWarnings(min(stats::filter(df$smo2_pct, rep(1 / 30, 30), sides = 2)[ph == "ramp"], na.rm = TRUE))
  s70 <- if (!is.null(a$model_smo2)) (-a$model_smo2$G * (0.7 * pk - p_wu)) / (s_wu - s_min) else NA
  # 1 Hz HR against beat-to-beat RR: DFA alpha1 in 120 s windows (30 s steps) over the warm-up and ramp; RR alpha1 on
  # beats 4-16 (as in RR-based threshold work), 1 Hz alpha1 on 4-16 s of the interpolated HR, on the same windows
  fr <- sub("\\.csv$", "_rr.csv", file.path(dirname(f), "rr", basename(f))); rrw <- NULL
  if (file.exists(fr)) { rr <- read.csv(fr); rr <- rr[rr$rr_ms > 250 & rr$rr_ms < 2000, ]
    bt <- cumsum(rr$rr_ms) / 1000; bt <- bt + median(rr$time_s - bt)                       # beat times on the session clock
    med <- stats::runmed(rr$rr_ms, 11); keep <- abs(rr$rr_ms - med) <= 0.2 * med; corrected <- 1 - mean(keep)
    rrv <- ifelse(keep, rr$rr_ms, med); ex <- which(ph %in% c("warm-up", "ramp")); t1 <- df$time_s[min(ex)]; t2 <- df$time_s[max(ex)]
    hr_from_rr <- approx(bt, 60000 / rrv, df$time_s, ties = mean)$y                       # 1 Hz HR built from the beats, as in ACTES
    st <- seq(t1, t2 - 120, by = 30)
    rrw <- do.call(rbind, lapply(st, function(t0) { ib <- which(bt >= t0 & bt < t0 + 120); is <- which(df$time_s >= t0 & df$time_s < t0 + 120)
      if (length(ib) < 60 || sum(is.finite(df$hr_bpm[is])) < 100) return(NULL)
      data.frame(case = as.integer(case), t_mid = t0 + 60, pct_peak = 100 * mean(df$power_w[is]) / pk, hr = mean(df$hr_bpm[is], na.rm = TRUE),
                 rr_a1 = A1(rrv[ib]), rr_a1_sec = A1_rr_sec(rrv[ib]), rr_mean_ms = mean(rrv[ib]), hz_a1 = A1(df$hr_bpm[is]), hzrr_a1 = A1(hr_from_rr[is]), hz_res_a1 = if (!is.null(a$model_hr)) A1(a$model_hr$residual[is]) else NA,
                 hz_res_sd = if (!is.null(a$model_hr)) sd(a$model_hr$residual[is], na.rm = TRUE) else NA,
                 sm_res_a1 = if (!is.null(sm)) A1(a$model_smo2$residual[is]) else NA,
                 sm_res_sd = if (!is.null(sm)) sd(a$model_smo2$residual[is], na.rm = TRUE) else NA, corrected = corrected) })) }
  pre <- function(d, p) if (is.null(d)) NULL else setNames(d, paste0(p, names(d)))
  cbind(data.frame(case = as.integer(case), n_bouts = max(a$seg$bout), seg_note = a$seg_note, peak_power = pk, warmup_power = p_wu,
    hr_peak = hr_pk, hr_wu = hr_wu, smo2_wu = s_wu, smo2_min = s_min, rec_hr_tau = kin$hr_tau_off[lastb], rec_smo2_tau = kin$smo2_tau_reox[lastb],
    hr70_frac = hr70, smo2_70_frac = s70, has_smo2 = !is.null(sm),
    sm_tau_up_model = if (!is.null(a$model_smo2)) a$model_smo2$tau_up else NA, sm_tau_down_model = if (!is.null(a$model_smo2)) a$model_smo2$tau_down else NA),
    if (is.null(hr)) NULL else pre(hr, "hr_"), if (is.null(sm)) data.frame(sm_n = NA) else pre(sm, "sm_"), as.data.frame(t(cp))) -> row
  list(row = row, rr = rrw)
}
OUT <- mclapply(fs, function(f) tryCatch(one(f), error = function(e) { message(f, ": ", conditionMessage(e)); NULL }), mc.cores = CORES)
RRW <- do.call(rbind, lapply(OUT, `[[`, "rr")); write.csv(RRW, "results/studyR_rr_windows.csv", row.names = FALSE)
R <- lapply(OUT, `[[`, "row")
R <- do.call(plyr_rbind <- function(...) { L <- list(...); nm <- unique(unlist(lapply(L, names)))
  do.call(rbind, lapply(L, function(d) { for (k in setdiff(nm, names(d))) d[[k]] <- NA; d[nm] })) }, R)
R <- R[order(R$case), ]; write.csv(R, "results/studyR_hu2.csv", row.names = FALSE)
# paired contrasts (Hodges-Lehmann with Wilcoxon CI)
# Paired contrasts. Ties (identical estimates, |d| < 1e-9, e.g. when the delay model selects the same delay) are
# counted separately. The sign test uses untied pairs only; with fewer than 6 untied pairs neither the sign test nor
# the Hodges-Lehmann interval is reported, and the result is given as counts.
hl <- function(x, y) { d <- y - x; d <- d[is.finite(d)]; tie <- abs(d) < 1e-9; nu <- sum(!tie)
  est <- lo <- hi <- p <- NA_real_
  if (nu >= 6) { w <- suppressWarnings(wilcox.test(d, conf.int = TRUE, exact = FALSE)); est <- unname(w$estimate); lo <- w$conf.int[1]; hi <- w$conf.int[2]
    p <- binom.test(sum(d[!tie] < 0), nu)$p.value }
  data.frame(n = length(d), median_x = median(x[is.finite(y - x)]), median_y = median(y[is.finite(y - x)]), hl = est, lo = lo, hi = hi,
             n_lower = sum(d < 0 & !tie), n_tied = sum(tie), n_higher = sum(d > 0 & !tie), p_sign = p) }
C <- rbind(
  cbind(signal = "HR", contrast = "raw -> power-adjusted", hl(R$hr_raw_a1, R$hr_adj_a1)),
  cbind(signal = "HR", contrast = "raw -> shifted power", hl(R$hr_raw_a1, R$hr_shift_a1)),
  cbind(signal = "HR", contrast = "raw -> smoothness priors", hl(R$hr_raw_a1, R$hr_sp_a1)),
  cbind(signal = "HR", contrast = "smoothness priors -> power-adjusted", hl(R$hr_sp_a1, R$hr_adj_a1)),
  cbind(signal = "HR", contrast = "power model -> with delay", hl(R$hr_adj_a1, R$hr_delay_a1)),
  cbind(signal = "HR", contrast = "power model -> extended", hl(R$hr_adj_a1, R$hr_ext_a1)),
  cbind(signal = "SmO2", contrast = "raw -> power-adjusted", hl(R$sm_raw_a1, R$sm_adj_a1)),
  cbind(signal = "SmO2", contrast = "raw -> shifted power", hl(R$sm_raw_a1, R$sm_shift_a1)),
  cbind(signal = "SmO2", contrast = "raw -> smoothness priors", hl(R$sm_raw_a1, R$sm_sp_a1)),
  cbind(signal = "SmO2", contrast = "smoothness priors -> power-adjusted", hl(R$sm_sp_a1, R$sm_adj_a1)),
  cbind(signal = "SmO2", contrast = "power model -> with delay", hl(R$sm_adj_a1, R$sm_delay_a1)),
  cbind(signal = "HR-SmO2", contrast = "rhoDCCA 32 s: raw -> residual", hl(R$raw32, R$res32)),
  cbind(signal = "HR-SmO2", contrast = "rhoDCCA 32 s: residual without SmO2 delay -> with", hl(R$nd32, R$res32)),
  cbind(signal = "SmO2", contrast = "power model without delay -> with (default)", hl(R$sm_nodelay_a1, R$sm_adj_a1)),
  cbind(signal = "HR", contrast = "power model -> derivative regression (doremi-style)", hl(R$hr_adj_a1, R$hr_doremi_a1)),
  cbind(signal = "SmO2", contrast = "power model -> derivative regression (doremi-style)", hl(R$sm_adj_a1, R$sm_doremi_a1)))
# 1 Hz vs RR summary: per test, median difference over windows and within-test Spearman correlation with RR alpha1 and with intensity
if (!is.null(RRW) && nrow(RRW)) {
  RS <- do.call(rbind, lapply(split(RRW, RRW$case), function(d) data.frame(case = d$case[1], n_win = nrow(d), corrected = d$corrected[1],
    diff_med = median(d$hz_a1 - d$rr_a1, na.rm = TRUE), rho_hz_rr = suppressWarnings(cor(d$hz_a1, d$rr_a1, method = "spearman", use = "complete.obs")),
    rho_rr_int = suppressWarnings(cor(d$rr_a1, d$pct_peak, method = "spearman", use = "complete.obs")),
    rho_hzrr_int = suppressWarnings(cor(d$hzrr_a1, d$pct_peak, method = "spearman", use = "complete.obs")),
    rho_hzrr_rr = suppressWarnings(cor(d$hzrr_a1, d$rr_a1, method = "spearman", use = "complete.obs")), diff_hzrr = median(d$hzrr_a1 - d$rr_a1, na.rm = TRUE),
    hzrr_hi = median(d$hzrr_a1[d$pct_peak > 80], na.rm = TRUE), hzrr_lo = median(d$hzrr_a1[d$pct_peak < 50], na.rm = TRUE), rho_hz_int = suppressWarnings(cor(d$hz_a1, d$pct_peak, method = "spearman", use = "complete.obs")),
    rho_res_int = suppressWarnings(cor(d$hz_res_a1, d$pct_peak, method = "spearman", use = "complete.obs")),
    rr_lo = median(d$rr_a1[d$pct_peak < 50], na.rm = TRUE), rr_hi = median(d$rr_a1[d$pct_peak > 80], na.rm = TRUE),
    hz_lo = median(d$hz_a1[d$pct_peak < 50], na.rm = TRUE), hz_hi = median(d$hz_a1[d$pct_peak > 80], na.rm = TRUE))))
  sp <- function(a, b) tryCatch(suppressWarnings(cor(a, b, method = "spearman", use = "complete.obs")), error = function(e) NA_real_)
  RS2 <- do.call(rbind, lapply(split(RRW, RRW$case), function(d) data.frame(case = d$case[1],
    rho_rrsec_int = sp(d$rr_a1_sec, d$pct_peak), rrsec_lo = median(d$rr_a1_sec[d$pct_peak < 50], na.rm = TRUE), rrsec_hi = median(d$rr_a1_sec[d$pct_peak > 80], na.rm = TRUE),
    rho_sd_int = sp(d$hz_res_sd, d$pct_peak), sd_lo = median(d$hz_res_sd[d$pct_peak < 50], na.rm = TRUE), sd_hi = median(d$hz_res_sd[d$pct_peak > 80], na.rm = TRUE),
    rho_smsd_int = sp(d$sm_res_sd, d$pct_peak), smsd_lo = median(d$sm_res_sd[d$pct_peak < 50], na.rm = TRUE), smsd_hi = median(d$sm_res_sd[d$pct_peak > 80], na.rm = TRUE),
    rr_min = min(d$rr_a1, na.rm = TRUE), hz_min = min(d$hz_a1, na.rm = TRUE),
    rho_sma1_int = sp(d$sm_res_a1, d$pct_peak), sma1_lo = median(d$sm_res_a1[d$pct_peak < 50], na.rm = TRUE), sma1_hi = median(d$sm_res_a1[d$pct_peak > 80], na.rm = TRUE),
    has_smo2 = any(is.finite(d$sm_res_a1)))))
  RS <- merge(RS, RS2, by = "case")
  write.csv(RS, "results/studyR_rr_summary.csv", row.names = FALSE); print(RS, digits = 2)
  # Public aggregate for Figure 6: per test, median of each window measure in 10% bins of relative power
  ms <- c(rr_a1 = "rr_a1", hz_a1 = "hz_a1", res_a1 = "hz_res_a1", res_sd = "hz_res_sd", rr_a1_sec = "rr_a1_sec")
  RRW$bin <- pmin(95, 10 * floor(RRW$pct_peak / 10) + 5)
  B <- do.call(rbind, lapply(names(ms), function(k) { a <- aggregate(RRW[[ms[[k]]]], list(case = RRW$case, bin = RRW$bin), median, na.rm = TRUE); names(a)[3] <- "value"; a$measure <- k; a }))
  write.csv(B[is.finite(B$value), ], "results/studyR_film_bins.csv", row.names = FALSE) }
# Public aggregate of the quality control (no participant-level identifiers)
QCs <- QC; write.csv(data.frame(n_tests = nrow(QCs), n_smo2_no_sensor = sum(QCs$smo2_status == "no sensor"), n_smo2_low_amplitude = sum(grepl("amplitude", QCs$smo2_status)),
  ramp_s_min = min(QCs$ramp_s), ramp_s_max = max(QCs$ramp_s),
  n_end_early = sum(sapply(fs, function(f) { d <- read.csv(f); max(which(is.finite(d$hr_bpm))) < nrow(d) })),
  end_gap_s_min = min(sapply(fs, function(f) { d <- read.csv(f); g <- nrow(d) - max(which(is.finite(d$hr_bpm))); if (g > 0) g else NA }), na.rm = TRUE),
  end_gap_s_max = max(sapply(fs, function(f) { d <- read.csv(f); nrow(d) - max(which(is.finite(d$hr_bpm))) })), alignment = "per-participant offset between the gas-analyser/NIRS clock and the ergometer clock; precision not measured"),
  "results/studyR_meta.csv", row.names = FALSE)
write.csv(C, "results/studyR_contrasts.csv", row.names = FALSE)
print(R[, c("case", "n_bouts", "peak_power", "hr_r2", "hr_tau_up", "hr_tau_down", "hr_delay", "sm_r2", "sm_tau_up", "sm_tau_down", "sm_delay", "rec_hr_tau", "rec_smo2_tau", "hr70_frac", "smo2_70_frac")], digits = 3)
print(R[, c("case", "hr_raw_a1", "hr_sp_a1", "hr_shift_a1", "hr_adj_a1", "hr_delay_a1", "sm_raw_a1", "sm_sp_a1", "sm_shift_a1", "sm_adj_a1", "raw32", "res32")], digits = 3)
print(C, digits = 3)
