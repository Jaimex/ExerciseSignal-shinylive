# =============================================================================
# ExerciseSignal - signal module (v6.1.0)
# Session-level analysis of heart rate (HR), muscle oxygen saturation (SmO2), power and a
# session rating of perceived exertion (sRPE): automatic work/recovery segmentation, the
# traditional (mean-based) view, and the signal view (response kinetics, load-response
# coupling, drift, residual correlation structure and complexity).
# Requires R/es_core.R (sampen, pe, dfa, iaaft, mc_p, finite, %||%).
#
# Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir,
# monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso
# NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado
# pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à
# Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte
# 2021-2027 [NORTE2030]
# =============================================================================

ES_SIGNAL_VERSION <- "1.0.0"   # release 1.0.0 (submission); development builds 2.0-8.2 are listed in CHANGES.md

# Interpretation thresholds (exploratory; calibrated on simulated reference sessions, Study B)
ES_SIG_RULES <- list(
  kin_change_pct = 20,     # bout-to-bout change in a time constant worth reporting
  decouple_pct   = 5,      # change in HR (or SmO2) per watt, second vs first half
  resid_hr_sd    = 3,      # bpm, HR not explained by load worth reporting
  pacing_cv      = 6,      # %, within-bout power CV indicating irregular pacing
  pacing_dfa     = 0.85,   # within-bout power DFA alpha indicating persistent surges
  min_bout_kin   = 20,     # s, shortest bout for a kinetic fit
  min_bout_cx    = 60,     # s, shortest work bout for within-work pacing structure
  min_n_cx       = 200,    # samples, shortest series for DFA / SampEn
  skip_start     = 180,    # s at the start excluded from model fitting and residual measures (unknown initial state)
  model_delays   = 0,      # s; delay of the HR power model. 0 by default: HR showed no delay in 17 of 18 real tests (Study R)
  model_delays_smo2 = seq(0, 20, 2), # s; delay of the SmO2 power model, estimated by default (v6.6): SmO2 lagged power by ~7 s (Study R)
  nsurr          = 39      # IAAFT surrogates for the nonlinearity test
)

# ---------------------------------------------------------------------------
# 1. Simulation of interval sessions (didactic cases and verification)
# ---------------------------------------------------------------------------
.ar1 <- function(n, phi, sd) {
  if (sd <= 0) return(numeric(n))
  as.numeric(stats::filter(rnorm(n, 0, sd * sqrt(1 - phi^2)), phi, method = "recursive"))
}
.first_order <- function(target, x0, tau_up, tau_down, dt = 1) {
  n <- length(target); x <- numeric(n); x[1] <- x0
  tu <- rep_len(tau_up, n); td <- rep_len(tau_down, n)
  for (i in 2:n) {
    tau <- if (target[i] > x[i - 1]) tu[i] else td[i]
    x[i] <- x[i - 1] + (target[i] - x[i - 1]) * (1 - exp(-dt / tau))
  }
  x
}

ES_SIM_BASE <- list(warm_s = 300, n_bouts = 6, work_s = 120, rec_s = 120, cool_s = 300,
  p_warm = 100, p_work = 250, p_rec = 60, p_cool = 60, pow_sd = 6, pow_H = 0.5,
  hr_rest = 62, G = 0.42, tau_on = 30, tau_off = 50, drift_g = 0, slow_off = 0,
  hr_sd = 1.2, hr_phi = 0.5, hr_H = 0, extra_sd = 0, nl_sd = 0,
  s_base = 72, Gs = -0.12, tau_des = 12, tau_reox = 25, slow_reox = 0, s_sd = 1.0, s_phi = 0.6,
  srpe = 6)

sim_session <- function(par = list(), seed = 1) {
  p <- modifyList(ES_SIM_BASE, par); set.seed(seed)
  nb <- p$n_bouts
  seg <- c(rep("pre", p$warm_s), unlist(lapply(seq_len(nb), function(k)
    c(rep("work", p$work_s), rep(if (k < nb) "recovery" else "post", if (k < nb) p$rec_s else p$cool_s)))))
  bout <- c(rep(0L, p$warm_s), unlist(lapply(seq_len(nb), function(k)
    rep(k, p$work_s + if (k < nb) p$rec_s else p$cool_s))))
  n <- length(seg); t <- seq_len(n) - 1
  base_p <- ifelse(seg == "pre", p$p_warm, ifelse(seg == "work", p$p_work, ifelse(seg == "post", p$p_cool, p$p_rec)))
  pac <- fgn_sim(n, p$pow_H); pac <- (pac - mean(pac)) / sd(pac) * p$pow_sd
  pw <- base_p + ifelse(seg == "work", pac, 0) + rnorm(n, 0, 3)
  # within-work pacing keeps the bout mean at p_work
  for (k in seq_len(nb)) { i <- which(seg == "work" & bout == k); pw[i] <- pw[i] - mean(pw[i]) + p$p_work }
  pw <- pmax(0, as.numeric(stats::filter(pw, rep(1 / 3, 3), sides = 2))); pw[!is.finite(pw)] <- base_p[!is.finite(pw)]
  # drift parameters scale with the fraction of accumulated work time (0 at the start, 1 at the end)
  wt <- cumsum(seg == "work"); frac <- wt / max(wt)
  Gk <- p$G * (1 + p$drift_g * frac)
  hr_t <- p$hr_rest + Gk * pw
  hr <- .first_order(hr_t, p$hr_rest + p$G * p$p_warm * 0.6, p$tau_on, p$tau_off * (1 + p$slow_off * frac))
  extra <- if (p$extra_sd > 0) { w <- cumsum(.ar1(n, 0.95, 1)); (w - mean(w)) / sd(w) * p$extra_sd } else 0
  # optional dynamically nonlinear component (self-exciting threshold AR), used to test the surrogate test's power
  nl <- if (p$nl_sd > 0) { e <- numeric(n); z <- rnorm(n)
    for (i in 2:n) e[i] <- if (e[i - 1] < 0) 0.9 * e[i - 1] + z[i] else -0.5 * e[i - 1] + z[i]
    (e - mean(e)) / sd(e) * p$nl_sd } else 0
  # HR fluctuations: AR(1) by default; fractional Gaussian noise with Hurst exponent hr_H when hr_H > 0
  fl <- if (p$hr_H > 0) { g <- fgn_sim(n, p$hr_H); (g - mean(g)) / sd(g) * p$hr_sd } else .ar1(n, p$hr_phi, p$hr_sd)
  hr <- hr + extra + nl + fl
  s_t <- p$s_base + p$Gs * pw
  sm <- .first_order(s_t, p$s_base + p$Gs * p$p_warm, p$tau_reox * (1 + p$slow_reox * frac), p$tau_des)
  sm <- pmin(100, pmax(0, sm + .ar1(n, p$s_phi, p$s_sd)))
  df <- data.frame(time_s = t, power_w = round(pw, 1), hr_bpm = round(hr, 1), smo2_pct = round(sm, 1),
                   srpe = c(p$srpe, rep(NA, n - 1)))
  attr(df, "truth") <- data.frame(segment = seg, bout = bout)
  attr(df, "par") <- p
  df
}

# Shift HR and SmO2 so that their session means equal those of a reference session
# (used to build didactic pairs whose traditional summaries are identical by construction).
match_means <- function(df, ref) {
  df$hr_bpm <- round(df$hr_bpm - mean(df$hr_bpm) + mean(ref$hr_bpm), 1)
  df$smo2_pct <- round(df$smo2_pct - mean(df$smo2_pct) + mean(ref$smo2_pct), 1)
  df
}

# ---------------------------------------------------------------------------
# 2. Reading and automatic segmentation
# ---------------------------------------------------------------------------
# The external load is the known input. Two kinds are supported: mechanical power (W) and accelerometer PlayerLoad
# (supplied per second, analysed as a rate in AU/min). The load is stored in the column power_w whatever its kind;
# attr(, "load") says which, with the units used in every label and the segmentation settings.
LOAD_TYPES <- list(
  power = list(type = "power", name = "Power", noun = "power", unit = "W", word = "watt", per = "per watt", per_unit = "bpm/W", per_unit_smo2 = "%/W",
               seg = list(k = 5, min_work = 10, min_rec = 10, contrast_abs = 20, smooth = "median", second_level = TRUE)),
  playerload = list(type = "playerload", name = "PlayerLoad", noun = "PlayerLoad", unit = "AU/min", word = "unit of PlayerLoad", per = "per AU/min", per_unit = "bpm per AU/min", per_unit_smo2 = "% per AU/min",
               seg = list(k = 31, min_work = 60, min_rec = 45, contrast_abs = 3, smooth = "mean", second_level = FALSE)))
load_info <- function(df) attr(df, "load") %||% LOAD_TYPES$power
# Load of a data frame (attribute) or of an analysis (a$load), with a ready axis label
load_lab <- function(x) { ld <- if (is.data.frame(x)) load_info(x) else (x$load %||% LOAD_TYPES$power); ld$lab <- sprintf("%s (%s)", ld$name, ld$unit); ld }
# Accepts columns time (s), hr, smo2, power, srpe under common aliases; regularises to 1 Hz. An optional rr_ms column
# (beat-to-beat intervals, one row per beat at the time of the beat; other columns may be empty on those rows) is kept
# beat by beat as attr(, "rr") and never interpolated.
read_session <- function(df) {
  nm <- tolower(gsub("[^a-z0-9]", "", tolower(names(df))))
  pick <- function(al) { i <- match(al, nm); i <- i[!is.na(i)]; if (length(i)) names(df)[i[1]] else NA_character_ }
  cols <- c(time = pick(c("times", "time", "t", "seconds", "sec", "elapsedtime")),
            hr = pick(c("hrbpm", "hr", "heartrate", "bpm")),
            smo2 = pick(c("smo2pct", "smo2", "smo2percent", "mo2", "tsi")),
            power = pick(c("powerw", "power", "watts", "pwr")),
            playerload = pick(c("playerload", "playerloadau", "pl", "plau", "playerloadpersecond")),
            srpe = pick(c("srpe", "rpe", "sessionrpe", "cr10")),
            rr = pick(c("rrms", "rr", "rri", "ibi", "rrinterval")))
  if (is.na(cols["time"])) stop("No time column found (expected time_s or time).")
  if (is.na(cols["power"]) && is.na(cols["playerload"])) stop("No external-load column found: power (W) or PlayerLoad is needed to find work and recovery bouts.")
  t <- as.numeric(df[[cols["time"]]]); o <- order(t); t <- t[o]
  grid <- seq(ceiling(min(t, na.rm = TRUE)), floor(max(t, na.rm = TRUE)), by = 1)
  ip <- function(v) { v <- as.numeric(v)[o]; ok <- is.finite(v) & is.finite(t)
    if (sum(ok) < 10) return(rep(NA_real_, length(grid)))
    out <- approx(t[ok], v[ok], grid, rule = 1)$y            # no extrapolation before the first or after the last valid sample
    # no interpolation across gaps longer than 3 s
    gap <- diff(t[ok]); big <- which(gap > 3)
    for (b in big) out[grid > t[ok][b] & grid < t[ok][b + 1]] <- NA
    out }
  ld <- if (!is.na(cols["power"])) LOAD_TYPES$power else LOAD_TYPES$playerload
  lv <- if (!is.na(cols["power"])) df[[cols["power"]]] else {
    v <- as.numeric(df[[cols["playerload"]]])                       # PlayerLoad per second, or cumulative PlayerLoad
    vv <- v[o]; f <- is.finite(vv)
    # cumulative export: never decreasing and above any plausible per-second value (PlayerLoad per second stays well below 20 AU)
    if (sum(f) > 60 && all(diff(vv[f]) >= -1e-9) && max(vv[f]) > 20) { d <- c(0, diff(vv)); d[!f] <- NA; vv <- d; v[o] <- vv }
    60 * v }                                                          # AU per second -> AU/min
  out <- data.frame(time_s = grid - grid[1], power_w = ip(lv),
                    hr_bpm = if (!is.na(cols["hr"])) ip(df[[cols["hr"]]]) else NA_real_,
                    smo2_pct = if (!is.na(cols["smo2"])) ip(df[[cols["smo2"]]]) else NA_real_)
  sr <- if (!is.na(cols["srpe"])) finite(as.numeric(df[[cols["srpe"]]])) else numeric(0)
  out$srpe <- c(if (length(sr)) sr[1] else NA_real_, rep(NA_real_, nrow(out) - 1))
  attr(out, "columns") <- cols; attr(out, "load") <- ld
  if (!is.na(cols["rr"])) { rv <- as.numeric(df[[cols["rr"]]])[o]; ok <- is.finite(rv) & is.finite(t)
    if (sum(ok) >= 60) attr(out, "rr") <- clean_rr(data.frame(time_s = t[ok] - grid[1], rr_ms = rv[ok])) }
  out
}

# Beat-to-beat intervals: outside 250-2000 ms or more than 20% from the running median of 11 beats are replaced by that
# median (the share replaced is kept as attr(, "corrected")).
clean_rr <- function(rr) {
  rr <- rr[is.finite(rr$rr_ms) & rr$rr_ms > 250 & rr$rr_ms < 2000, ]; if (nrow(rr) < 11) return(NULL)
  med <- stats::runmed(rr$rr_ms, 11, endrule = "median"); bad <- abs(rr$rr_ms - med) > 0.2 * med
  rr$rr_ms[bad] <- med[bad]; attr(rr, "corrected") <- mean(bad); rr
}

# Work/recovery bouts from power: running median, two-cluster (isodata) threshold, run cleaning.
segment_session <- function(t, power, min_work = 10, min_rec = 10, k = 5, contrast_abs = 20, smooth = "median", unit = "W", second_level = TRUE) {
  n <- length(power); p <- power
  # gaps (empty seconds) are bridged by linear interpolation of power for segmentation only
  if (any(!is.finite(p))) { i <- seq_len(n); p <- approx(i[is.finite(p)], p[is.finite(p)], i, rule = 2)$y }
  # power: running median (removes pedal-stroke spikes); PlayerLoad: centred running mean, because accelerometer load
  # arrives in short bursts and its accumulated amount, not its typical second, is what drives the response
  ps <- if (smooth == "mean") { f <- as.numeric(stats::filter(p, rep(1 / k, k), sides = 2)); f[!is.finite(f)] <- p[!is.finite(f)]; f }
        else as.numeric(runmed(p, k, endrule = "median"))
  iso <- function(v) { thr <- mean(v); for (it in 1:50) { a <- mean(v[v > thr]); b <- mean(v[v <= thr]); nt <- (a + b) / 2
    if (!is.finite(nt) || abs(nt - thr) < 0.1) break; thr <- nt }; thr }
  has_contrast <- function(v, thr) { h <- mean(v[v > thr]); l <- mean(v[v <= thr]); is.finite(h) && is.finite(l) && (h - l) >= max(contrast_abs, 0.2 * h) }
  n_runs <- function(h) sum(rle(h)$values)
  thr <- iso(ps); contrast <- has_contrast(ps, thr)
  # Second level: when warm-up/cool-down sit below active recovery, the first split can separate
  # warm-up from everything else. If the upper group itself splits into work and recovery that
  # alternate (at least 3 upper runs), the upper threshold is used.
  # (power only: in team-sport drills the warm-up sits between recovery and play, and the second split would cut play)
  if (contrast && second_level) { up <- ps[ps > thr]; thr2 <- iso(up)
    if (has_contrast(up, thr2) && n_runs(ps > thr2) >= 3 && n_runs(ps > thr2) > n_runs(ps > thr)) thr <- thr2 }
  if (!contrast) return(list(seg = data.frame(segment = rep("work", n), bout = rep(1L, n)),
                             threshold = thr, note = "No clear contrast between work and recovery load: treated as one bout."))
  hi <- ps > thr
  clean <- function(h, val, minlen) { r <- rle(h); e <- cumsum(r$lengths); s <- e - r$lengths + 1
    for (j in seq_along(r$values)) if (r$values[j] == val && r$lengths[j] < minlen && j > 1 && j < length(r$values)) h[s[j]:e[j]] <- !val
    h }
  hi <- clean(hi, FALSE, min_rec); hi <- clean(hi, TRUE, min_work)
  r <- rle(hi); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  segment <- character(n); bout <- integer(n); k_b <- 0L
  first_w <- which(r$values)[1]; last_w <- tail(which(r$values), 1)
  if (is.na(first_w)) return(list(seg = data.frame(segment = rep("work", n), bout = rep(1L, n)), threshold = thr,
                                  note = "No work bout detected."))
  for (j in seq_along(r$values)) {
    idx <- s[j]:e[j]
    if (r$values[j]) { k_b <- k_b + 1L; segment[idx] <- "work"; bout[idx] <- k_b }
    else if (j < first_w) { segment[idx] <- "pre"; bout[idx] <- 0L }
    else if (j > last_w) { segment[idx] <- "post"; bout[idx] <- k_b }
    else { segment[idx] <- "recovery"; bout[idx] <- k_b }
  }
  list(seg = data.frame(segment = segment, bout = bout), threshold = thr,
       note = sprintf("%d work bout(s) detected (threshold %.0f %s).", k_b, thr, unit))
}

# ---------------------------------------------------------------------------
# 3. Traditional (mean-based) view
# ---------------------------------------------------------------------------
traditional_view <- function(df, seg) {
  s <- seg$segment; b <- seg$bout; dur <- nrow(df) / 60; dp <- if (load_info(df)$type == "power") 0 else 1
  srpe <- finite(df$srpe); srpe <- if (length(srpe)) srpe[1] else NA_real_
  w <- s == "work" & is.finite(df$power_w)   # seconds inside recording gaps are not counted as work
  mn <- function(x, i = TRUE) { x <- x[i]; if (all(!is.finite(x))) NA_real_ else mean(x, na.rm = TRUE) }
  sdv <- function(x, i = TRUE) { x <- x[i]; if (sum(is.finite(x)) < 3) NA_real_ else sd(x, na.rm = TRUE) }
  session <- data.frame(
    duration_min = round(dur, 1), n_bouts = max(b), work_min = round(sum(w) / 60, 1),
    mean_power = round(mn(df$power_w), dp), mean_power_work = round(mn(df$power_w, w), dp),
    mean_hr = round(mn(df$hr_bpm), 1), peak_hr = round(suppressWarnings(max(df$hr_bpm, na.rm = TRUE)), 0),
    mean_hr_work = round(mn(df$hr_bpm, w), 1),
    mean_smo2 = round(mn(df$smo2_pct), 1), min_smo2 = round(suppressWarnings(min(df$smo2_pct, na.rm = TRUE)), 1),
    mean_smo2_work = round(mn(df$smo2_pct, w), 1),
    sd_power_work = round(sdv(df$power_w, w), dp), sd_hr = round(sdv(df$hr_bpm), 1), sd_hr_work = round(sdv(df$hr_bpm, w), 1),
    sd_smo2 = round(sdv(df$smo2_pct), 1), sd_smo2_work = round(sdv(df$smo2_pct, w), 1),
    srpe = srpe, srpe_load = if (is.finite(srpe)) round(srpe * dur, 0) else NA_real_)
  bouts <- do.call(rbind, lapply(seq_len(max(b)), function(k) {
    iw <- which(s == "work" & b == k & is.finite(df$power_w)); ir <- which(s %in% c("recovery", "post") & b == k & is.finite(df$power_w))
    data.frame(bout = k, work_s = length(iw), rec_s = length(ir), mean_power = round(mn(df$power_w, iw), dp),
               sd_power = round(sdv(df$power_w, iw), dp), mean_hr = round(mn(df$hr_bpm, iw), 1), sd_hr = round(sdv(df$hr_bpm, iw), 1), peak_hr = round(suppressWarnings(max(df$hr_bpm[iw], na.rm = TRUE)), 0),
               mean_smo2 = round(mn(df$smo2_pct, iw), 1), sd_smo2 = round(sdv(df$smo2_pct, iw), 1), min_smo2 = round(suppressWarnings(min(df$smo2_pct[iw], na.rm = TRUE)), 1),
               hr_end_rec = if (length(ir) >= 5) round(mean(df$hr_bpm[tail(ir, 5)], na.rm = TRUE), 1) else NA_real_,
               smo2_end_rec = if (length(ir) >= 5) round(mean(df$smo2_pct[tail(ir, 5)], na.rm = TRUE), 1) else NA_real_)
  }))
  list(session = session, bouts = bouts)
}

# ---------------------------------------------------------------------------
# 4. Signal view
# ---------------------------------------------------------------------------
# Mono-exponential fit x = a + b * exp(-t / tau) by grid search over tau with linear least
# squares for a and b; 95% profile interval for tau. Identified when the interval is closed
# inside the grid and its upper limit is below 3 x tau.
fit_exp <- function(t, x, grid = exp(seq(log(2), log(400), length.out = 80))) {
  ok <- is.finite(t) & is.finite(x); t <- t[ok] - t[ok][1]; x <- x[ok]; n <- length(x)
  na <- list(tau = NA_real_, lo = NA_real_, hi = NA_real_, amp = NA_real_, ok = FALSE)
  if (n < ES_SIG_RULES$min_bout_kin) return(na)
  rss <- sapply(grid, function(tau) { X <- cbind(1, exp(-t / tau)); f <- lm.fit(X, x); sum(f$residuals^2) })
  j <- which.min(rss); tau <- grid[j]; X <- cbind(1, exp(-t / tau)); cf <- lm.fit(X, x)$coefficients
  lim <- rss[j] * (1 + qf(0.95, 1, n - 3) / (n - 3)); inside <- which(rss <= lim)
  lo <- grid[min(inside)]; hi <- grid[max(inside)]
  ident <- j > 1 && j < length(grid) && min(inside) > 1 && max(inside) < length(grid) && hi < 3 * tau
  list(tau = tau, lo = lo, hi = hi, amp = unname(cf[2]), ok = ident)
}

bout_kinetics <- function(df, seg) {
  s <- seg$segment; b <- seg$bout; nb <- max(b)
  fk <- function(i, v) { if (length(i) < ES_SIG_RULES$min_bout_kin || all(!is.finite(df[[v]][i]))) return(NA_real_)
    f <- fit_exp(df$time_s[i], df[[v]][i]); if (isTRUE(f$ok)) round(f$tau, 1) else NA_real_ }
  do.call(rbind, lapply(seq_len(nb), function(k) {
    iw <- which(s == "work" & b == k); ir <- which(s %in% c("recovery", "post") & b == k)
    hr0 <- if (length(ir)) df$hr_bpm[ir[1]] else NA_real_
    data.frame(bout = k, hr_tau_on = fk(iw, "hr_bpm"), hr_tau_off = fk(ir, "hr_bpm"),
               smo2_tau_des = fk(iw, "smo2_pct"), smo2_tau_reox = fk(ir, "smo2_pct"),
               hrr30 = if (length(ir) >= 31) round(hr0 - df$hr_bpm[ir[31]], 1) else NA_real_)
  }))
}

# Change across bouts (linear fit on bout number): % change from first to last fitted value.
bout_trend <- function(bout, v) {
  ok <- is.finite(v); if (sum(ok) < 3) return(c(change_pct = NA, lo = NA, hi = NA, n = sum(ok)))
  f <- lm(v[ok] ~ bout[ok]); b1 <- coef(f)[2]; ci <- suppressWarnings(confint(f)[2, ])
  f1 <- coef(f)[1] + b1 * min(bout[ok]); span <- diff(range(bout[ok]))
  c(change_pct = unname(100 * b1 * span / f1), lo = unname(100 * ci[1] * span / f1),
    hi = unname(100 * ci[2] * span / f1), n = sum(ok))
}

# First-order load-response model x = b0 + G * y(power), where y is power passed through a
# first-order filter with one time constant while the response rises (tau_up) and another while
# it falls (tau_down); both are estimated (Nelder-Mead on log scale, b0 and G by least squares).
# For SmO2 (negative gain) tau_up is the desaturation and tau_down the reoxygenation constant.
# Decoupling: separate G for the first and second halves of the accumulated work time (common
# intercept), reported as the % change of G.
.filt2 <- function(p, tu, td) .first_order(p, p[1], tu, td)
# Optional pure delay (v6.4): with delays = c(0, 2, ..., 20) the model is fitted to power delayed by
# each d seconds and the d with the smallest residual sum of squares is kept. The default (0) is
# the model used throughout the paper; Study M shows the delay matters when HR lags power.
load_model <- function(df, sig, seg, delays = ES_SIG_RULES$model_delays %||% 0) {
  if (length(delays) > 1) {
    fits <- lapply(delays, function(d) load_model(df, sig, seg, delays = d))
    ok_f <- !vapply(fits, is.null, logical(1)); if (!any(ok_f)) return(NULL)
    rs <- vapply(fits[ok_f], function(f) sum(f$residual[f$used]^2), numeric(1))
    return(fits[ok_f][[which.min(rs)]])
  }
  x <- df[[sig]]; p <- df$power_w
  if (sum(is.finite(x)) < 120 || sum(is.finite(p)) < 120) return(NULL)
  # power across recording gaps is interpolated so that the filtered load stays continuous; HR/SmO2
  # samples inside gaps are missing and do not enter the fit
  if (any(!is.finite(p))) { i <- seq_along(p); p <- approx(i[is.finite(p)], p[is.finite(p)], i, rule = 2)$y }
  d <- as.integer(delays[1]); if (d > 0) p <- c(rep(p[1], d), p[seq_len(length(p) - d)])
  ok <- is.finite(x)
  # the first minutes depend on the unknown initial state of the response; excluded when the session is long enough
  use <- ok & (df$time_s >= ES_SIG_RULES$skip_start | nrow(df) < 3 * ES_SIG_RULES$skip_start); ok <- use
  rss <- function(lt) { y <- .filt2(p, exp(lt[1]), exp(lt[2])); f <- lm.fit(cbind(1, y[ok]), x[ok]); sum(f$residuals^2) }
  st <- lapply(list(log(c(20, 20)), log(c(30, 60)), log(c(10, 30))), function(s0)
    optim(s0, rss, method = "Nelder-Mead", control = list(maxit = 120, reltol = 1e-6)))
  o <- st[[which.min(sapply(st, `[[`, "value"))]]
  tau <- pmin(pmax(exp(o$par), 1), 600); y <- .filt2(p, tau[1], tau[2])
  b <- lm.fit(cbind(1, y[ok]), x[ok])$coefficients
  fitted <- b[1] + b[2] * y; res <- x - fitted
  r2 <- 1 - sum(res[ok]^2) / sum((x[ok] - mean(x[ok]))^2)
  wt <- cumsum(seg$segment == "work"); half <- wt <= max(wt) / 2
  X2 <- cbind(1, y * half, y * !half); g <- lm.fit(X2[ok, ], x[ok])$coefficients[2:3]
  list(sig = sig, tau_up = tau[1], tau_down = tau[2], intercept = unname(b[1]), G = unname(b[2]), r2 = r2,
       resid_sd = sd(res[ok]), G1 = unname(g[1]), G2 = unname(g[2]), decouple_pct = unname(100 * (g[2] / g[1] - 1)),
       fitted = fitted, residual = res, used = ok, delay = d)
}

# Correlation structure and complexity of a series, with an IAAFT test of nonlinear structure
residual_structure <- function(x, nsurr = ES_SIG_RULES$nsurr, seed = 1, test = TRUE, sample_index = NULL) {
  raw <- as.numeric(x); sample_index <- sample_index %||% seq_along(raw)
  keep <- is.finite(raw); x <- raw[keep]; sample_index <- sample_index[keep]
  n <- length(x); contiguous <- n < 2 || all(diff(sample_index) == 1)
  out <- data.frame(n = n, sd = if (n > 2) sd(x) else NA, DFA = NA_real_, SampEn = NA_real_, PE = NA_real_,
                    p_SampEn = NA_real_, p_PE = NA_real_, contiguous = contiguous)
  if (n < ES_SIG_RULES$min_n_cx || !contiguous) return(out)
  out$DFA <- as.numeric(dfa(x)); out$SampEn <- as.numeric(sampen(x)); out$PE <- as.numeric(pe(x))
  if (test && nsurr > 0) { set.seed(seed); S <- replicate(nsurr, iaaft(x), simplify = FALSE)
    out$p_SampEn <- mc_p(out$SampEn, sapply(S, function(s) as.numeric(sampen(s))))
    out$p_PE <- mc_p(out$PE, sapply(S, function(s) as.numeric(pe(s)))) }
  out
}

# Within-work pacing: per-bout CV and correlation structure of linearly detrended work power
pacing_structure <- function(df, seg) {
  s <- seg$segment; b <- seg$bout; ks <- unique(b[s == "work"])
  lens <- sapply(ks, function(k) sum(s == "work" & b == k))
  cvs <- sapply(ks, function(k) { v <- df$power_w[s == "work" & b == k]; 100 * sd(v) / mean(v) })
  res <- unlist(lapply(ks, function(k) { i <- which(s == "work" & b == k); v <- df$power_w[i]
    if (length(i) < 3) return(NULL); residuals(lm(v ~ seq_along(v))) }))
  # scales kept within one bout (smax = half the median bout length), so bout joins do not drive alpha
  dfa_p <- if (median(lens) >= ES_SIG_RULES$min_bout_cx && length(res) >= ES_SIG_RULES$min_n_cx)
    as.numeric(dfa(res, smin = 6, smax = floor(median(lens) / 2), k = 8)) else NA_real_
  list(cv_within = mean(cvs, na.rm = TRUE), dfa_power = dfa_p, median_bout_s = median(lens))
}

# Shared non-load fluctuations of HR and SmO2: cross-correlation of the model residuals
residual_coupling <- function(eh, es, max_lag = 30) {
  ok <- is.finite(eh) & is.finite(es); if (sum(ok) < 200) return(c(r = NA, lag = NA))
  cc <- ccf(eh[ok], es[ok], lag.max = max_lag, plot = FALSE); j <- which.max(abs(cc$acf))
  c(r = cc$acf[j], lag = cc$lag[j])
}

# ---------------------------------------------------------------------------
# 5. Full analysis and interpretation
# ---------------------------------------------------------------------------
analyse_session <- function(df, nsurr = ES_SIG_RULES$nsurr, seed = 1, test = TRUE) {
  ld <- load_info(df); R <- ld$seg
  sg <- segment_session(df$time_s, df$power_w, min_work = R$min_work, min_rec = R$min_rec, k = R$k, contrast_abs = R$contrast_abs, smooth = R$smooth %||% "median", unit = ld$unit, second_level = R$second_level %||% TRUE); seg <- sg$seg
  trad <- traditional_view(df, seg); kin <- bout_kinetics(df, seg)
  has <- function(v) sum(is.finite(df[[v]])) >= 120
  mh <- if (has("hr_bpm")) load_model(df, "hr_bpm", seg) else NULL
  ms <- if (has("smo2_pct")) load_model(df, "smo2_pct", seg, delays = ES_SIG_RULES$model_delays_smo2 %||% 0) else NULL
  rh <- if (!is.null(mh)) residual_structure(mh$residual[mh$used], nsurr, seed, test, which(mh$used)) else NULL
  rs <- if (!is.null(ms)) residual_structure(ms$residual[ms$used], nsurr, seed + 1, test, which(ms$used)) else NULL
  tr <- do.call(rbind, lapply(c("hr_tau_on", "hr_tau_off", "smo2_tau_des", "smo2_tau_reox", "hrr30"), function(v)
    data.frame(feature = v, t(bout_trend(kin$bout, kin[[v]])))))
  out <- list(load = ld, seg = seg, seg_note = sg$note, threshold = sg$threshold, traditional = trad, kinetics = kin, trends = tr,
              model_hr = mh, model_smo2 = ms, resid_hr = rh, resid_smo2 = rs, pacing = pacing_structure(df, seg),
              coupling = if (!is.null(mh) && !is.null(ms)) residual_coupling(ifelse(mh$used, mh$residual, NA), ifelse(ms$used, ms$residual, NA)) else c(r = NA, lag = NA))
  out$summary <- signal_summary(out); out$interpretation <- interpret_session(out)
  out
}

# One-row summary of the signal view (used by Compare, export and the verification studies)
signal_summary <- function(a) {
  g <- function(m, f) if (is.null(m)) NA_real_ else m[[f]]
  tv <- function(f) { v <- a$trends[a$trends$feature == f, "change_pct"]; if (length(v)) v else NA_real_ }
  data.frame(hr_G = g(a$model_hr, "G"), hr_tau_up = g(a$model_hr, "tau_up"), hr_tau_down = g(a$model_hr, "tau_down"),
             hr_r2 = g(a$model_hr, "r2"), hr_resid_sd = g(a$model_hr, "resid_sd"),
             hr_decouple_pct = g(a$model_hr, "decouple_pct"),
             smo2_G = g(a$model_smo2, "G"), smo2_tau_des = g(a$model_smo2, "tau_up"), smo2_tau_reox = g(a$model_smo2, "tau_down"),
             smo2_r2 = g(a$model_smo2, "r2"),
             smo2_decouple_pct = g(a$model_smo2, "decouple_pct"),
             hr_tau_off_change = tv("hr_tau_off"), smo2_tau_reox_change = tv("smo2_tau_reox"), hrr30_change = tv("hrr30"),
             hr_resid_dfa = g(a$resid_hr, "DFA"), hr_resid_sampen = g(a$resid_hr, "SampEn"),
             smo2_resid_dfa = g(a$resid_smo2, "DFA"),
             power_cv_within = a$pacing$cv_within, power_dfa = a$pacing$dfa_power,
             resid_coupling_r = unname(a$coupling["r"]))
}

interpret_session <- function(a, rules = ES_SIG_RULES) {
  T <- a$traditional$session; tb <- a$traditional$bouts; S <- a$summary; add <- character(0)
  f1 <- function(x, d = 0) formatC(x, format = "f", digits = d)
  trad <- c(
    sprintf("%d work bout(s), %s min of work; mean power in work %s W.", T$n_bouts, f1(T$work_min, 1), f1(T$mean_power_work)),
    if (is.finite(T$mean_hr)) sprintf("Mean HR %s bpm (peak %s); mean HR in work %s bpm.", f1(T$mean_hr), f1(T$peak_hr), f1(T$mean_hr_work)),
    if (is.finite(T$mean_smo2)) sprintf("Mean SmO2 %s%% (minimum %s%%).", f1(T$mean_smo2), f1(T$min_smo2)),
    if (is.finite(T$srpe)) sprintf("sRPE %s (CR10); session load %s AU.", f1(T$srpe), f1(T$srpe_load)),
    if (nrow(tb) >= 2 && all(is.finite(tb$mean_hr))) sprintf("Bout mean HR ranged %s to %s bpm.", f1(min(tb$mean_hr)), f1(max(tb$mean_hr))))
  # dynamics across bouts
  kin_lab <- c(hr_tau_off = "HR recovery time constant", smo2_tau_reox = "SmO2 reoxygenation time constant", hr_tau_on = "HR on-kinetics time constant")
  for (f in names(kin_lab)) { r <- a$trends[a$trends$feature == f, ]
    if (nrow(r) && is.finite(r$change_pct) && abs(r$change_pct) >= rules$kin_change_pct && (r$lo > 0 || r$hi < 0))
      add <- c(add, sprintf("%s %s by %s%% from the first to the last bout (%d bouts fitted). Session averages do not show this.",
                            kin_lab[[f]], if (r$change_pct > 0) "lengthened" else "shortened", f1(abs(r$change_pct)), r$n)) }
  n_fit <- sum(is.finite(a$kinetics$hr_tau_off))
  if (max(a$kinetics$bout) >= 3 && n_fit < 3)
    add <- c(add, "Recovery bouts are too short or too noisy for kinetic fits in most bouts; bout-to-bout dynamics cannot be assessed.")
  if (is.finite(S$hr_decouple_pct) && abs(S$hr_decouple_pct) >= rules$decouple_pct)
    add <- c(add, sprintf("Each watt cost %s%% %s heart rate in the second half of the work than in the first (HR-power decoupling).",
                          f1(abs(S$hr_decouple_pct)), if (S$hr_decouple_pct > 0) "more" else "less"))
  if (is.finite(S$smo2_decouple_pct) && abs(S$smo2_decouple_pct) >= rules$decouple_pct)
    add <- c(add, sprintf("Desaturation per watt was %s%% %s in the second half (SmO2-power decoupling).",
                          f1(abs(S$smo2_decouple_pct)), if (S$smo2_decouple_pct > 0) "larger" else "smaller"))
  if (is.finite(S$hr_r2)) {
    add <- c(add, sprintf("Power explains %s%% of the HR variance: %s bpm per W, time constants %s s rising and %s s falling.",
                          f1(100 * S$hr_r2, 1), f1(S$hr_G, 2), f1(S$hr_tau_up), f1(S$hr_tau_down)))
    if (is.finite(S$hr_resid_sd) && S$hr_resid_sd > rules$resid_hr_sd)
      add <- c(add, sprintf("HR departs from what the load predicts by %s bpm (SD of the residual): part of the HR signal is not explained by a fixed response to the external load (for example changing kinetics, heat, posture or emotion).", f1(S$hr_resid_sd, 1))) }
  if (is.finite(S$hr_resid_dfa)) add <- c(add, sprintf("The HR component not explained by load has DFA alpha %s: %s.", f1(S$hr_resid_dfa, 2),
      if (S$hr_resid_dfa > 1.2) "it drifts slowly (non-stationary-like), not just noise" else if (S$hr_resid_dfa > 0.65) "persistent fluctuations" else "close to uncorrelated noise"))
  if (is.finite(S$power_dfa)) add <- c(add, sprintf("Within-bout power: CV %s%%, DFA alpha %s (%s).", f1(S$power_cv_within, 1), f1(S$power_dfa, 2),
      if (S$power_dfa > rules$pacing_dfa || S$power_cv_within > rules$pacing_cv) "surges and fades that persist: irregular pacing; bout mean power hides this" else "even pacing with small, short-lived fluctuations"))
  else if (is.finite(a$pacing$median_bout_s) && a$pacing$median_bout_s < rules$min_bout_cx)
    add <- c(add, sprintf("Work bouts last %s s: too short for pacing structure (needs %d s).", f1(a$pacing$median_bout_s), rules$min_bout_cx))
  if (is.finite(S$resid_coupling_r) && abs(S$resid_coupling_r) >= 0.3)
    add <- c(add, sprintf("HR and SmO2 share non-load fluctuations (residual cross-correlation %s at lag %s s).", f1(S$resid_coupling_r, 2), f1(a$coupling["lag"])))
  # sRPE contrast
  response_change <- any(grepl("lengthened|more heart rate|larger", add))
  if (is.finite(T$srpe)) add <- c(add,
    if (response_change && T$srpe >= 7) "sRPE is high and within-session response changes are also present; discuss whether the pattern matches the athlete's experience."
    else if (response_change && T$srpe <= 4) "Within-session response changes are present despite a low sRPE; review the athlete's context and measurement quality."
    else if (!response_change && T$srpe >= 7) "sRPE is high without a large change in the monitored signals during this session; discuss the difference with the athlete."
    else "sRPE is displayed alongside the monitored signal responses; discuss the athlete's experience in context.")
  list(traditional = trad, signal = add)
}

# ---------------------------------------------------------------------------
# 6. Didactic cases
# ---------------------------------------------------------------------------
ES_SIG_CASES <- list(
  list(id = "01", title = "Reference interval session",
       text = "6 x 2 min at 250 W with 2 min recovery. Stable responses: the comparison baseline for cases 02 to 04.",
       par = list(), seed = 101, match = FALSE),
  list(id = "02", title = "Same averages, progressive response change",
       text = "Same mean power, HR and SmO2 as case 01 (by construction). HR recovery and SmO2 reoxygenation time constants lengthen across bouts, and the estimated HR response per watt rises.",
       par = list(slow_off = 0.8, slow_reox = 1.0, drift_g = 0.10, srpe = 7), seed = 102, match = TRUE),
  list(id = "03", title = "Same averages, irregular pacing",
       text = "Same means as case 01, but power inside each bout surges and fades with persistent structure.",
       par = list(pow_sd = 25, pow_H = 0.9), seed = 103, match = TRUE),
  list(id = "04", title = "Same averages, HR drifting away from load",
       text = "Same means as case 01, but part of HR follows a slow component unrelated to power (for example heat).",
       par = list(extra_sd = 6, srpe = 5), seed = 104, match = TRUE),
  list(id = "05", title = "Short intervals (30/30)",
       text = "16 x 30 s at 330 W with 30 s recovery. Shows a limit: bouts are too short for pacing structure, and each kinetic fit rests on 30 s of data.",
       par = list(n_bouts = 16, work_s = 30, rec_s = 30, p_work = 330, p_rec = 80, srpe = 7), seed = 105, match = FALSE),
  list(id = "06", title = "Continuous ride",
       text = "30 min at 200 W after a warm-up: one bout. HR per watt rises across the ride (cardiac drift); decoupling is read across its two halves.",
       par = list(n_bouts = 1, work_s = 1800, p_work = 200, drift_g = 0.15, srpe = 5), seed = 106, match = FALSE)
)

case_data <- function(cs) {
  df <- sim_session(cs$par, cs$seed)
  if (isTRUE(cs$match)) df <- match_means(df, sim_session(ES_SIG_CASES[[1]]$par, ES_SIG_CASES[[1]]$seed))
  df
}


# ---------------------------------------------------------------------------
# 7. Heart-rate zones (% HRmax; Edwards-type five zones)
# ---------------------------------------------------------------------------
ES_HR_ZONES <- data.frame(zone = paste0("Z", 0:5), lo = c(-Inf, 50, 60, 70, 80, 90), hi = c(50, 60, 70, 80, 90, Inf),
                          label = c("<50%", "Z1 50-60%", "Z2 60-70%", "Z3 70-80%", "Z4 80-90%", "Z5 >90%"))
hr_zones <- function(df, seg, hrmax = NA) {
  src <- if (is.finite(hrmax) && hrmax > 0) "declared" else "observed peak"
  if (!is.finite(hrmax) || hrmax <= 0) hrmax <- suppressWarnings(max(df$hr_bpm, na.rm = TRUE))
  pc <- 100 * df$hr_bpm / hrmax
  tz <- function(i) sapply(seq_len(nrow(ES_HR_ZONES)), function(z) sum(pc[i] >= ES_HR_ZONES$lo[z] & pc[i] < ES_HR_ZONES$hi[z], na.rm = TRUE))
  all <- tz(rep(TRUE, nrow(df))); wk <- tz(seg$segment == "work")
  out <- data.frame(zone = ES_HR_ZONES$label, session_min = round(all / 60, 1), session_pct = round(100 * all / max(1, sum(is.finite(pc))), 1),
                    work_min = round(wk / 60, 1), work_pct = round(100 * wk / max(1, sum(seg$segment == "work" & is.finite(pc))), 1))
  attr(out, "hrmax") <- hrmax; attr(out, "source") <- src; out
}

# ---------------------------------------------------------------------------
# 8. Didactic athlete: ten simulated sessions of the same interval protocol over five weeks
#    (hypothetical scenario: six sessions of adaptation, then four of accumulating overload)
# ---------------------------------------------------------------------------
ES_ATHLETE <- list(name = "Athlete A (simulated)", hrmax = 192, start = as.Date("2026-09-07"))
athlete_sessions <- function() {
  lapply(1:10, function(k) {
    b <- k <= 6; u <- if (b) (k - 1) / 5 else (k - 7) / 3
    par <- if (b) list(G = 0.44 - 0.04 * u, tau_off = 56 - 10 * u, tau_reox = 28 - 4 * u, hr_H = 0.72, pow_sd = 6, pow_H = 0.5, srpe = 6)
           else list(G = 0.40, tau_off = 48 + 6 * u, slow_off = 0.2 + 0.6 * u, tau_reox = 25, slow_reox = 0.3 + 0.7 * u,
                     drift_g = 0.03 + 0.09 * u, hr_H = 0.80 + 0.15 * u, pow_sd = 8 + 10 * u, pow_H = 0.6 + 0.3 * u, srpe = 7 + round(u))
    list(date = ES_ATHLETE$start + c(0, 3, 7, 10, 14, 17, 21, 24, 28, 31)[k], par = par, seed = 900 + k,
         label = sprintf("%s session %02d", ES_ATHLETE$name, k))
  })
}
