# =============================================================================
# ExerciseSignal - film module (v6.7.0)
# What the load does not explain, read over time ("film"): size (SD) and temporal organisation (DFA alpha1,
# 4-16 s) of the load-adjusted residuals in rolling 120 s windows (30 s steps, as in the manuscript) and over the longest continuous stretch, and
# HR-SmO2 coupling (rho_DCCA) of the recorded signals and of the residuals. The app uses only these
# (full = FALSE). The research set (full = TRUE: DFA alpha2, multifractal width, sample and multiscale
# entropy, ordinal patterns, recurrence, IAAFT surrogates) is kept for the verification scripts that showed why
# it was not retained (imprecise or redundant at session length; see the manuscript, Section 2.3).
# Requires R/es_core.R (dfa, mfdfa, sampen, pe, mse, rqa, iaaft, fgn_sim, finite) and
# R/es_signal.R (analyse_session output).
# Version 6.8.0
#
# Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir,
# monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso
# NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado
# pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à
# Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte
# 2021-2027 [NORTE2030]
# =============================================================================

ES_CX_RULES <- list(bp_order = 4, bp_tau = 1, nsurr = 19, roll_win = 120, roll_step = 30,
                    dcca_scales = c(8, 12, 16, 24, 32, 48, 64, 96, 128), min_n = 300)

# ---------------------------------------------------------------------------
# Ordinal patterns: Bandt-Pompe distribution, normalised permutation entropy H and
# Jensen-Shannon statistical complexity C (Rosso et al. 2007)
# ---------------------------------------------------------------------------
bp_dist <- function(x, d = ES_CX_RULES$bp_order, tau = ES_CX_RULES$bp_tau) {
  x <- finite(x); n <- length(x) - (d - 1) * tau; if (n < 10 * factorial(d)) return(NULL)
  idx <- sapply(0:(d - 1), function(j) x[1:n + j * tau])
  idx <- idx + matrix(runif(length(idx), 0, 1e-10), nrow(idx))       # break ties at random
  pat <- apply(idx, 1, function(r) paste(order(r), collapse = ""))
  tb <- table(pat); p <- as.numeric(tb) / n
  c(p, rep(0, factorial(d) - length(p)))
}
.shannon <- function(p) { p <- p[p > 0]; -sum(p * log(p)) }
stat_complexity <- function(x, d = ES_CX_RULES$bp_order, tau = ES_CX_RULES$bp_tau) {
  p <- bp_dist(x, d, tau); if (is.null(p)) return(c(H = NA_real_, C = NA_real_))
  N <- length(p); Smax <- log(N); H <- .shannon(p) / Smax
  pe <- rep(1 / N, N); JS <- .shannon((p + pe) / 2) - .shannon(p) / 2 - .shannon(pe) / 2
  Q0 <- -2 / (((N + 1) / N) * log(N + 1) - 2 * log(2 * N) + log(N))
  c(H = H, C = Q0 * JS * H)
}

# ---------------------------------------------------------------------------
# Detrended cross-correlation coefficient rho_DCCA(s) (Zebende 2011), non-overlapping boxes
# ---------------------------------------------------------------------------
dcca_rho <- function(x, y, scales = ES_CX_RULES$dcca_scales) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(x)
  X <- cumsum(x - mean(x)); Y <- cumsum(y - mean(y))
  sapply(scales, function(s) {
    nb <- floor(n / s); if (nb < 4) return(NA_real_)
    t <- seq_len(s); Tm <- cbind(1, t); P <- Tm %*% solve(crossprod(Tm), t(Tm))
    MX <- matrix(X[1:(nb * s)], s); MY <- matrix(Y[1:(nb * s)], s)
    RX <- MX - P %*% MX; RY <- MY - P %*% MY
    fxy <- mean(colMeans(RX * RY)); fx <- mean(colMeans(RX^2)); fy <- mean(colMeans(RY^2))
    fxy / sqrt(fx * fy)
  })
}

# Cross-sample entropy (Richman & Moorman 2000) between two standardised series
cross_sampen <- function(x, y, m = 2, r = 0.2) {
  ok <- is.finite(x) & is.finite(y); x <- as.numeric(scale(x[ok])); y <- as.numeric(scale(y[ok])); n <- length(x)
  if (n < 200) return(NA_real_)
  if (n > 1500) { x <- x[1:1500]; y <- y[1:1500]; n <- 1500 }
  N <- n - m; A <- sapply(0:m, function(j) x[(1 + j):(N + j)]); B <- sapply(0:m, function(j) y[(1 + j):(N + j)])
  cm <- cm1 <- 0
  for (i in seq_len(N)) {
    d <- abs(B[, 1] - A[i, 1]); for (j in 2:m) d <- pmax(d, abs(B[, j] - A[i, j]))
    cm <- cm + sum(d <= r); cm1 <- cm1 + sum(pmax(d, abs(B[, m + 1] - A[i, m + 1])) <= r)
  }
  if (cm == 0 || cm1 == 0) return(NA_real_); -log(cm1 / cm)
}

# ---------------------------------------------------------------------------
# Choose the longest run of observed samples; ties keep the earlier run.
# Input indices refer to the regular one-second grid.
longest_run <- function(i) {
  if (!length(i)) return(integer())
  runs <- split(i, cumsum(c(TRUE, diff(i) != 1L)))
  runs[[which.max(lengths(runs))]]
}

cx_series <- function(df, a) {
  series <- list()
  spans <- list()
  for (signal in c("HR", "SmO2")) {
    model <- if (signal == "HR") a$model_hr else a$model_smo2
    if (is.null(model)) next
    i <- longest_run(which(model$used & is.finite(model$residual)))
    series[[signal]] <- model$residual[i]
    spans[[signal]] <- df$time_s[i]
  }

  # Detrend the longest observed work segment within one bout.
  work <- which(a$seg$segment == "work" & is.finite(df$power_w))
  if (length(work)) {
    bouts <- split(work, factor(a$seg$bout[work], levels = unique(a$seg$bout[work])))
    runs <- lapply(bouts, longest_run)
    i <- runs[[which.max(lengths(runs))]]
    watts <- df$power_w[i]
    if (length(i) >= ES_CX_RULES$min_n && length(unique(round(watts))) >= 20L) {
      series$Power <- residuals(lm(watts ~ i))
      spans$Power <- df$time_s[i]
    }
  }

  attr(series, "spans") <- spans
  series
}

# Every measure for one series
cx_metrics <- function(x, rqa_on = TRUE, joined = FALSE, set = c("full", "core"), tol = NULL) {
  set <- match.arg(set); n <- length(x)
  if (set == "core") { na <- c(SD = NA_real_, DFA_a1 = NA_real_, FD = NA_real_, Continuation = NA_real_, SampEn = NA_real_, Tol = NA_real_, A = NA_real_, B = NA_real_)
    if (n < ES_CX_RULES$min_n) return(na)
    # SampEn (m = 2) at a tolerance in signal units: 0.2 SD of this series unless a common tolerance is given
    sr <- sampen_report(x, r_abs = tol %||% (0.2 * sd(x)))
    return(c(SD = sd(x), DFA_a1 = as.numeric(dfa(x, smin = 4, smax = 16, k = 8)), FD = higuchi_fd(x, 8), Continuation = 100 * sr$continuation, SampEn = sr$value,
             Tol = sr$tol, A = sr$A, B = sr$B)) }
  na <- c(DFA_a1 = NA, DFA_a2 = NA, MF_width = NA, SampEn = NA, MSE_CI = NA, PE = NA, C_JS = NA, RQA_DET = NA)
  if (n < ES_CX_RULES$min_n) return(na)
  a1 <- dfa(x, smin = 4, smax = 16, k = 8)
  a2 <- if (joined) NA_real_ else dfa(x, smin = 16, smax = min(64, floor(n / 4)), k = 8)   # joined bouts: long scales cross joins
  mf <- tryCatch(mfdfa(x, smin = 10, smax = min(floor(n / 4), 256)), error = function(e) NULL)
  ms <- mse(x, scales = 1:5, m = 2, r = 0.15, min_len = 100); sc <- stat_complexity(x)
  rq <- if (rqa_on) tryCatch(rqa(x, nmax = 800), error = function(e) NULL) else NULL
  c(DFA_a1 = as.numeric(a1), DFA_a2 = as.numeric(a2), MF_width = if (is.null(mf)) NA else mf$width,
    SampEn = as.numeric(sampen(x)), MSE_CI = if (all(is.finite(ms))) sum(ms) else NA,
    PE = unname(sc["H"]), C_JS = unname(sc["C"]), RQA_DET = if (is.null(rq)) NA else rq$DET)
}

CX_LABELS <- c(SD = "SD not explained by load", DFA_a1 = "DFA \u03b11 (4-16 s)", FD = "Fractal dimension (Higuchi, kmax 8)", Continuation = "Sample entropy (m = 2) and similar continuation", Tol = "SampEn tolerance", A = "Matches at m + 1", B = "Matches at m", DFA_a2 = "DFA \u03b12 (16-64 s)", MF_width = "Multifractal width \u0394h",
               SampEn = "Sample entropy", MSE_CI = "MSE sum (1\u20135 s)", PE = "Permutation entropy (order 4)",
               C_JS = "Statistical complexity C", RQA_DET = "Recurrence determinism %DET")

# Numerical distances to the IAAFT reference distribution are exploratory.
# Study I evaluated the former threshold under two generating processes.
complexity_profile <- function(series, nsurr = ES_CX_RULES$nsurr, seed = 1, set = c("full", "core"), tol = NULL) {
  set <- match.arg(set)
  spans <- attr(series, "spans")
  if (!length(series))
    return(data.frame(signal = character(), metric = character(), label = character(),
                      value = numeric(), surrogate_mean = numeric(), z = numeric(),
                      n = integer(), joined = logical(), start_s = numeric(), end_s = numeric()))
  do.call(rbind, lapply(names(series), function(nm) {
    x <- series[[nm]]; v <- cx_metrics(x, set = set, tol = tol[[nm]])
    # For power, the reported segment is conditional on the selected work bout.
    if (set == "full" && nsurr > 0 && nm != "Power" && length(x) >= ES_CX_RULES$min_n) {
      set.seed(seed); S <- sapply(seq_len(nsurr), function(i) cx_metrics(iaaft(x), rqa_on = FALSE))
      mu <- rowMeans(S, na.rm = TRUE); sdv <- apply(S, 1, sd, na.rm = TRUE)
      z <- (v - mu) / sdv; z[!is.finite(z)] <- NA
    } else { mu <- z <- rep(NA_real_, length(v)) }
    data.frame(signal = nm, metric = names(v), label = CX_LABELS[names(v)], value = unname(v),
               surrogate_mean = unname(mu), z = unname(z), n = length(x), joined = FALSE,
               start_s = if (length(spans[[nm]])) min(spans[[nm]]) else NA_real_,
               end_s = if (length(spans[[nm]])) max(spans[[nm]]) else NA_real_, row.names = NULL)
  }))
}

# The film: size (SD) and DFA alpha1 of the load-adjusted residual in complete sliding windows (SampEn only in the
# research set). Windows with any empty second are left empty.
rolling_complexity <- function(r, time_s, win = ES_CX_RULES$roll_win, step = ES_CX_RULES$roll_step, full = FALSE) {
  n <- length(r); if (n < win + step) return(NULL)
  st <- seq(1, n - win + 1, by = step)
  do.call(rbind, lapply(st, function(i) { x <- r[i:(i + win - 1)]; ok <- is.finite(x)
    if (!all(ok)) return(data.frame(t_min = time_s[i + win / 2] / 60, SD = NA, DFA_a1 = NA, SampEn = NA))
    data.frame(t_min = time_s[i + win / 2] / 60, SD = sd(x), DFA_a1 = as.numeric(dfa(x, smin = 4, smax = 16, k = 6)),
               SampEn = if (full) as.numeric(sampen(x)) else NA_real_) }))
}

# Coupling across time scales (rho_DCCA) between HR and SmO2: on the raw signals (shared load response
# included) and on the load-adjusted residuals (coupling beyond the load); cross-SampEn on the residuals
coupling_profile <- function(df, a, full = FALSE) {
  unavailable <- list(dcca = NULL, cross_sampen = NA_real_)
  if (is.null(a$model_hr) || is.null(a$model_smo2)) return(unavailable)
  hr <- a$model_hr
  sm <- a$model_smo2
  i <- longest_run(which(hr$used & sm$used &
    is.finite(hr$residual) & is.finite(sm$residual) &
    is.finite(df$hr_bpm) & is.finite(df$smo2_pct)))
  if (length(i) < 200L) return(unavailable)
  rh <- hr$residual[i]
  rs <- sm$residual[i]
  pairs <- list(`HR-SmO2 (raw signals)` = list(df$hr_bpm[i], df$smo2_pct[i]),
                `HR-SmO2 (beyond load)` = list(rh, rs))
  dc <- do.call(rbind, lapply(names(pairs), function(nm) { p <- pairs[[nm]]; if (is.null(p[[1]]) || is.null(p[[2]])) return(NULL)
    data.frame(pair = nm, scale_s = ES_CX_RULES$dcca_scales, rho = dcca_rho(p[[1]], p[[2]])) }))
  xs <- if (full) cross_sampen(rh, rs) else NA_real_
  list(dcca = dc, cross_sampen = xs)
}

# Landmarks for the complexity-entropy plane (same length and settings as a session residual)
ch_landmarks <- function(n = 1500, seed = 7) {
  set.seed(seed)
  logi <- function(n, r = 4) { x <- numeric(n + 200); x[1] <- 0.4; for (i in 2:length(x)) x[i] <- r * x[i - 1] * (1 - x[i - 1]); x[-(1:200)] }
  L <- list(`White noise` = rnorm(n), `fGn H=0.7` = fgn_sim(n, 0.7), `fGn H=0.9` = fgn_sim(n, 0.9),
            `Brownian motion` = cumsum(rnorm(n)), `AR(1) 0.9` = as.numeric(stats::filter(rnorm(n), 0.9, method = "recursive")),
            `Chaos (logistic)` = logi(n), `Sine + noise` = sin(2 * pi * seq_len(n) / 40) + rnorm(n, 0, 0.1))
  do.call(rbind, lapply(names(L), function(nm) { s <- stat_complexity(L[[nm]]); data.frame(label = nm, H = s["H"], C = s["C"]) }))
}

# Beat-to-beat intervals (when the file has them): DFA alpha1 over 4-16 beats in the same 120 s windows as the 1 Hz
# residuals (centres t_min, in minutes), and over all beats after the first 180 s. RR intervals are not load-adjusted.
rolling_rr <- function(rr, t_min, win = ES_CX_RULES$roll_win) {
  data.frame(t_min = t_min, DFA_a1 = sapply(t_min * 60, function(tc) { b <- rr$rr_ms[rr$time_s >= tc - win / 2 & rr$time_s < tc + win / 2]
    if (length(b) < 60) NA_real_ else as.numeric(dfa(b, smin = 4, smax = 16, k = 8)) }))
}
rr_summary <- function(rr, df) {
  if (is.null(rr)) return(NULL); b <- rr$rr_ms[rr$time_s >= if (max(df$time_s) >= 540) 180 else 0]
  list(n_beats = length(b), corrected = attr(rr, "corrected") %||% NA_real_, DFA_a1 = if (length(b) >= 300) as.numeric(dfa(b, smin = 4, smax = 16, k = 8)) else NA_real_)
}

# Everything for one session. full = FALSE (the app): residual SD and DFA alpha1, the film and the coupling.
# tol: optional named list (HR, SmO2) of SampEn tolerances in signal units, for comparisons at a common tolerance.
analyse_complexity <- function(df, a, nsurr = ES_CX_RULES$nsurr, seed = 1, full = FALSE, tol = NULL) {
  S <- cx_series(df, a)
  if (!full) S$Power <- NULL                      # pacing is read in the Session view (within-bout CV and DFA)
  prof <- complexity_profile(S, nsurr, seed, set = if (full) "full" else "core", tol = tol)
  res_of <- function(m) if (!is.null(m)) ifelse(m$used, m$residual, NA) else NULL
  roll <- list(HR = if (!is.null(a$model_hr)) rolling_complexity(res_of(a$model_hr), df$time_s, full = full),
               SmO2 = if (!is.null(a$model_smo2)) rolling_complexity(res_of(a$model_smo2), df$time_s, full = full))
  rr <- attr(df, "rr")
  if (!is.null(rr) && !is.null(roll$HR)) roll$RR <- rolling_rr(rr, roll$HR$t_min)
  out <- list(series_n = sapply(S, length), profile = prof, rolling = roll, coupling = coupling_profile(df, a, full = full), rr = rr_summary(rr, df))
  if (!full) return(out)
  out$mfdfa <- lapply(S[names(S)], function(x) { if (length(x) < ES_CX_RULES$min_n) return(list(obs = NULL, shuffled = NULL)); m <- tryCatch(mfdfa(x, smin = 10, smax = min(floor(length(x) / 4), 256)), error = function(e) NULL)
    set.seed(seed); ms <- tryCatch(mfdfa(sample(x), smin = 10, smax = min(floor(length(x) / 4), 256)), error = function(e) NULL)
    list(obs = m, shuffled = ms) })
  out$mse <- lapply(S, function(x) {
    scales <- seq_len(min(10L, length(x) %/% 100L))
    data.frame(scale_s = scales, SampEn = if (length(scales)) mse(x, scales, min_len = 100) else numeric(),
               support_n = length(x) %/% scales)
  })
  out$ch <- do.call(rbind, lapply(names(S), function(nm) { s <- stat_complexity(S[[nm]]); data.frame(label = nm, H = s["H"], C = s["C"]) }))
  out
}

# One-row summary used by the longitudinal view
complexity_summary <- function(cx) {
  p <- cx$profile; g <- function(sig, met) { v <- p$value[p$signal == sig & p$metric == met]; if (length(v)) v else NA_real_ }
  dc <- cx$coupling$dcca; gd <- function(pair, s) { v <- dc$rho[dc$pair == pair & dc$scale_s == s]; if (length(v)) v else NA_real_ }
  data.frame(hr_cont = g("HR", "Continuation"), hr_se_tol = g("HR", "Tol"), hr_se_A = g("HR", "A"), hr_resid_sd_cx = g("HR", "SD"), smo2_resid_sd_cx = g("SmO2", "SD"), hr_dfa_a1 = g("HR", "DFA_a1"), hr_dfa_a2 = g("HR", "DFA_a2"), hr_sampen = g("HR", "SampEn"), hr_mse_ci = g("HR", "MSE_CI"),
             hr_mf_width = g("HR", "MF_width"), hr_C = g("HR", "C_JS"), smo2_dfa_a1 = g("SmO2", "DFA_a1"), smo2_sampen = g("SmO2", "SampEn"),
             power_dfa_a1 = g("Power", "DFA_a1"), rho_hr_smo2_32 = gd("HR-SmO2 (raw signals)", 32), rho_res_32 = gd("HR-SmO2 (beyond load)", 32),
             cross_sampen = cx$coupling$cross_sampen %||% NA_real_)
}
