# ==============================================================================
#  ExerciseSignal computational core  (v3.0)
#  Shared by the Shiny app (app.R sources this file automatically from R/)
#  and by the verification scripts in analysis/. One code path for both, so
#  every number reported in the manuscript is produced by the code the
#  practitioner runs.
#
#  Contents
#   1. Utilities
#   2. Signal generators (fGn, binomial cascade, exercise-recovery sessions)
#   3. Built-in demonstration cases and within-person session histories
#   4. Temporal estimators (SampEn, PE, MSE, DFA, MFDFA, RQA)
#   5. Kinetic decomposition (HR on/off model, generic phase trends)
#   6. Surrogates and the magnitude-matched null ("information beyond magnitude")
#   7. Conventional descriptors
#   8. Decision-support engine (safety layer, within-person reference, abstention)
#   9. Back-compatible wrappers used by the app
#
#  Dependencies: base R + stats only.
# ==============================================================================
#
# Funding:
#   Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir,
#   monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso
#   NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado pelo
#   Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à Investigação,
#   desenvolvimento e inovação, no âmbito do Programa Regional do Norte 2021-2027 [NORTE2030]

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b
ES_VERSION <- "4.0.0"

# ------------------------------------------------------------------------------
# 1. Utilities
# ------------------------------------------------------------------------------
finite <- function(x) x[is.finite(x)]
rank_p <- function(obs, null) {             # two-sided rank p-value
  null <- finite(null); if (!is.finite(obs) || length(null) < 5) return(NA_real_)
  k <- sum(abs(null - mean(null)) >= abs(obs - mean(null)))
  (k + 1) / (length(null) + 1)
}

# ------------------------------------------------------------------------------
# 2. Generators
# ------------------------------------------------------------------------------
# Fractional Gaussian noise, Davies-Harte circulant embedding. Unit variance.
fgn_sim <- function(n, H = 0.5) {
  if (abs(H - 0.5) < 1e-9) return(rnorm(n))
  N <- 2^ceiling(log2(n)); M <- 2 * N
  k <- 0:N
  g <- 0.5 * (abs(k - 1)^(2 * H) - 2 * k^(2 * H) + (k + 1)^(2 * H))
  cc <- c(g, rev(g[2:N]))
  lam <- pmax(Re(fft(cc)), 0)
  W <- complex(real = rnorm(M), imaginary = rnorm(M))
  x <- Re(fft(sqrt(lam / M) * W))[1:n]
  (x - mean(x)) / sd(x)
}


# Exercise-recovery session at 1 Hz.
#  HR: mono-exponential on-kinetics, mono-exponential off-kinetics to an elevated
#  asymptote, plus a residual with known temporal structure (fGn, Hurst H).
#  Magnitude parameters (rest, peak, taus, asymptote) and the temporal parameter
#  (H) are set independently, which is what makes identifiability testable.
make_session <- function(seed, hr_rest, hr_peak, tau_on, hr_inf, tau_off,
                         H, res_sd, pwr_base, pwr_sd = 10, complexity = "medium",
                         rpe_end = 8, dur_ex = 180, dur_rec = 180, ...) {
  set.seed(seed)
  t_ex <- 0:dur_ex; t_rec <- (dur_ex + 1):(dur_ex + dur_rec)
  n_ex <- length(t_ex); n_rec <- length(t_rec); n <- n_ex + n_rec
  hr_on  <- hr_rest + (hr_peak - hr_rest) * (1 - exp(-t_ex / tau_on))
  hr_end <- tail(hr_on, 1)
  hr_off <- hr_inf + (hr_end - hr_inf) * exp(-(t_rec - dur_ex) / tau_off)
  hr <- pmax(40, pmin(220, c(hr_on, hr_off) + res_sd * fgn_sim(n, H)))

  rep_cyc <- sin(2 * pi * t_ex / 3) * 0.08 * pwr_base
  fatigue <- -pwr_base * 0.09 * (t_ex / dur_ex)
  pwr_ex  <- pmax(0, pwr_base + rep_cyc + fatigue + pwr_sd * fgn_sim(n_ex, 0.6))
  power   <- c(pwr_ex, pmax(0, rnorm(n_rec, 0, 3)))

  rpe_ex  <- pmin(10, pmax(1, 1.5 + (rpe_end - 1.5) * (t_ex / dur_ex)^1.3 + rnorm(n_ex, 0, .25)))
  rpe_end <- tail(rpe_ex, 1)
  rpe_rec <- pmin(10, pmax(1, seq(rpe_end, rpe_end * .45, length.out = n_rec) + rnorm(n_rec, 0, .15)))

  spo2 <- c(pmin(100, pmax(91, 98.5 - 1.4 * t_ex / dur_ex + rnorm(n_ex, 0, .14))),
            pmin(100, pmax(91, 97.6 + .8 * (1 - exp(-(t_rec - dur_ex) / 55)) + rnorm(n_rec, 0, .11))))
  ang_sd <- switch(complexity, low = 1.2, medium = 3.5, high = 7.0, 3.5)
  knee <- c(pmax(25, pmin(180, 90 + 45 * sin(2 * pi * t_ex / 3) + rnorm(n_ex, 0, ang_sd))),
            pmax(155, pmin(180, 170 + rnorm(n_rec, 0, 1.5))))
  imu  <- c(pmax(.5, pmin(5, 1 + 1.8 * abs(sin(2 * pi * t_ex / 3)) + rnorm(n_ex, 0, .15))),
            pmax(.8, pmin(1.2, 1 + rnorm(n_rec, 0, .05))))

  data.frame(time_s = c(t_ex, t_rec),
             phase  = c(rep("exercise", n_ex), rep("recovery", n_rec)),
             hr_bpm = round(hr, 1), power_w = round(power, 1),
             rpe_cr10 = round(c(rpe_ex, rpe_rec), 1), spo2_pct = round(spo2, 2),
             knee_angle_deg = round(knee, 1), acc_resultant_g = round(imu, 3),
             stringsAsFactors = FALSE)
}

# ------------------------------------------------------------------------------
# 3. Built-in demonstration cases
#    Labels are pedagogical scenario names for simulated data, not diagnoses.
#    Case 04 shares the temporal structure (H) and fitness profile of case 03;
#    only today's recovery differs from its own history. Case 01 has a similar
#    absolute HRR60 but it is habitual for that simulated individual.
# ------------------------------------------------------------------------------
CASES <- list(
  list(id = "01", label = "Novice",
       desc = "Simulated 22y F beginner. Slow habitual recovery (tau_off ~120 s) that is typical for this individual.",
       complexity = "low", age = 22, sex = "F", level = "Beginner", load_pct = 40,
       seed = 101, hr_rest = 72, hr_peak = 168, tau_on = 45, hr_inf = 118, tau_off = 120,
       H = 0.90, res_sd = 2.0, pwr_base = 155, pwr_sd = 6),
  list(id = "02", label = "Intermediate",
       desc = "Simulated 26y M recreational athlete. Moderate kinetics and residual persistence.",
       complexity = "medium", age = 26, sex = "M", level = "Intermediate", load_pct = 60,
       seed = 202, hr_rest = 65, hr_peak = 172, tau_on = 38, hr_inf = 112, tau_off = 95,
       H = 0.80, res_sd = 2.5, pwr_base = 210, pwr_sd = 10),
  list(id = "03", label = "Advanced",
       desc = "Simulated 28y M, 5+ years of systematic training. Fast kinetics, habitual response today.",
       complexity = "high", age = 28, sex = "M", level = "Advanced", load_pct = 75,
       seed = 303, hr_rest = 58, hr_peak = 178, tau_on = 32, hr_inf = 108, tau_off = 80,
       H = 0.70, res_sd = 3.0, pwr_base = 265, pwr_sd = 14),
  list(id = "04", label = "Advanced, atypical recovery",
       desc = "Same simulated profile and temporal structure as case 03, but today's recovery is slower than this individual's own history. Key teaching case for within-person reference.",
       complexity = "high", age = 29, sex = "M", level = "Advanced", load_pct = 70,
       seed = 404, hr_rest = 66, hr_peak = 182, tau_on = 32, hr_inf = 122, tau_off = 150,
       H = 0.70, res_sd = 3.0, pwr_base = 250, pwr_sd = 14,
       hist = list(hr_rest = 58, hr_peak = 178, hr_inf = 108, tau_off = 80)),
  list(id = "05", label = "Elite",
       desc = "Simulated 24y F national-level athlete. Very fast recovery, weakly persistent residual.",
       complexity = "medium", age = 24, sex = "F", level = "Elite", load_pct = 80,
       seed = 505, hr_rest = 52, hr_peak = 183, tau_on = 28, hr_inf = 105, tau_off = 65,
       H = 0.60, res_sd = 2.5, pwr_base = 310, pwr_sd = 10)
)

case_session <- function(cs, seed = cs$seed, override = NULL) {
  p <- cs; if (!is.null(override)) p[names(override)] <- override
  make_session(seed, p$hr_rest, p$hr_peak, p$tau_on, p$hr_inf, p$tau_off,
               p$H, p$res_sd, p$pwr_base, p$pwr_sd, p$complexity,
               rpe_end = p$rpe_end %||% (4.5 + 4.5 * (p$load_pct %||% 70) / 100))
}

SESSION_DATA <- setNames(lapply(CASES, case_session), sapply(CASES, `[[`, "label"))
ID_TO_LABEL  <- setNames(sapply(CASES, `[[`, "label"), sapply(CASES, `[[`, "id"))
ID_TO_CASE   <- setNames(CASES, sapply(CASES, `[[`, "id"))
CASE_CHOICES <- setNames(sapply(CASES, `[[`, "id"), sapply(CASES, `[[`, "label"))
PAL <- setNames(c("#6ee7f7", "#a78bfa", "#4ade80", "#fb923c", "#f472b6"), sapply(CASES, `[[`, "label"))

# Within-person history: n earlier comparable sessions of the same simulated
# individual with day-to-day variability (multiplicative SD on taus, additive on HR).
simulate_history <- function(cs, n = 8, seed0 = 9000, tau_cv = 0.06, hr_sd = 1.5) {
  base <- cs$hist %||% list()
  lapply(seq_len(n), function(k) {
    set.seed(seed0 + as.integer(cs$id) * 100 + k)
    ov <- list(
      hr_rest = (base$hr_rest %||% cs$hr_rest) + rnorm(1, 0, hr_sd),
      hr_peak = (base$hr_peak %||% cs$hr_peak) + rnorm(1, 0, hr_sd),
      hr_inf  = (base$hr_inf  %||% cs$hr_inf)  + rnorm(1, 0, hr_sd),
      tau_off = (base$tau_off %||% cs$tau_off) * exp(rnorm(1, 0, tau_cv)),
      tau_on  = cs$tau_on * exp(rnorm(1, 0, tau_cv)))
    case_session(cs, seed = seed0 + as.integer(cs$id) * 100 + k, override = ov)
  })
}
SESSION_HISTORY <- setNames(lapply(CASES, simulate_history), sapply(CASES, `[[`, "id"))

SIGNALS <- c("Heart Rate (bpm)" = "hr_bpm", "Power (W)" = "power_w", "RPE CR10" = "rpe_cr10",
             "SpO2 (%)" = "spo2_pct", "Knee Angle (deg)" = "knee_angle_deg",
             "IMU Acceleration (g)" = "acc_resultant_g")
SIG_UNIT <- c(hr_bpm = "bpm", power_w = "W", rpe_cr10 = "CR10", spo2_pct = "%",
              knee_angle_deg = "deg", acc_resultant_g = "g")

# ------------------------------------------------------------------------------
# 4. Temporal estimators
# ------------------------------------------------------------------------------
# Count template pairs (i<j) within Chebyshev tolerance. O(N^2) time, O(N) memory.
.count_pairs <- function(M, tol) {
  n <- nrow(M); cnt <- 0
  for (i in seq_len(n - 1)) {
    j <- (i + 1):n
    d <- abs(M[j, 1] - M[i, 1])
    if (ncol(M) > 1) for (c in 2:ncol(M)) d <- pmax(d, abs(M[j, c] - M[i, c]))
    cnt <- cnt + sum(d <= tol)
  }
  cnt
}

# Sample entropy (Richman & Moorman 2000). Full length, N-m templates for both
# m and m+1, self-matches excluded. Returns NA when A or B is zero.
sampen <- function(x, m = 2, r = 0.2, r_abs = NULL) {
  x <- finite(as.numeric(x)); N <- length(x)
  if (N < m + 10) return(NA_real_)
  tol <- r_abs %||% (r * sd(x)); if (!is.finite(tol) || tol <= 0) return(NA_real_)
  E <- embed(x, m + 1)                 # row i = x[i+m], ..., x[i]
  B <- .count_pairs(E[, -1, drop = FALSE], tol)
  A <- .count_pairs(E, tol)
  out <- if (A == 0 || B == 0) NA_real_ else -log(A / B)
  attr(out, "AB") <- c(A = A, B = B); out
}

# SampEn at a stated tolerance in signal units, with the counts behind it. continuation = A/B = exp(-SampEn): of the
# pairs of m-point patterns that matched within the tolerance, the share that still matched at m + 1 points. Returns NA
# (never 0) with a note when fewer than min_A pairs matched at m + 1 points.
sampen_report <- function(x, r_abs, m = 2, min_A = 10) {
  x <- finite(as.numeric(x)); s <- sampen(x, m = m, r_abs = r_abs); ab <- attr(s, "AB") %||% c(A = 0, B = 0)
  ok <- is.finite(s) && ab[["A"]] >= min_A
  list(value = if (ok) as.numeric(s) else NA_real_, continuation = if (ok) unname(ab[["A"]] / ab[["B"]]) else NA_real_,
       A = unname(ab[["A"]]), B = unname(ab[["B"]]), tol = r_abs, n = length(x), m = m,
       note = if (ok) "" else sprintf("too few matching patterns (%d) for a stable estimate", as.integer(ab[["A"]])))
}

# Normalised permutation entropy (Bandt & Pompe 2002)
pe <- function(x, m = 3, tau = 1) {
  x <- finite(as.numeric(x)); N <- length(x) - (m - 1) * tau
  if (N < 10) return(NA_real_)
  idx <- outer(seq_len(N), (0:(m - 1)) * tau, `+`)
  E <- matrix(x[idx], nrow = N)
  codes <- apply(E, 1, function(r) paste(order(r), collapse = ""))
  p <- as.numeric(table(codes)) / N
  out <- -sum(p * log(p)) / log(factorial(m))
  attr(out, "ties") <- mean(apply(E, 1, function(r) any(duplicated(r)))); out
}

# Multiscale entropy (Costa et al. 2002): tolerance fixed from the original series.
# Scales whose coarse-grained length is < min_len are returned as NA.
mse <- function(x, scales = 1:10, m = 2, r = 0.15, min_len = 100) {
  x <- finite(as.numeric(x)); tol <- r * sd(x)
  v <- sapply(scales, function(s) {
    n <- floor(length(x) / s); if (n < min_len) return(NA_real_)
    cg <- colMeans(matrix(x[seq_len(n * s)], nrow = s))
    as.numeric(sampen(cg, m = m, r_abs = tol))
  })
  attr(v, "support") <- floor(length(x) / scales); v
}

# Detrended residual variance per segment, vectorised via the hat matrix.
.fluct <- function(Y, s, order = 1, both_ends = TRUE) {
  n <- length(Y); ns <- floor(n / s); if (ns < 2) return(NULL)
  tt <- seq_len(s); X <- outer(tt, 0:order, `^`)
  Hm <- X %*% solve(crossprod(X), t(X))
  S1 <- matrix(Y[seq_len(ns * s)], nrow = s)
  segs <- if (both_ends) cbind(S1, matrix(Y[(n - ns * s + 1):n], nrow = s)) else S1
  R <- segs - Hm %*% segs
  colMeans(R^2)
}
.scales <- function(n, smin = 10, smax = NULL, k = 12) {
  smax <- smax %||% floor(n / 4)
  if (smax <= smin) return(integer(0))
  unique(round(exp(seq(log(smin), log(smax), length.out = k))))
}

# DFA (Peng et al. 1995), order-1 detrending. Returns alpha with fit range and SE.
dfa <- function(x, smin = 10, smax = NULL, k = 12, order = 1) {
  x <- finite(as.numeric(x)); n <- length(x)
  sc <- .scales(n, smin, smax, k); if (length(sc) < 4) return(NA_real_)
  Y <- cumsum(x - mean(x))
  Fn <- sapply(sc, function(s) { f2 <- .fluct(Y, s, order); if (is.null(f2)) NA else sqrt(mean(f2)) })
  ok <- is.finite(Fn) & Fn > 0; if (sum(ok) < 4) return(NA_real_)
  fit <- lm(log(Fn[ok]) ~ log(sc[ok]))
  out <- unname(coef(fit)[2])
  attr(out, "se") <- summary(fit)$coefficients[2, 2]
  attr(out, "range") <- range(sc[ok]); attr(out, "scales") <- sc[ok]; attr(out, "F") <- Fn[ok]
  out
}

# MFDFA (Kantelhardt et al. 2002) with Legendre spectrum and Cruz & Sampaio (2020)
# indicators. alpha computed by central differences on a fine q grid.
mfdfa <- function(x, q = seq(-3, 3, by = 0.5), smin = 10, smax = NULL, k = 10, order = 1) {
  x <- finite(as.numeric(x)); n <- length(x); if (n < 60) return(NULL)
  sc <- .scales(n, smin, smax %||% min(floor(n / 4), 512), k); if (length(sc) < 4) return(NULL)
  Y <- cumsum(x - mean(x))
  F2 <- lapply(sc, function(s) .fluct(Y, s, order))
  hq <- sapply(q, function(qq) {
    Fq <- sapply(F2, function(f2) {
      f2 <- f2[f2 > 0]; if (!length(f2)) return(NA)
      if (abs(qq) < 1e-9) exp(0.5 * mean(log(f2))) else mean(f2^(qq / 2))^(1 / qq)
    })
    ok <- is.finite(Fq) & Fq > 0; if (sum(ok) < 4) return(NA)
    unname(coef(lm(log(Fq[ok]) ~ log(sc[ok])))[2])
  })
  if (any(!is.finite(hq))) return(NULL)
  tau <- q * hq - 1
  alpha <- c((tau[2] - tau[1]) / (q[2] - q[1]),
             (tau[-(1:2)] - tau[1:(length(q) - 2)]) / (q[-(1:2)] - q[1:(length(q) - 2)]),
             (tau[length(q)] - tau[length(q) - 1]) / (q[length(q)] - q[length(q) - 1]))
  f <- q * alpha - tau
  i0 <- which.min(abs(q)); h0 <- alpha[i0]
  imin <- which.min(alpha); imax <- which.max(alpha)
  L <- h0 - alpha[imin]; R <- alpha[imax] - h0
  list(q = q, hq = hq, alpha = alpha, f_alpha = f,
       width = round(alpha[imax] - alpha[imin], 3), h0 = round(h0, 3),
       hmin = round(alpha[imin], 3), hmax = round(alpha[imax], 3),
       Dh_hmin = round(f[imin], 3), Dh_hmax = round(f[imax], 3),
       dDh = round(f[imax] - f[imin], 3), L = round(L, 3), R = round(R, 3),
       dS = round(R - L, 3), scales = sc)
}

# Recurrence quantification with fixed recurrence rate (threshold = distance
# quantile), Theiler window, max norm. Returns RR, DET, L and the matrix.
rqa <- function(x, m = 3, tau = 1, rr = 0.05, lmin = 2, theiler = 1, nmax = 1500,
                return_matrix = FALSE) {
  x <- finite(as.numeric(x))
  if (length(x) > nmax) x <- x[seq_len(nmax)]
  N <- length(x) - (m - 1) * tau; if (N < 20) return(NULL)
  idx <- outer(seq_len(N), (0:(m - 1)) * tau, `+`)
  E <- matrix((x[idx] - mean(x)) / sd(x), nrow = N)
  D <- as.matrix(dist(E, method = "maximum"))
  off <- abs(row(D) - col(D)) > theiler
  eps <- as.numeric(quantile(D[off], rr))
  Rm <- (D <= eps) & off
  tot <- sum(Rm); if (tot == 0) return(list(RR = 0, DET = 0, L = NA, eps = eps))
  det_pts <- 0; lens <- integer(0)
  for (d in (theiler + 1):(N - 1)) {
    dv <- Rm[cbind(seq_len(N - d), seq_len(N - d) + d)]
    r <- rle(dv); L <- r$lengths[r$values & r$lengths >= lmin]
    det_pts <- det_pts + 2 * sum(L); lens <- c(lens, L)
  }
  out <- list(RR = tot / sum(off), DET = det_pts / tot,
              L = if (length(lens)) mean(lens) else NA_real_, eps = eps, m = m, tau = tau)
  if (return_matrix) out$R <- Rm
  out
}

# ------------------------------------------------------------------------------
# 5. Kinetic decomposition
#    v3.1: outputs are aligned to the input rows (NA where input is missing);
#    phase-wise trend models with optional AICc selection; fit diagnostics.
# ------------------------------------------------------------------------------
aicc <- function(f, n) { k <- length(coef(f)) + 1; rss <- sum(residuals(f)^2)
  n * log(rss / n) + 2 * k + 2 * k * (k + 1) / max(1, n - k - 1) }
.nls <- function(formula, start, lower, upper, data) tryCatch(
  nls(formula, data = data, start = start, algorithm = "port", lower = lower, upper = upper,
      control = list(maxiter = 300, warnOnly = FALSE)), error = function(e) NULL)

# Trend of one phase. type: "hr_on", "hr_off" or "spline".
#  model = "mono":     mono-exponential (on: b + A(1 - e^{-t/tau}); off: hinf + A e^{-t/tau})
#  model = "auto":     AICc choice (ordinary least squares) between mono and an extended model
#                      (on: + linear drift c*t; off: bi-exponential with tau1 < tau2)
#  model = "auto_ar1": as "auto", but both candidates are refitted with AR(1) errors by
#                      conditional least squares on e_t - phi*e_{t-1}, starting from the OLS
#                      solution; AICc counts phi. The returned trend is f(t) only, so the
#                      serial dependence stays in the residual that is later analysed.
.kin_f <- list(
  on_mono  = function(tt, p) p[1] + p[2] * (1 - exp(-tt / p[3])),
  on_ext   = function(tt, p) p[1] + p[2] * (1 - exp(-tt / p[3])) + p[4] * tt,
  off_mono = function(tt, p) p[1] + p[2] * exp(-tt / p[3]),
  off_ext  = function(tt, p) p[1] + p[2] * exp(-tt / p[4]) + p[3] * exp(-tt / (p[4] + p[5])))
.fit_ar1 <- function(f, p0, lo, hi, tt, xx) {
  n <- length(xx)
  e0 <- xx - f(tt, p0); phi0 <- max(-0.5, min(0.95, sum(e0[-1] * e0[-n]) / sum(e0^2)))
  obj <- function(q) { e <- xx - f(tt, q[-length(q)]); u <- e[-1] - q[length(q)] * e[-n]; sum(u^2) }
  o <- tryCatch(optim(c(p0, phi0), obj, method = "L-BFGS-B", lower = c(lo, -0.9), upper = c(hi, 0.98),
                      control = list(maxit = 500)), error = function(e) NULL)
  if (is.null(o) || !is.finite(o$value) || o$convergence != 0) return(NULL)
  k <- length(o$par) + 1; m <- n - 1
  # v3.5: approximate covariance of the final AR(1) parameters from the numerical Hessian of
  # the conditional sum of squares (Gauss-Newton: Cov ~ 2 s^2 H^-1, s^2 = SSR / (m - p)).
  # It is an approximation; NA when the Hessian is not invertible.
  H <- tryCatch(optimHess(o$par, obj), error = function(e) NULL)
  s2 <- o$value / max(1, m - length(o$par))
  V <- if (is.null(H) || any(!is.finite(H))) NULL else tryCatch(2 * s2 * solve(H), error = function(e) NULL)
  if (!is.null(V)) { ev <- tryCatch(eigen((V + t(V)) / 2, symmetric = TRUE, only.values = TRUE)$values, error = function(e) NA)
    if (any(!is.finite(ev)) || min(ev) <= 0 || max(ev) / min(ev) > 1e12) V <- NULL }   # v3.6: PD and conditioning check
  list(par = o$par[-length(o$par)], phi = o$par[length(o$par)], trend = f(tt, o$par[-length(o$par)]),
       V = V, lo = c(lo, -0.9), hi = c(hi, 0.98),
       aicc = m * log(o$value / m) + 2 * k + 2 * k * (k + 1) / max(1, m - k - 1))
}
trend_phase <- function(t, x, type = "spline", model = "auto", df_per_min = 1.5) {
  out <- list(trend = rep(NA_real_, length(x)), model = NA_character_, ok = FALSE)
  i <- which(is.finite(t) & is.finite(x)); if (length(i) < 20) return(out)
  tt <- t[i] - t[i[1]]; xx <- x[i]; n <- length(i)
  ext <- model %in% c("auto", "auto_ar1")
  if (type == "hr_on") {
    f1 <- .nls(xx ~ b + A * (1 - exp(-tt / tau)), list(b = min(xx), A = max(1, diff(range(xx))), tau = 30),
               c(30, 0, 2), c(220, 200, 600), list(xx = xx, tt = tt))
    f2 <- if (ext) .nls(xx ~ b + A * (1 - exp(-tt / tau)) + c * tt,
               list(b = min(xx), A = max(1, diff(range(xx))), tau = 30, c = 0), c(30, 0, 2, -0.5), c(220, 200, 600, 0.5), list(xx = xx, tt = tt)) else NULL
    spec <- list(mono = list(f = .kin_f$on_mono, lo = c(30, 0, 2), hi = c(220, 200, 600)),
                 extended = list(f = .kin_f$on_ext, lo = c(30, 0, 2, -0.5), hi = c(220, 200, 600, 0.5)))
  } else if (type == "hr_off") {
    f1 <- .nls(xx ~ hinf + A * exp(-tt / tau), list(hinf = min(xx), A = max(1, diff(range(xx))), tau = 60),
               c(30, 0, 5), c(220, 200, 900), list(xx = xx, tt = tt))
    f2 <- if (ext) .nls(xx ~ hinf + A1 * exp(-tt / tau1) + A2 * exp(-tt / (tau1 + d)),
               list(hinf = min(xx), A1 = diff(range(xx)) / 2, A2 = diff(range(xx)) / 2, tau1 = 20, d = 80),
               c(30, 0, 0, 3, 5), c(220, 200, 200, 300, 900), list(xx = xx, tt = tt)) else NULL
    spec <- list(mono = list(f = .kin_f$off_mono, lo = c(30, 0, 5), hi = c(220, 200, 900)),
                 extended = list(f = .kin_f$off_ext, lo = c(30, 0, 0, 3, 5), hi = c(220, 200, 200, 300, 900)))
  } else {
    dfv <- max(2, min(n / 5, df_per_min * diff(range(tt)) / 60 + 2))
    fit <- tryCatch(smooth.spline(tt, xx, df = dfv), error = function(e) NULL)
    if (!is.null(fit)) { out$trend[i] <- predict(fit, tt)$y; out$model <- "spline"; out$ok <- TRUE }
    return(out)
  }
  cand <- Filter(Negate(is.null), list(mono = f1, extended = f2))
  if (!length(cand)) return(out)
  if (model == "auto_ar1") {
    ar <- lapply(setNames(names(cand), names(cand)), function(nm)
      .fit_ar1(spec[[nm]]$f, unname(coef(cand[[nm]])), spec[[nm]]$lo, spec[[nm]]$hi, tt, xx))
    ar <- ar[!vapply(ar, is.null, logical(1))]     # names stay attached to their own fits
    if (length(ar)) {
      best <- names(ar)[which.min(sapply(ar, `[[`, "aicc"))]
      a <- ar[[best]]; nm <- c(names(coef(cand[[best]])), "phi")
      out$trend[i] <- a$trend; out$model <- best; out$ok <- TRUE; out$phi <- a$phi; out$ar1_fallback <- FALSE
      out$fit <- cand[[best]]
      # v3.5: identifiability is evaluated on the final AR(1) parameters, not on the OLS start
      out$ident <- .kin_ident_core(setNames(c(a$par, a$phi), nm), if (is.null(a$V)) NULL else `dimnames<-`(a$V, list(nm, nm)),
                                   setNames(a$lo, nm), setNames(a$hi, nm), approx_se = TRUE)
      return(out)
    }
    out$ar1_fallback <- TRUE      # v3.5: AR(1) refit failed for every candidate; OLS trend returned and flagged
  }
  best <- names(cand)[which.min(sapply(cand, aicc, n = n))]
  out$trend[i] <- fitted(cand[[best]]); out$model <- best; out$ok <- TRUE; out$fit <- cand[[best]]
  out$ident <- .kin_ident(cand[[best]], spec[[best]])
  out
}

# Identifiability of the kinetic time constant(s) of a fitted trend (v3.4). A time-constant
# parameter within 0.5% of its search range from a bound, a relative standard error of a time
# constant (tau; or tau1 and tau2 = tau1 + d for the bi-exponential, by the delta method) above
# max_rel_se, or a standard error that cannot be computed makes the fit not identifiable.
# v3.5: for AR(1) fits the check uses the final AR(1) parameters with an approximate
# (Hessian-based) covariance, and an AR(1) coefficient at its search bound also fails.
.kin_ident <- function(fit, sp, max_rel_se = 0.5) {
  cf <- coef(fit)
  .kin_ident_core(cf, tryCatch(vcov(fit), error = function(e) NULL), setNames(sp$lo, names(cf)), setNames(sp$hi, names(cf)), max_rel_se)
}
.kin_ident_core <- function(cf, V, lo, hi, max_rel_se = 0.5, approx_se = FALSE) {
  sp <- list(lo = lo, hi = hi)
  tc <- intersect(names(cf), c("tau", "tau1", "d"))
  at_b <- sapply(tc, function(k) { w <- sp$hi[[k]] - sp$lo[[k]]; cf[[k]] - sp$lo[[k]] < 0.005 * w || sp$hi[[k]] - cf[[k]] < 0.005 * w })
  phi_b <- "phi" %in% names(cf) && { w <- hi[["phi"]] - lo[["phi"]]; cf[["phi"]] - lo[["phi"]] < 0.005 * w || hi[["phi"]] - cf[["phi"]] < 0.005 * w }
  if (!is.null(V) && any(!is.finite(diag(V)[tc]) | diag(V)[tc] < 0)) V <- NULL
  # relative SE of each time constant: tau (mono) or tau1 and tau2 = tau1 + d (bi-exponential), by the delta method
  rse <- if (is.null(V) || any(!is.finite(diag(V)[tc]))) setNames(rep(NA_real_, 1 + ("d" %in% tc)), if ("d" %in% tc) c("tau1", "tau2") else tc[1])
         else if ("d" %in% tc) c(tau1 = sqrt(V["tau1", "tau1"]) / cf[["tau1"]],
                                tau2 = sqrt(V["tau1", "tau1"] + V["d", "d"] + 2 * V["tau1", "d"]) / (cf[["tau1"]] + cf[["d"]]))
         else setNames(sqrt(V[tc[1], tc[1]]) / cf[[tc[1]]], tc[1])
  reason <- if (any(at_b)) sprintf("time constant at search bound (%s)", paste(tc[at_b], collapse = ", ")) else
            if (phi_b) "AR(1) coefficient at search bound" else
            if (any(!is.finite(rse))) "standard error of the time constant not available" else
            if (any(rse > max_rel_se)) sprintf("time constant imprecise (%srelative SE %.2f > %.2f)", if (approx_se) "approximate " else "", max(rse), max_rel_se) else "ok"
  list(identified = reason == "ok", reason = reason, tau = unname(cf[tc[1]]), rel_se = unname(rse[1]), at_bound = any(at_b) || phi_b,
       approx_se = approx_se)
}

# HR features from the mono-exponential model (fixed feature definitions for
# the decision engine), aligned to input rows.
fit_hr_kinetics <- function(t, hr, phase = NULL, ex_label = "exercise", rec_label = "recovery") {
  n_all <- length(hr)
  if (is.null(phase)) phase <- ifelse(t <= 180, ex_label, rec_label)
  out <- list(ok_on = FALSE, ok_off = FALSE, fitted = rep(NA_real_, n_all), t = t)
  ie <- which(phase == ex_label & is.finite(t) & is.finite(hr))
  ir <- which(phase == rec_label & is.finite(t) & is.finite(hr))
  if (length(ie) >= 20) {
    on <- trend_phase(t[ie], hr[ie], "hr_on", model = "mono")
    if (on$ok) { out$ok_on <- TRUE; out$fitted[ie] <- on$trend
      cf <- coef(on$fit); out$tau_on <- unname(cf["tau"]); out$hr_base <- unname(cf["b"])
      out$tau_on_se <- tryCatch(summary(on$fit)$coefficients["tau", 2], error = function(e) NA) }
  }
  if (length(ir) >= 20) {
    off <- trend_phase(t[ir], hr[ir], "hr_off", model = "mono")
    if (off$ok) { out$ok_off <- TRUE; out$fitted[ir] <- off$trend
      cf <- coef(off$fit); out$tau_off <- unname(cf["tau"]); out$hr_inf <- unname(cf["hinf"])
      out$tau_off_se <- tryCatch(summary(off$fit)$coefficients["tau", 2], error = function(e) NA)
      # v3.6: same identifiability criterion as the temporal analysis (.kin_ident)
      out$tau_off_at_bound <- isTRUE(off$ident$at_bound)
      out$tau_off_rel_se <- off$ident$rel_se %||% (out$tau_off_se / out$tau_off) }
    if (length(ie)) {
      # v3.3: HRR60 is referenced to the cessation instant (end of the exercise phase rows,
      # valid or not); it is not computed if heart rate is missing within 3 s of either point
      t_stop <- max(t[which(phase == ex_label & is.finite(t))]); ok <- is.finite(t) & is.finite(hr)
      near <- function(tt) any(abs(t[ok] - tt) <= 3)
      h0  <- if (near(t_stop)) approx(t[ok], hr[ok], xout = t_stop, rule = 2)$y else NA_real_
      h60 <- if (max(t[ok]) >= t_stop + 60 && near(t_stop + 60)) approx(t[ok], hr[ok], xout = t_stop + 60)$y else NA_real_
      out$hrr60 <- h0 - h60; out$t_stop <- t_stop
    }
  }
  out$residual <- hr - out$fitted
  out
}

# Phase typing (v3.3). Kinetic models and the load check depend on what a phase is, not on
# an exact label. "rest" before exercise is a baseline, not an off-transient.
phase_kind <- function(label) {
  l <- tolower(as.character(label))
  ifelse(grepl("^(exercise|ex|work|bout|main|stage|load|interval|warm-?up|stairs?|ramp|incremental|peak)", l), "on",
         ifelse(grepl("^(recovery|rec|post|cool-?down)", l), "off", "other"))
}

# Phase roles for the decision engine (v3.4). The engine compares a main exercise bout and
# the recovery that follows it across sessions, so it accepts only explicit labels; a phase
# called "rest" is a baseline, not a recovery. Phase typing for kinetics (phase_kind) is broader.
ES_EX_LABELS  <- c("exercise", "ex", "work", "bout", "main")
ES_REC_LABELS <- c("recovery", "rec", "post", "post-exercise", "cool-down", "cooldown")
phase_role <- function(label) {
  l <- tolower(trimws(as.character(label)))
  ifelse(l %in% ES_EX_LABELS, "exercise", ifelse(l %in% ES_REC_LABELS, "recovery", "other"))
}

# Phase-wise trend for any signal, aligned to rows. HR exercise/recovery phases use
# kinetic models (AICc-selected by default); other phases/signals use a spline.
signal_trend <- function(df, sig, model = "auto") {
  ph <- if ("phase" %in% names(df)) df$phase else rep("all", nrow(df))
  tr <- rep(NA_real_, nrow(df))
  for (p in unique(ph)) {
    i <- which(ph == p)
    type <- if (sig == "hr_bpm" && phase_kind(p) == "on") "hr_on" else
            if (sig == "hr_bpm" && phase_kind(p) == "off") "hr_off" else "spline"
    r <- trend_phase(df$time_s[i], df[[sig]][i], type, model = model)
    if (!r$ok && type != "spline") r <- trend_phase(df$time_s[i], df[[sig]][i], "spline")
    tr[i] <- r$trend
  }
  tr
}

# Regular sampling check. Temporal estimators assume an ordered, regular grid.
# Short gaps (<= max_gap s) are linearly interpolated; longer gaps or >10%
# interpolated samples make the series ineligible (NULL with a reason).
regularize <- function(t, x, max_gap = 3, max_interp = 0.10) {
  ok <- is.finite(t) & is.finite(x); t <- t[ok]; x <- x[ok]
  if (length(t) < 10) return(list(ok = FALSE, reason = "fewer than 10 valid samples"))
  o <- order(t); t <- t[o]; x <- x[o]
  if (any(duplicated(t))) { x <- tapply(x, t, mean); t <- as.numeric(names(x)); x <- as.numeric(x) }
  dt <- median(diff(t)); gaps <- diff(t)
  if (max(gaps) > max_gap + 1e-9 && max(gaps) > dt * 1.5)
    return(list(ok = FALSE, reason = sprintf("gap of %.1f s exceeds %.0f s", max(gaps), max_gap)))
  grid <- seq(t[1], t[length(t)], by = dt)
  xi <- approx(t, x, xout = grid)$y
  interp <- !sapply(grid, function(g) any(abs(t - g) < dt / 4))
  frac <- mean(interp)
  if (frac > max_interp) return(list(ok = FALSE, reason = sprintf("%.0f%% of grid interpolated", 100 * frac)))
  list(ok = TRUE, t = grid, x = xi, dt = dt, frac_interp = frac, interp = interp)
}

# Load-change detector (v3.2). Temporal analysis of a phase assumes a single, stable
# external load. A sustained step in power inside the phase produces a second kinetic
# response that a one-phase trend cannot absorb (Study 3, "transition"). The detector
# smooths power with a running median, then searches by binary segmentation (depth 2)
# for the split that maximises the difference in segment means, each segment lasting
# at least min_dur s. A relative change > rel flags the phase. rel = 0.10 lies above the 99th
# percentile (0.09) of the statistic under stable load with a 9% fatigue decline (Study 3c,
# calibration seeds); operating characteristics are reported on independent seeds.
detect_load_changes <- function(t, power, min_dur = 20, rel = 0.10, win = 11, skip = 10, min_abs = 5, min_coverage = 0.90) {
  ok <- is.finite(t) & is.finite(power)
  # v3.4: power must cover the phase; absence of a detected change is not evidence of stability
  coverage <- if (length(t)) mean(ok) else 0
  if (coverage < min_coverage)
    return(list(ok = FALSE, change = NA, coverage = coverage, reason = sprintf("power covers %.0f%% of the phase (< %.0f%%)", 100 * coverage, 100 * min_coverage)))
  if (sum(ok) < 10 || diff(range(t[ok])) < 2 * min_dur + skip)
    return(list(ok = FALSE, change = NA, coverage = coverage, reason = "power record too short"))
  t <- t[ok]; p <- power[ok]; o <- order(t); t <- t[o]; p <- p[o]
  keep <- t >= t[1] + skip; t <- t[keep]; p <- p[keep]
  dt <- median(diff(t)); kw <- max(3, 2 * floor(round(win / dt) / 2) + 1)    # v3.3: window in seconds, any sampling rate
  sm <- stats::runmed(p, k = min(kw, 2 * floor((length(p) - 1) / 2) + 1), endrule = "median")
  best <- NULL
  seg <- function(a, b, depth) {
    idx <- a:b; tt <- t[idx]
    cand <- which(tt - tt[1] >= min_dur & tt[length(tt)] - tt >= min_dur)
    if (!length(cand)) return(invisible())
    cs <- cumsum(sm[idx]); n <- length(idx)
    m1 <- cs[cand] / cand; m2 <- (cs[n] - cs[cand]) / (n - cand)
    d <- abs(m2 - m1) / pmax(1, pmin(abs(m1), abs(m2)))
    j <- which.max(d)
    if (is.null(best) || d[j] > best$rel) best <<- list(rel = d[j], t_change = tt[cand[j]], from = m1[j], to = m2[j])
    if (depth > 1) { seg(a, a + cand[j] - 1, depth - 1); seg(a + cand[j], b, depth - 1) }
  }
  seg(1, length(p), 2)
  if (is.null(best)) return(list(ok = TRUE, change = FALSE, rel_change = 0, t_change = NA_real_, coverage = coverage))
  # v3.3: a change must also exceed min_abs watts, so near-zero power (recovery) is not flagged
  list(ok = TRUE, change = best$rel > rel && abs(best$to - best$from) > min_abs, rel_change = best$rel, t_change = best$t_change,
       from = best$from, to = best$to, coverage = coverage)
}

# Residual preparation for ONE phase. Every temporal display and estimator in the app and in
# the analyses goes through this function, so that no module bypasses the sampling check,
# the load check or the phase-wise decomposition.
# v3.4: three levels of eligibility.
#   descriptive  (ok)          residual computed and displayable: regular sampling, enough
#                              samples, a trend could be estimated, no load change detected.
#   inferential  (inferential) surrogate tests and excess z are computed: in addition, the
#                              trend is the designated model for the phase type (no spline
#                              fallback for a failed kinetic fit), the kinetic time constant
#                              is identifiable, and load stability could be assessed.
#   decision     (temporal_value)  residual DFA of the exercise phase enters research mode
#                              only if the phase is inferentially eligible.
# Load provenance (v3.5), per phase:
#   "no change detected"             power covers >= 90% of the phase and no change is detected
#   "change detected"                temporal analysis refused (phase segmentation required)
#   "protocol-defined constant load" power absent or incomplete, and the phase is declared
#                                    constant by protocol (argument load_declared, or a data
#                                    column load_protocol equal to "constant" on every row of
#                                    the phase); inferential, reported with that caveat
#   "insufficient power coverage"    power covers < 90% of the phase, not declared: descriptive
#   "not assessable"                 no power channel (or record too short), not declared: descriptive
# A measured result takes precedence over a declaration: a declaration cannot override a
# detected change. check_load = FALSE (simulations, where load is constant by design) treats
# every phase as protocol-defined unless power is measured.
ES_TEMPORAL_MODEL <- "mono"   # chosen by the rule prespecified in Study 3 (results/study3_choice.txt)
ES_LOAD_LABELS <- c(stable = "no change detected", change = "change detected", protocol = "protocol-defined constant load",
                     coverage = "insufficient power coverage", unknown = "not assessable")
.load_declared <- function(df, i, phase, load_declared) {
  phase %in% load_declared ||
    ("load_protocol" %in% names(df) && length(i) && all(tolower(trimws(as.character(df$load_protocol[i]))) %in% c("constant", "true", "1")))
}
prepare_residual <- function(df, sig, phase, model = ES_TEMPORAL_MODEL, check_load = TRUE, min_n = 60,
                             load_declared = character(0), max_rel_se = 0.5) {
  ph_all <- if ("phase" %in% names(df)) df$phase else rep("all", nrow(df))
  i <- which(ph_all == phase)
  load_status <- ES_LOAD_LABELS[["unknown"]]; load_reason <- "no power channel"; coverage <- NA_real_
  fail <- function(reason, n = 0) list(ok = FALSE, inferential = FALSE, reason = reason, n = n, phase = phase, sig = sig,
                                       load_status = load_status, load_coverage = coverage)
  if (!sig %in% names(df) || !length(i)) return(fail("signal or phase not present"))
  declared <- !check_load || .load_declared(df, i, phase, load_declared)
  if ("power_w" %in% names(df)) {
    lc <- detect_load_changes(df$time_s[i], df$power_w[i]); coverage <- lc$coverage %||% NA_real_
    if (isTRUE(lc$ok)) { load_status <- ES_LOAD_LABELS[[if (isTRUE(lc$change)) "change" else "stable"]]; load_reason <- "ok" }
    else { load_reason <- lc$reason
           if (is.finite(coverage) && coverage < 0.90) load_status <- ES_LOAD_LABELS[["coverage"]] }
    if (check_load && isTRUE(lc$change))
      return(fail(sprintf("Temporal analysis unavailable: load change of %.0f%% at t = %.0f s; phase segmentation required",
                          100 * lc$rel_change, lc$t_change), length(i)))
  }
  if (declared && load_status %in% ES_LOAD_LABELS[c("unknown", "coverage")]) load_status <- ES_LOAD_LABELS[["protocol"]]
  reg <- regularize(df$time_s[i], df[[sig]][i])
  if (!reg$ok) return(fail(reg$reason))
  n <- length(reg$x); if (n < min_n) return(fail(sprintf("n = %d < %d", n, min_n), n))
  type <- if (sig == "hr_bpm" && phase_kind(phase) == "on") "hr_on" else
          if (sig == "hr_bpm" && phase_kind(phase) == "off") "hr_off" else "spline"
  dec <- trend_phase(reg$t, reg$x, type, model = model); fallback <- FALSE
  if (!dec$ok && type != "spline") { dec <- trend_phase(reg$t, reg$x, "spline"); fallback <- TRUE }
  if (!dec$ok) return(fail("trend not estimable", n))
  ident <- if (type == "spline") list(identified = TRUE, reason = "ok", tau = NA_real_, rel_se = NA_real_, at_bound = FALSE)
           else if (fallback) list(identified = FALSE, reason = "kinetic fit failed; spline trend shown for description only", tau = NA_real_, rel_se = NA_real_, at_bound = NA)
           else dec$ident %||% list(identified = FALSE, reason = "identifiability not available", tau = NA_real_, rel_se = NA_real_, at_bound = NA)
  if (type != "spline" && !fallback && is.finite(ident$rel_se) && ident$identified && ident$rel_se > max_rel_se)
    ident <- modifyList(ident, list(identified = FALSE, reason = sprintf("time constant imprecise (relative SE %.2f > %.2f)", ident$rel_se, max_rel_se)))
  load_ok <- load_status %in% ES_LOAD_LABELS[c("stable", "protocol")] || (!check_load && load_status == ES_LOAD_LABELS[["change"]])
  ar1_fb <- isTRUE(dec$ar1_fallback)
  why_not <- c(if (!ident$identified) paste("Kinetic fit not identifiable:", ident$reason),
               if (ar1_fb) "AR(1) refit failed; OLS trend shown",
               if (!load_ok) paste0("Load stability not established (", load_status, "): ", load_reason))
  qc <- if (length(why_not)) paste0(paste(why_not, collapse = "; "), "; descriptive only") else
        if (reg$frac_interp > 0) sprintf("%.0f%% interpolated", 100 * reg$frac_interp) else "ok"
  if (check_load && load_status == ES_LOAD_LABELS[["protocol"]]) qc <- paste0(qc, "; load constant by protocol declaration, not measured")
  list(ok = TRUE, inferential = !length(why_not), reason = qc,
       n = n, phase = phase, sig = sig, type = type, t = reg$t, x = reg$x, trend = dec$trend,
       res = reg$x - dec$trend, model = dec$model, model_arg = model, frac_interp = reg$frac_interp,
       interp = reg$interp, load_status = load_status, load_coverage = coverage,
       identified = ident$identified, tau = ident$tau, tau_rel_se = ident$rel_se, tau_at_bound = ident$at_bound,
       spline_fallback = fallback, ar1_fallback = ar1_fb, ident_approx = isTRUE(ident$approx_se))
}

# ------------------------------------------------------------------------------
# 6. Surrogates and the magnitude-matched null
# ------------------------------------------------------------------------------
# IAAFT surrogates (v3.3). Iterates until the rank order stops changing or max_iter is
# reached, and returns diagnostics as attributes: iterations, converged, relative error
# of the Fourier amplitudes (excluding the mean) and the largest absolute error of the
# autocorrelation at lags 1-5. variant = "amplitude" (default) returns the series with
# the exact amplitude distribution and an approximate spectrum; variant = "spectrum"
# returns the last spectrum-matched series (exact spectrum, approximate distribution).
iaaft <- function(x, max_iter = 1000, variant = c("amplitude", "spectrum")) {
  variant <- match.arg(variant)
  x <- as.numeric(x); n <- length(x); xs <- sort(x); amp <- Mod(fft(x))
  s <- sample(x); rk_old <- integer(0); it <- 0L; conv <- FALSE; sp <- s
  while (it < max_iter) {
    it <- it + 1L
    S <- fft(s); sp <- Re(fft(amp * exp(1i * Arg(S)), inverse = TRUE)) / n
    rk <- rank(sp, ties.method = "first"); s <- xs[rk]
    if (length(rk_old) && identical(rk, rk_old)) { conv <- TRUE; break }
    rk_old <- rk
  }
  out <- if (variant == "amplitude") s else sp
  a2 <- Mod(fft(out)); k <- 2:n
  acf_err <- max(abs(acf(out, lag.max = 5, plot = FALSE)$acf[-1] - acf(x, lag.max = 5, plot = FALSE)$acf[-1]))
  structure(out, iterations = it, converged = conv,
            spec_err = sqrt(sum((a2[k] - amp[k])^2) / sum(amp[k]^2)), acf_err = acf_err)
}

# Parametric linear null (v3.4; used in Study 5). Gaussianize by rank, fit an AR model by
# AIC (order <= 10), simulate it and give the simulated series the observed amplitudes by
# rank. Linear Gaussian dependence passed through a static monotone transform is the null.
param_surrogate <- function(x, order_max = 10) {
  n <- length(x); z <- qnorm(rank(x, ties.method = "first") / (n + 1))
  fit <- ar(z, aic = TRUE, order.max = order_max)
  y <- if (fit$order > 0) as.numeric(arima.sim(list(ar = fit$ar), n, sd = sqrt(fit$var.pred))) else rnorm(n)
  sort(x)[rank(y, ties.method = "first")]
}
ES_NULLS <- list(iaaft = function(x) iaaft(x), iaaft_spectrum = function(x) iaaft(x, variant = "spectrum"),
                  parametric = function(x) param_surrogate(x))
# Higher-order structure of a residual against one or several linear nulls (programmatic).
# Returns one row per metric and null with the observed value, null mean and SD and the
# two-sided Monte Carlo p. A claim of structure beyond linear dependence should require
# agreement across nulls, including the parametric one (Study 5).
nonlinear_test <- function(x, metrics = c("SampEn", "PE", "DET"), nulls = names(ES_NULLS), nsurr = 39, seed = 1) {
  set.seed(seed); x <- finite(x)
  do.call(rbind, lapply(nulls, function(nl) {
    S <- replicate(nsurr, ES_NULLS[[nl]](x), simplify = FALSE)
    do.call(rbind, lapply(metrics, function(mt) { f <- ES_METRICS[[mt]]; obs <- f(x); nul <- sapply(S, f)
      data.frame(null = nl, metric = mt, value = obs, null_mean = mean(nul, na.rm = TRUE), null_sd = sd(nul, na.rm = TRUE),
                 p = mc_p(obs, nul), stringsAsFactors = FALSE) }))
  }))
}

ES_METRICS <- list(
  SampEn = function(x) as.numeric(sampen(x)),
  PE     = function(x) as.numeric(pe(x)),
  DFA    = function(x) as.numeric(dfa(x)),
  DET    = function(x) { r <- rqa(x); if (is.null(r)) NA_real_ else r$DET },
  ACF1   = function(x) { x <- x[is.finite(x)]; if (length(x) < 10) NA_real_ else acf(x, lag.max = 1, plot = FALSE)$acf[2] }
)

# Monte Carlo two-sided p-value (observation counted with the surrogates):
#   p = min(1, 2 * min(1 + #{null <= obs}, 1 + #{null >= obs}) / (B + 1))
mc_p <- function(obs, null) {
  null <- finite(null); if (!is.finite(obs) || length(null) < 5) return(NA_real_)
  B <- length(null)
  min(1, 2 * min(1 + sum(null <= obs), 1 + sum(null >= obs)) / (B + 1))
}
rank_p <- mc_p

# Residual temporal structure, conditional on the fitted model (v3.1; renamed v3.4).
#   Phase residual e = x - trend. Null: the fitted trajectory plus a residual whose order is
#   exchangeable (the residual amplitude distribution is kept). Rejection says that the
#   residual order departs from that null; it does not identify the source of the dependence. Each surrogate is trend + permuted residual and,
#   with null = "refit" (default), is decomposed again by the same pipeline before
#   the metric is computed, so that fitting effects are present under the null.
#   Returns raw metric, residual metric, null mean/SD, excess z (effect size) and
#   Monte Carlo p. Phases that fail the sampling check return NA with a reason.
temporal_information <- function(df, sig, phases = NULL, metrics = names(ES_METRICS),
                                 nsurr = 39, min_n = 60, seed = 1, null = c("refit", "shuffle"),
                                 model = ES_TEMPORAL_MODEL, check_load = TRUE, load_declared = character(0), min_valid = 0.90) {
  null <- match.arg(null)
  if (!sig %in% names(df)) return(NULL)
  ph_all <- if ("phase" %in% names(df)) df$phase else rep("all", nrow(df))
  phases <- phases %||% unique(ph_all)
  set.seed(seed)
  do.call(rbind, lapply(phases, function(p) {
    pr <- prepare_residual(df, sig, p, model = model, check_load = check_load, min_n = min_n, load_declared = load_declared)
    if (!pr$ok) return(data.frame(phase = p, metric = metrics, n = pr$n, raw = NA_real_, residual = NA_real_,
                                  null_mean = NA_real_, null_sd = NA_real_, z_excess = NA_real_, p = NA_real_,
                                  model = NA_character_, qc = pr$reason, load_status = pr$load_status,
                                  load_coverage = pr$load_coverage %||% NA_real_, descriptive = FALSE, inferential = FALSE, n_surr_valid = NA_integer_, n_metric_valid = NA_integer_, stringsAsFactors = FALSE))
    res <- pr$res; trend <- pr$trend
    # v3.4: a phase that is only descriptively eligible gets raw and residual metrics, no test
    if (!pr$inferential) return(do.call(rbind, lapply(metrics, function(mt) {
      f <- ES_METRICS[[mt]]
      data.frame(phase = p, metric = mt, n = pr$n, raw = f(pr$x), residual = f(res), null_mean = NA_real_, null_sd = NA_real_,
                 z_excess = NA_real_, p = NA_real_, model = pr$model, qc = pr$reason, load_status = pr$load_status,
                 load_coverage = pr$load_coverage, descriptive = TRUE, inferential = FALSE, n_surr_valid = NA_integer_, n_metric_valid = NA_integer_, stringsAsFactors = FALSE) })))
    redecomp <- function(e) {
      if (null == "shuffle") return(e)
      y <- trend + e
      # v3.3: surrogates reproduce the interpolation of the observed series, so that structure
      # created by filling gaps is present in the null as well as in the data
      if (any(pr$interp)) y[pr$interp] <- approx(pr$t[!pr$interp], y[!pr$interp], xout = pr$t[pr$interp], rule = 2)$y
      # v3.5: a surrogate whose refit fails (or, for AR(1), falls back to OLS) is excluded and
      # counted; it is never replaced by a spline decomposition. Non-identifiable refits are
      # kept, because dropping them would condition the null on a property of the surrogate.
      d2 <- trend_phase(pr$t, y, pr$type, model = model)
      if (!d2$ok || isTRUE(d2$ar1_fallback)) return(rep(NA_real_, length(e)))
      y - d2$trend
    }
    surr <- replicate(nsurr, redecomp(sample(res)), simplify = FALSE)
    valid <- vapply(surr, function(e) all(is.finite(e)), logical(1)); n_valid <- sum(valid)
    enough <- n_valid >= ceiling(min_valid * nsurr)
    qc <- if (enough) pr$reason else sprintf("%s; only %d of %d surrogate refits succeeded (< %.0f%%): no test", pr$reason, n_valid, nsurr, 100 * min_valid)
    do.call(rbind, lapply(metrics, function(mt) {
      f <- ES_METRICS[[mt]]
      raw <- f(pr$x); obs <- f(res)
      nul <- sapply(surr[valid], f)
      # v3.6: validity is also required per metric (a refit can succeed and a metric still fail);
      # p uses the number of finite surrogate values, so its resolution is 2 / (n_metric_valid + 1)
      nmv <- sum(is.finite(nul)); enough <- enough && nmv >= ceiling(min_valid * nsurr)
      mu <- if (enough) mean(nul, na.rm = TRUE) else NA_real_; sdn <- if (enough) sd(nul, na.rm = TRUE) else NA_real_
      data.frame(phase = p, metric = mt, n = pr$n, raw = raw, residual = obs, null_mean = mu, null_sd = sdn,
                 z_excess = if (is.finite(sdn) && sdn > 0) (obs - mu) / sdn else NA_real_,
                 p = if (enough) mc_p(obs, nul) else NA_real_, model = pr$model, qc = qc, load_status = pr$load_status,
                 load_coverage = pr$load_coverage, descriptive = TRUE, inferential = enough, n_surr_valid = n_valid, n_metric_valid = nmv,
                 stringsAsFactors = FALSE)
    }))
  }))
}



# ------------------------------------------------------------------------------
# 7. Conventional descriptors
# ------------------------------------------------------------------------------
safe_cv <- function(x) {
  x <- finite(x); if (length(x) < 2 || abs(mean(x)) < 1e-6) return(NA_real_)
  sd(x) / abs(mean(x)) * 100
}

# Session feature vector used by the decision engine
session_features <- function(df) {
  # v3.6: the engine requires explicit phase labels; without a phase column no role is assigned
  ph <- if ("phase" %in% names(df)) df$phase else rep(NA_character_, nrow(df))
  role <- phase_role(ph); ex <- role == "exercise"; rec <- role == "recovery"
  hr <- if ("hr_bpm" %in% names(df)) df$hr_bpm else rep(NA_real_, nrow(df))
  k <- if (sum(is.finite(hr)) > 40) fit_hr_kinetics(df$time_s, hr, ifelse(ex, "exercise", ifelse(rec, "recovery", "other"))) else list()
  rpe_col <- intersect(c("rpe_cr10", "rpe"), names(df))[1]
  pw <- if ("power_w" %in% names(df)) df$power_w[ex] else NA
  gaps <- if (sum(is.finite(df$time_s)) > 1) diff(sort(df$time_s[is.finite(hr)])) else NA
  # v3.5: the engine compares ONE contiguous exercise bout followed by its recovery. Roles are
  # read in time order (other phases ignored); several bouts, a recovery before the bout, or
  # interleaved phases are not supported and make the session ineligible.
  # v3.6: other phases (e.g. a baseline) may precede the bout or follow the recovery, but not
  # separate them; exercise - rest - exercise - recovery is therefore refused.
  o <- order(df$time_s); runs <- rle(role[o])$values
  core <- runs; if (length(core) && core[1] == "other") core <- core[-1]
  if (length(core) && core[length(core)] == "other") core <- core[-length(core)]
  structure_ok <- identical(core, c("exercise", "recovery"))
  # v3.5: end-of-exercise RPE must be recorded within the last 30 s of the exercise phase
  rpe_end <- NA_real_; rpe_timing_ok <- NA
  if (!is.na(rpe_col) && any(ex)) {
    j <- which(ex & is.finite(df[[rpe_col]]) & is.finite(df$time_s))
    if (length(j)) { jl <- j[which.max(df$time_s[j])]; t_end <- max(df$time_s[ex], na.rm = TRUE)
      rpe_timing_ok <- df$time_s[jl] >= t_end - 30; if (rpe_timing_ok) rpe_end <- df[[rpe_col]][jl] }
  }
  list(
    hr_peak   = if (any(ex & is.finite(hr))) max(hr[ex], na.rm = TRUE) else NA_real_,
    hr_mean   = if (any(ex & is.finite(hr))) mean(hr[ex], na.rm = TRUE) else NA_real_,
    power_mean = if (length(finite(pw))) mean(pw, na.rm = TRUE) else NA_real_,
    hr_per_w  = if (length(finite(pw)) && mean(pw, na.rm = TRUE) > 1) mean(hr[ex], na.rm = TRUE) / mean(pw, na.rm = TRUE) else NA_real_,
    rpe_end   = rpe_end,
    hrr60     = k$hrr60 %||% NA_real_,
    tau_on    = k$tau_on %||% NA_real_,
    tau_off   = k$tau_off %||% NA_real_,
    tau_off_se = k$tau_off_se %||% NA_real_,
    tau_off_rel_se = k$tau_off_rel_se %||% NA_real_,
    tau_off_at_bound = isTRUE(k$tau_off_at_bound),
    completeness = if (length(hr)) mean(is.finite(hr)) else 0,
    max_gap_s = if (length(finite(gaps))) max(gaps, na.rm = TRUE) else NA_real_,
    rec_duration = if (any(rec)) diff(range(df$time_s[rec])) else 0,
    ex_duration = if (any(ex)) diff(range(df$time_s[ex])) else NA_real_,
    load_change = if ("power_w" %in% names(df) && any(ex)) isTRUE(detect_load_changes(df$time_s[ex], df$power_w[ex])$change) else NA,
    protocol  = if ("protocol_id" %in% names(df)) as.character(df$protocol_id[1]) else NA_character_,
    cv_hr_ex  = safe_cv(hr[ex]),
    phases_identified = any(ex) && any(rec),
    phase_structure_ok = structure_ok,
    rpe_timing_ok = rpe_timing_ok
  )
}

# ------------------------------------------------------------------------------
# 8. Decision-support engine (v3.1)
#    Layer 1  safety, data sufficiency, fit identifiability, plausibility
#    Layer 2  within-person robust deviations, counted by physiological DOMAIN
#             (recovery: HRR60, tau_off; load response: peak HR, HR/W; perception:
#             RPE), so that correlated features cannot count the same process twice
#    Layer 3  explanation: decision, reasons, per-feature reference and z
#    Temporal descriptors are displayed but enter the decision only in research mode.
# ------------------------------------------------------------------------------
ES_RULES <- list(
  k_min = 5,               # minimum comparable earlier values per critical feature
  z_crit = 2.0,            # adverse robust z threshold
  z_severe = 4.0,          # a single deviation this large counts as REDUCE
  min_completeness = 0.95,
  max_gap_s = 3,           # longest tolerated gap in HR samples
  min_rec_duration = 60,   # s of recovery needed for HRR60
  max_tau_rel_se = 0.5,    # recovery fit must be identifiable
  hrr60_screen = NULL,     # optional absolute screen (bpm); protocol-specific, off by default
  rpe_ceiling = 9,
  critical = c("hrr60", "tau_off", "rpe_end"),
  dir   = c(hrr60 = -1, tau_off = +1, rpe_end = +1, hr_peak = +1, hr_per_w = +1),
  delta = c(hrr60 = 3,  tau_off = 10, rpe_end = 0.5, hr_peak = 2,  hr_per_w = 0.02),
  domain = c(hrr60 = "recovery", tau_off = "recovery", hr_peak = "load response",
             hr_per_w = "load response", rpe_end = "perception"),
  plausible = list(hrr60 = c(-10, 120), tau_off = c(5, 600), hr_peak = c(60, 230), rpe_end = c(0, 10)),
  use_domains = TRUE, use_floors = TRUE, abstain = TRUE,
  use_temporal = FALSE,    # research mode: temporal flag counts as one extra domain
  tol_duration = 0.10,     # history comparability when no protocol_id: exercise duration within +-10%
  tol_power = 0.10,        #   and mean exercise power within +-10% (when power is recorded)
  temporal_floor = 0.11,   # residual DFA error floor = within-condition sampling SD at N = 181 (Study 2)
  temporal_z = 2.0
)

robust_z <- function(v, ref, delta) {
  ref <- finite(ref); if (!is.finite(v) || length(ref) < 2) return(NA_real_)
  (v - median(ref)) / max(1.4826 * mad(ref, constant = 1), delta)
}

# Layer-1 quality checks shared by the current session and the history filter (v3.2)
session_qc <- function(f, rules = ES_RULES) {
  r <- character(0)
  if (isFALSE(f$phases_identified)) r <- c(r, sprintf("Exercise and recovery phases not identified by label (exercise: %s; recovery: %s).",
                                                      paste(ES_EX_LABELS, collapse = ", "), paste(ES_REC_LABELS, collapse = ", ")))
  else if (isFALSE(f$phase_structure_ok)) r <- c(r, "Phase structure not supported: the engine requires one contiguous exercise bout followed by its recovery.")
  if (isFALSE(f$rpe_timing_ok)) r <- c(r, "End-of-exercise RPE not recorded within the last 30 s of the exercise phase.")
  miss <- rules$critical[!sapply(rules$critical, function(k) is.finite(f[[k]] %||% NA))]
  if (length(miss)) r <- c(r, paste0("Missing critical input(s): ", paste(miss, collapse = ", "), "."))
  if ((f$completeness %||% 0) < rules$min_completeness) r <- c(r, "Heart-rate completeness below threshold.")
  if (is.finite(f$max_gap_s %||% NA) && f$max_gap_s > rules$max_gap_s) r <- c(r, sprintf("Gap of %.0f s in heart-rate samples.", f$max_gap_s))
  if ((f$rec_duration %||% 0) < rules$min_rec_duration) r <- c(r, "Recovery window shorter than 60 s.")
  if (isTRUE(f$tau_off_at_bound) || (is.finite(f$tau_off_rel_se %||% NA) && f$tau_off_rel_se > rules$max_tau_rel_se))
    r <- c(r, "Recovery kinetics not identifiable (time constant at bound or imprecise).")
  else if (is.finite(f$tau_off %||% NA) && !is.finite(f$tau_off_rel_se %||% NA))
    r <- c(r, "Recovery kinetics: uncertainty of the time constant not available.")
  for (k in names(rules$plausible)) { v <- f[[k]] %||% NA
    if (is.finite(v) && (v < rules$plausible[[k]][1] || v > rules$plausible[[k]][2])) r <- c(r, sprintf("Implausible %s = %.1f.", k, v)) }
  r
}

# Comparable history (v3.2). Earlier sessions enter the reference only if they pass the
# same quality checks as the current session and are comparable in protocol: identical
# protocol_id when both sessions carry one; otherwise exercise duration and mean power
# within tolerance and a recovery window long enough for the recovery features.
# Index of eligible earlier sessions (v3.3): the single definition used for conventional,
# kinetic and temporal references in the app and in Study 4.
eligible_history <- function(current, history, rules = ES_RULES) {
  if (!length(history)) return(logical(0))
  keep <- comparable_history(current, history, rules)
  vapply(history, function(h) any(vapply(keep, identical, logical(1), h)), logical(1))
}
comparable_history <- function(current, history, rules = ES_RULES) {
  if (!length(history)) return(history)
  history <- Filter(function(h) !length(session_qc(h, rules)), history)
  pc <- current$protocol %||% NA
  Filter(function(h) {
    ph <- h$protocol %||% NA
    if (!is.na(pc) && !is.na(ph)) return(identical(as.character(ph), as.character(pc)))
    dc <- current$ex_duration %||% NA; dh <- h$ex_duration %||% NA
    if (!is.finite(dc) || !is.finite(dh) || abs(dh / dc - 1) > rules$tol_duration) return(FALSE)
    pwc <- current$power_mean %||% NA; pwh <- h$power_mean %||% NA
    if (is.finite(pwc) && is.finite(pwh) && pwc > 1 && abs(pwh / pwc - 1) > rules$tol_power) return(FALSE)
    if (is.finite(pwc) != is.finite(pwh)) return(FALSE)
    (h$rec_duration %||% 0) >= rules$min_rec_duration
  }, history)
}

# Temporal descriptor and research-mode flag (v3.2). One definition, used by the app and
# by Study 4: residual DFA of the exercise phase after the prespecified decomposition,
# compared with the person's own earlier values by a robust z with an error floor.
# v3.6: state of a phase in the interface, with the same criterion as the paper: a phase
# departs from the null when at least one metric has Monte Carlo p <= 0.05 (exploratory,
# uncorrected across metrics); z is a standardized distance and does not decide the state.
temporal_zone <- function(tt) {
  if (is.null(tt) || !nrow(tt)) return("n/a")
  if (all(!is.finite(tt$p))) return(if (any(is.finite(tt$residual))) "descriptive only" else "n/a")
  if (any(is.finite(tt$p) & tt$p <= 0.05)) "departs from null" else "no evidence"
}
temporal_value <- function(df, model = ES_TEMPORAL_MODEL) {
  ph <- if ("phase" %in% names(df)) unique(df$phase[phase_role(df$phase) == "exercise"])[1] else NA
  if (is.na(ph)) return(structure(NA_real_, reason = "no exercise phase identified"))
  pr <- prepare_residual(df, "hr_bpm", ph, model = model)
  if (!pr$ok || !pr$inferential) return(structure(NA_real_, reason = pr$reason))   # v3.4: decision use needs inferential eligibility
  structure(as.numeric(dfa(pr$res)), reason = pr$reason)
}
temporal_flag <- function(value, history_values, rules = ES_RULES) {
  hv <- finite(history_values)
  if (!is.finite(value)) return(list(flag = NA, z = NA_real_, reason = attr(value, "reason") %||% "temporal descriptor unavailable"))
  if (length(hv) < rules$k_min) return(list(flag = NA, z = NA_real_, reason = sprintf("fewer than %d earlier temporal values", rules$k_min)))
  z <- robust_z(value, hv, rules$temporal_floor)
  list(flag = abs(z) > rules$temporal_z, z = z, reason = "ok")
}

es_decide <- function(current, history = list(), ctx = list(), rules = ES_RULES) {
  reasons <- character(0)
  feats <- names(rules$dir)
  history <- comparable_history(current, history, rules)
  H <- if (length(history)) do.call(rbind, lapply(history, function(h) as.data.frame(lapply(h[feats], function(v) v %||% NA_real_)))) else NULL
  delta <- if (isTRUE(rules$use_floors)) rules$delta else rules$delta * 0
  tab <- data.frame(feature = feats, domain = unname(rules$domain[feats]),
                    value = sapply(feats, function(f) current[[f]] %||% NA_real_),
                    ref_median = sapply(feats, function(f) if (is.null(H)) NA else median(finite(H[[f]]))),
                    n_ref = sapply(feats, function(f) if (is.null(H)) 0L else length(finite(H[[f]]))),
                    stringsAsFactors = FALSE)
  tab$z <- sapply(feats, function(f) if (is.null(H)) NA else robust_z(current[[f]] %||% NA, H[[f]], delta[[f]]))
  tab$z_adverse <- tab$z * rules$dir[tab$feature]
  tab$flag <- is.finite(tab$z_adverse) & tab$z_adverse > rules$z_crit
  rownames(tab) <- NULL
  out <- function(dec, r) list(decision = dec, reasons = r, table = tab, n_ref = if (is.null(H)) 0 else nrow(H))

  # Layer 1: safety, data sufficiency, identifiability, plausibility
  if (isTRUE(ctx$symptoms) || isTRUE(ctx$clinical_restriction))
    return(out("REVIEW", "Symptoms or clinical restriction reported: professional review before any dose change."))
  if (isTRUE(rules$abstain)) {
    reasons <- c(reasons, session_qc(current, rules))
    if (length(reasons)) return(out("ABSTAIN", c(reasons, "No automated recommendation; check the record or repeat a comparable session.")))
  }
  if (!is.null(rules$hrr60_screen) && is.finite(current$hrr60 %||% NA) && current$hrr60 < rules$hrr60_screen)
    return(out("REVIEW", sprintf("HRR60 = %.0f bpm is below the configured screen of %s bpm.", current$hrr60, rules$hrr60_screen)))
  if (is.finite(current$rpe_end %||% NA) && current$rpe_end >= rules$rpe_ceiling)
    reasons <- c(reasons, "End-of-exercise RPE at or above ceiling.")

  # Layer 2: within-person reference
  nref_crit <- tab$n_ref[tab$feature %in% rules$critical]
  if (is.null(H) || any(nref_crit < rules$k_min))
    return(out("MAINTAIN", c(reasons, sprintf("Fewer than %d comparable earlier values for at least one critical feature; progression is not supported automatically.", rules$k_min))))
  flagged <- tab[tab$flag, ]
  n_flag <- if (isTRUE(rules$use_domains)) length(unique(flagged$domain)) else nrow(flagged)
  if (nrow(flagged)) reasons <- c(reasons, paste0("Adverse deviation from own reference: ",
                                  paste(sprintf("%s (z = %.1f)", flagged$feature, flagged$z_adverse), collapse = "; "),
                                  if (isTRUE(rules$use_domains)) sprintf(" [%d domain(s)]", n_flag) else "", "."))
  if (isTRUE(rules$use_temporal) && isTRUE(ctx$temporal_flag)) {
    n_flag <- n_flag + 1; reasons <- c(reasons, "Research mode: temporal organisation outside own reference.")
  }
  if (isTRUE(rules$use_temporal) && !isTRUE(ctx$temporal_flag) && !isFALSE(ctx$temporal_flag))
    reasons <- c(reasons, "Research mode: temporal flag could not be computed for this session.")
  rpe_hi <- any(grepl("RPE at or above", reasons))
  severe <- any(tab$z_adverse >= rules$z_severe, na.rm = TRUE)
  if (severe) reasons <- c(reasons, sprintf("At least one deviation reaches the severe threshold (z \u2265 %.0f).", rules$z_severe))
  decision <- if (n_flag >= 2 || severe) "REDUCE" else if (n_flag == 1 || rpe_hi) "MAINTAIN" else "PROGRESS"
  # v3.3: safety screen has three states. TRUE = symptoms reported (REVIEW above);
  # FALSE = no symptoms confirmed; NULL/NA = not assessed, which blocks progression.
  if (decision == "PROGRESS" && !isFALSE(ctx$symptoms)) {
    decision <- "MAINTAIN"
    reasons <- c(reasons, "No adverse deviation detected relative to the personal reference, but the safety screen was not completed: progression requires confirmation that no symptoms or restrictions are present.")
  } else if (decision == "PROGRESS")
    reasons <- c(reasons, "No adverse deviation detected relative to the personal reference; progression may be considered by the practitioner.")
  out(decision, reasons)
}

# ------------------------------------------------------------------------------
# 9. Back-compatible wrappers used by the app
# ------------------------------------------------------------------------------
safe_se  <- function(x, m = 2, r_mult = 0.2, ...) suppressWarnings(as.numeric(sampen(x, m = m, r = r_mult)))
safe_pe  <- function(x, order = 3, delay = 1) as.numeric(pe(x, m = order, tau = delay))
safe_dfa <- function(x, ...) as.numeric(dfa(x, ...))
rqa_det  <- function(x, m = 3, ...) { r <- rqa(x, m = m); if (is.null(r)) NA_real_ else round(100 * r$DET, 1) }

build_warehouse <- function() {
  do.call(rbind, lapply(CASES, function(cs) {
    df <- SESSION_DATA[[cs$label]]; ex <- df[df$phase == "exercise", ]
    f <- session_features(df)
    data.frame(id = cs$id, label = cs$label, complexity = cs$complexity,
               SampEn = round(safe_se(ex$hr_bpm), 3), PE = round(safe_pe(ex$hr_bpm), 3),
               DFA_alpha = round(safe_dfa(ex$hr_bpm), 3),
               CV_HR = round(safe_cv(ex$hr_bpm), 1), CV_Power = round(safe_cv(ex$power_w), 1),
               HR_rest = round(mean(ex$hr_bpm[1:10]), 0), HR_peak = round(max(ex$hr_bpm), 0),
               HR_rec60 = round(f$hrr60, 0), Power_peak = round(max(ex$power_w), 0),
               stringsAsFactors = FALSE)
  }))
}
WAREHOUSE <- suppressWarnings(build_warehouse())

# Higuchi fractal dimension (Higuchi 1988): mean curve length L(k) over k = 1..kmax; D is minus the slope of
# log L(k) on log k. About 1 for a smooth line, 1.5 for a random walk, 2 for uncorrelated noise. For self-affine
# fBm-like signals D is about 2 - H, so it overlaps with DFA and is reported as a secondary reading.
higuchi_fd <- function(x, kmax = 8) {
  x <- x[is.finite(x)]; N <- length(x); if (N < 10 * kmax) return(NA_real_)
  Lk <- sapply(1:kmax, function(k) mean(sapply(1:k, function(m) { i <- seq(m, N, by = k); n <- length(i) - 1
    if (n < 1) return(NA_real_); sum(abs(diff(x[i]))) * (N - 1) / (n * k) / k }), na.rm = TRUE))
  ok <- is.finite(Lk) & Lk > 0; if (sum(ok) < 3) return(NA_real_)
  -unname(coef(lm(log(Lk[ok]) ~ log((1:kmax)[ok])))[2])
}
