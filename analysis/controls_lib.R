# Helpers shared by the control analyses (Studies L and M) and by the full-ACTES script.
# Requires R/es_core.R and R/es_signal.R to be sourced first.

# DFA alpha1 with the scale set used by the platform (8 log-spaced box sizes, 4-16 s: 4, 5, 6, 7, 9, 11, 13, 16).
# DFA-2 cannot use 4- and 5-sample boxes (a quadratic in 4 points leaves one degree of freedom), so it uses
# 6-16 s (6, 7, 8, 9, 11, 12, 14, 16); DFA-1 on the same 6-16 s set is reported to separate order from range.
A1   <- function(x) as.numeric(dfa(x, smin = 4, smax = 16, k = 8, order = 1))
A1_6 <- function(x) as.numeric(dfa(x, smin = 6, smax = 16, k = 8, order = 1))
A2_6 <- function(x) as.numeric(dfa(x, smin = 6, smax = 16, k = 8, order = 2))

# Smoothness-priors detrending (Tarvainen et al. 2002): z_stat = (I - (I + lambda^2 D2'D2)^-1) z, where D2 is the
# second-order difference matrix. Returns the detrended series (the trend is z - z_stat).
smoothness_priors <- function(z, lambda = 500) {
  z <- as.numeric(z); n <- length(z); if (n < 10) return(rep(NA_real_, n))
  if (requireNamespace("Matrix", quietly = TRUE)) {   # sparse (banded) system: same result, much faster
    D2 <- Matrix::bandSparse(n - 2, n, k = 0:2, diagonals = list(rep(1, n - 2), rep(-2, n - 2), rep(1, n - 2)))
    trend <- as.numeric(Matrix::solve(Matrix::Diagonal(n) + lambda^2 * Matrix::crossprod(D2), z))
  } else { D2 <- diff(diag(n), differences = 2); trend <- solve(diag(n) + lambda^2 * crossprod(D2), z) }
  z - trend
}

# DFA on several continuous segments: the profile is the cumulative sum of the series minus its overall mean,
# formed within each segment; boxes never cross a segment boundary; squared fluctuations are pooled across
# segments at each scale. Segments shorter than two boxes of a given size do not contribute at that size.
dfa_segments <- function(segs, smin = 4, smax = 16, k = 8, order = 1) {
  sc <- unique(round(exp(seq(log(smin), log(smax), length.out = k))))
  mu <- mean(unlist(segs))
  Fn <- sapply(sc, function(s) { f2 <- unlist(lapply(segs, function(x) .fluct(cumsum(x - mu), s, order))); if (!length(f2)) NA else sqrt(mean(f2)) })
  ok <- is.finite(Fn) & Fn > 0; if (sum(ok) < 4) return(NA_real_)
  unname(coef(lm(log(Fn[ok]) ~ log(sc[ok])))[2])
}
runs_of <- function(i) split(i, cumsum(c(TRUE, diff(i) != 1L)))

fill_power <- function(p) { i <- seq_along(p); if (any(!is.finite(p))) p <- approx(i[is.finite(p)], p[is.finite(p)], i, rule = 2)$y; p }
# Whole-record circular shift (the wrap joins the end of the record to its start).
shift_power <- function(p, frac) { p <- fill_power(p); k <- round(frac * length(p)); c(p[(k + 1):length(p)], p[seq_len(k)]) }
# Within-segment circular shift: each continuous stretch of observed HR is shifted on its own, so no sample of
# one segment's power is moved into another; seconds outside these stretches keep their (interpolated) power.
shift_power_within <- function(p, idx_runs, frac) { p <- fill_power(p)
  for (j in idx_runs) { if (length(j) < 3) next; k <- round(frac * length(j)); v <- p[j]; p[j] <- c(v[(k + 1):length(v)], v[seq_len(k)]) }
  p }

# Extended load-response model in the spirit of Mongin et al. (2020): the same asymmetric first-order filter of
# power, a gain that varies with the filtered load (x = b0 + G1*y + G2*y^2) and a shift of the equilibrium after
# the end of the last work bout (indicator c * post). Time constants by Nelder-Mead on the log scale (three starts,
# bounded 1-600 s), linear terms by least squares, same samples as load_model().
# With delays = c(0, 2, ..., 20) the model also estimates a pure delay (dead time) between power and the response
# (Hunt and Wang 2024): power is delayed by d seconds before filtering, and the d with the smallest RSS is kept.
load_model_ext <- function(df, seg, sig = "hr_bpm", quad = TRUE, post = TRUE, delays = 0) {
  if (length(delays) > 1) { fits <- lapply(delays, function(d) load_model_ext(df, seg, sig, quad, post, d))
    best <- fits[[which.min(sapply(fits, function(f) sum(f$residual[f$used]^2)))]]; return(best) }
  x <- df[[sig]]; p <- fill_power(df$power_w); if (delays > 0) p <- c(rep(p[1], delays), p[seq_len(length(p) - delays)])
  ok <- is.finite(x) & (df$time_s >= ES_SIG_RULES$skip_start | nrow(df) < 3 * ES_SIG_RULES$skip_start)
  last_w <- max(which(seg$segment == "work")); pst <- as.numeric(seq_along(x) > last_w)
  design <- function(y) { X <- cbind(1, y); if (quad) X <- cbind(X, (y / 100)^2); if (post && any(pst[ok] == 1) && any(pst[ok] == 0)) X <- cbind(X, pst); X }
  rss <- function(lt) { y <- .filt2(p, exp(lt[1]), exp(lt[2])); f <- lm.fit(design(y)[ok, , drop = FALSE], x[ok]); sum(f$residuals^2) }
  st <- lapply(list(log(c(20, 20)), log(c(30, 60)), log(c(10, 30))), function(s0) optim(s0, rss, method = "Nelder-Mead", control = list(maxit = 150, reltol = 1e-6)))
  o <- st[[which.min(sapply(st, `[[`, "value"))]]; tau <- pmin(pmax(exp(o$par), 1), 600); y <- .filt2(p, tau[1], tau[2])
  X <- design(y); b <- lm.fit(X[ok, , drop = FALSE], x[ok])$coefficients; b[!is.finite(b)] <- 0
  fitted <- as.numeric(X %*% b); res <- x - fitted
  list(residual = res, fitted = fitted, used = ok, tau = tau, coef = b, delay = delays, r2 = 1 - sum(res[ok]^2) / sum((x[ok] - mean(x[ok]))^2))
}
