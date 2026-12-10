# =============================================================================
# ExerciseSignal 1.0 - internal load of a test or session and its organisation in time.
# Conventional: Banister training impulse (TRIMP), from HR reserve, weighted 0.64 e^(1.92 x) for men (default) or
# 0.86 e^(1.67 x) for women (Morton et al. 1990). Organisation in time: load pulses (HR rises of at least 15 bpm that fall
# back by at least 10 bpm), their rate, the burstiness of the intervals between them (Goh and Barabasi 2008: -1 regular, 0 random,
# +1 clustered), how the pulses are spread over five equal parts of the session (normalised Shannon entropy, 1 = even)
# and how evenly the TRIMP is spread over the minutes of the session (normalised Shannon entropy).
# =============================================================================
# Sex of the athlete, used only for the TRIMP weighting. Sessions: declared in sessions/sessions.csv of the project database.
# Incremental tests: the protocol set the warm-up at 75 W for men and 50 W for women, so the median power of the warm-up
# (phase column, or the first 150 s with power) identifies the weighting. Tasks: not recorded, weighting for men.
session_sex <- function(file) {
  f <- es_data_dir("sessions", "sessions.csv"); if (!file.exists(f)) return("men")
  m <- utils::read.csv(f, stringsAsFactors = FALSE); s <- m$sex[match(basename(file), m$file)]
  if (length(s) == 1 && s %in% c("men", "women")) s else "men"
}
test_sex <- function(df) {
  p <- df$power_w; if (is.null(p)) return("men")
  w <- if (!is.null(df$phase) && any(df$phase %in% c("warm-up", "warmup"))) p[df$phase %in% c("warm-up", "warmup")] else utils::head(p[is.finite(p) & p > 0], 150)
  w <- w[is.finite(w) & w > 0]; if (!length(w)) return("men")
  if (stats::median(w) < 62.5) "women" else "men"
}
ES_LOAD_RULES <- list(rise = 15, fall = 10, min_gap = 20, bin_s = 60, parts = 5)
TRIMP_COEF <- list(men = c(a = 0.64, b = 1.92), women = c(a = 0.86, b = 1.67))
trimp_banister <- function(hr, hr_rest, hr_max, dt = 1, sex = "men") {
  if (!is.finite(hr_rest) || !is.finite(hr_max) || hr_max <= hr_rest) return(list(total = NA_real_, rate = rep(NA_real_, length(hr))))
  k <- TRIMP_COEF[[if (identical(tolower(if (is.null(sex)) "men" else sex), "women")) "women" else "men"]]
  x <- pmin(pmax((hr - hr_rest) / (hr_max - hr_rest), 0), 1); r <- x * k[["a"]] * exp(k[["b"]] * x) * dt / 60; r[!is.finite(r)] <- 0
  list(total = sum(r), rate = r)
}
# Load pulses: hysteresis on the 5 s mean HR. A pulse starts when HR exceeds the running minimum by `rise` bpm and ends when
# HR falls `fall` bpm below the running maximum; its time is the time of that maximum.
# attr(, "onset"): last time within 3 bpm of the running minimum before the rise; attr(, "end"): last time within 3 bpm of the peak.
load_pulses <- function(hr, t, rules = ES_LOAD_RULES) {
  h <- as.numeric(stats::filter(hr, rep(1 / 5, 5), sides = 2)); ok <- which(is.finite(h)); if (length(ok) < 60) return(structure(numeric(0), onset = numeric(0), end = numeric(0)))
  lo <- h[ok[1]]; tlo <- t[ok[1]]; hi <- -Inf; inp <- FALSE; tk <- NA; te <- NA; out <- numeric(0); on <- numeric(0); en <- numeric(0)
  keep <- function() if (!length(out) || tk - out[length(out)] >= rules$min_gap) { out <<- c(out, tk); on <<- c(on, tlo); en <<- c(en, te) }
  for (i in ok) { v <- h[i]
    if (!inp) { if (v <= lo) lo <- v; if (v <= lo + 3) tlo <- t[i]; if (v >= lo + rules$rise) { inp <- TRUE; hi <- v; tk <- t[i]; te <- t[i] } }
    else { if (v > hi) { hi <- v; tk <- t[i] }; if (v >= hi - 3) te <- t[i]
      if (v <= hi - rules$fall) { keep(); inp <- FALSE; lo <- v; tlo <- t[i] } } }
  if (inp && is.finite(tk)) keep()
  structure(out, onset = on, end = en)
}
# Periods found from HR when a session file has no phase column: baseline before the first effort, an exercise block
# from the onset of each pulse to the last second HR stayed within 3 bpm of its peak, rest between blocks and recovery after
# the last block.
auto_phases <- function(hr, t, rules = ES_LOAD_RULES) {
  pk <- load_pulses(hr, t, rules); on <- attr(pk, "onset"); en <- attr(pk, "end"); ph <- rep("rest", length(t))
  if (!length(pk)) return(NULL)
  # Baseline ends at the onset of the first effort, the first pulse peaking at least 30 bpm above the resting level
  # (5th percentile of the 5 s mean HR); smaller rises before it (settling, standing up) stay in the baseline.
  h5 <- as.numeric(stats::filter(hr, rep(1 / 5, 5), sides = 2)); rl <- stats::quantile(h5, 0.05, na.rm = TRUE)
  pv <- vapply(pk, function(x) max(h5[abs(t - x) <= 2], na.rm = TRUE), 0); k1 <- which(pv >= rl + 30)[1]
  if (is.na(k1)) return(NULL); keep <- seq_along(pk) >= k1; pk <- pk[keep]; on <- on[keep]; en <- en[keep]
  for (k in seq_along(pk)) ph[t >= on[k] & t <= en[k]] <- sprintf("bout_%02d", k)
  ph[t < on[1]] <- "baseline"; ph[t > en[length(en)]] <- "recovery"; ph
}
burstiness <- function(iv) { iv <- iv[is.finite(iv)]; if (length(iv) < 4) return(NA_real_); s <- sd(iv); m <- mean(iv); (s - m) / (s + m) }
load_organisation <- function(hr, t, hr_rest, hr_max, from = NULL, to = NULL, rules = ES_LOAD_RULES, sex = "men") {
  i <- seq_along(hr); if (!is.null(from)) i <- i[t[i] >= from]; if (!is.null(to)) i <- i[t[i] <= to]
  hr <- hr[i]; t <- t[i]; tr <- trimp_banister(hr, hr_rest, hr_max, sex = sex); dur <- (max(t) - min(t) + 1) / 60
  bins <- tapply(tr$rate, floor((t - min(t)) / rules$bin_s), sum); p <- bins / sum(bins); p <- p[p > 0]
  ent <- if (length(bins) >= 3 && sum(bins) > 0) -sum(p * log(p)) / log(length(bins)) else NA_real_
  pk <- as.numeric(load_pulses(hr, t, rules)); iv <- diff(pk)
  cnt <- tabulate(pmin(rules$parts, 1 + floor(rules$parts * (pk - min(t)) / (max(t) - min(t) + 1))), rules$parts); q <- cnt / sum(cnt); q <- q[q > 0]
  spread <- if (length(pk) >= 3) -sum(q * log(q)) / log(rules$parts) else NA_real_
  list(spread = spread, trimp = tr$total, trimp_min = tr$total / dur, duration_min = dur, hr_rest = hr_rest, hr_max = hr_max,
       n_pulses = length(pk), pulses_10min = 10 * length(pk) / dur, burstiness = burstiness(iv), evenness = ent, sex = sex, pulse_t = pk, cum = cumsum(tr$rate), t = t)
}
comment_burst <- function(b) if (!is.finite(b)) "too few pulses to describe their timing" else if (b <= -0.3) "regular alternation of effort and rest" else if (b < 0.1) "irregular, close to random timing" else "pulses clustered in bursts, with long gaps between clusters"
comment_spread <- function(s) if (!is.finite(s)) "" else if (s >= 0.9) "pulses spread over the whole session" else if (s >= 0.7) "pulses in most of the session" else "pulses concentrated in part of the session"
comment_even <- function(e) if (!is.finite(e)) "" else if (e >= 0.95) "internal load spread evenly over the session" else if (e >= 0.85) "load moderately concentrated in part of the session" else "load concentrated in a short part of the session"
