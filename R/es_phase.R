# =============================================================================
# ExerciseSignal 1.0 - sessions read by phase.
# A session file has time_s and at least one physiological signal (hr_bpm, rr_ms, smo2_*); a phase column, when present,
# marks baseline, exercise blocks, rests and recovery; without it, the periods are found from HR (auto_phases, es_load.R).
# Sessions are read by phase, in
# fixed windows, and compared between conditions at one tolerance. Uses es_core.R (dfa, sampen_report, higuchi_fd).
# =============================================================================
ES_PH_RULES <- list(win = 300, min_win = 120, roll_win = 180, roll_step = 30, hrr_s = 60, pk_s = 5, kmax = 8)

# Phase names -> kind. Baseline: names containing "baseline". Rest: names starting with rest or end_ between blocks.
# Recovery: the last block when it is named end, recovery or post. Single-sample markers are kept as rest.
session_phase_kind <- function(nm, last = FALSE) {   # role of a block in a session (not the kinetic phase_kind of es_core.R)
  nm <- tolower(nm)
  if (grepl("baseline", nm)) return("baseline")
  if (last && grepl("^(end|recovery|post)", nm)) return("recovery")
  if (grepl("^(rest|end_|end$|recovery|pause|break)", nm)) return("rest")
  "exercise"
}
read_phase_session <- function(raw, name = "session", rr_filter = TRUE, auto_periods = TRUE) {
  nm <- names(raw); low <- tolower(nm)
  if (!"time_s" %in% low) stop("a time_s column is needed")
  g <- function(k) if (k %in% low) raw[[nm[match(k, low)]]] else NULL
  t <- as.numeric(g("time_s")); o <- order(t); raw <- raw[o, , drop = FALSE]; t <- t[o]
  sm <- nm[grepl("^smo2", low)]; th <- nm[grepl("^thb", low)]
  df <- data.frame(time_s = t, hr_bpm = as.numeric(g("hr_bpm") %||% NA), rr_ms = as.numeric(g("rr_ms") %||% NA))
  df$rr_ms[!(df$rr_ms > 250 & df$rr_ms < 2000)] <- NA
  # RR artefacts: values more than 20% from the running median of 11 samples are replaced by linear interpolation
  rr_fix <- 0; ok <- is.finite(df$rr_ms)
  if (rr_filter && sum(ok) >= 30) { med <- rep(NA_real_, nrow(df)); med[ok] <- runmed(df$rr_ms[ok], 11, endrule = "median"); bad <- ok & abs(df$rr_ms - med) / med > 0.2
    rr_fix <- sum(bad) / sum(ok); df$rr_ms[bad] <- NA; i <- which(is.finite(df$rr_ms)); df$rr_ms <- approx(i, df$rr_ms[i], seq_len(nrow(df)), rule = 1)$y }
  lab <- function(x, pre) { s <- sub(paste0("^", pre, "_?"), "", tolower(x)); s <- sub("_pct$", "", s); ifelse(nzchar(s), s, pre) }
  for (k in seq_along(sm)) df[[paste0("smo2_", lab(sm[k], "smo2"))]] <- as.numeric(raw[[sm[k]]])
  for (k in seq_along(th)) df[[paste0("thb_", lab(th[k], "thb"))]] <- as.numeric(raw[[th[k]]])
  auto <- FALSE
  ph <- if (!is.null(g("phase"))) as.character(g("phase")) else {
    a <- if (auto_periods && exists("auto_phases") && sum(is.finite(df$hr_bpm)) >= 300) auto_phases(df$hr_bpm, df$time_s) else NULL
    if (!is.null(a)) { auto <- TRUE; a } else rep("record", nrow(df)) }
  ph[is.na(ph) | !nzchar(ph)] <- "record"
  sid <- if (!is.null(g("segment_id"))) as.character(g("segment_id")) else ph
  r <- rle(paste(sid, ph)); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  blocks <- data.frame(block = seq_along(s), phase = ph[s], i0 = s, i1 = e, t0 = t[s], t1 = t[e], dur_s = t[e] - t[s] + 1, stringsAsFactors = FALSE)
  blocks$kind <- mapply(session_phase_kind, blocks$phase, seq_len(nrow(blocks)) == nrow(blocks))
  if (all(blocks$phase == "record")) blocks$kind <- "exercise"
  df$block <- rep(blocks$block, r$lengths); df$kind <- rep(blocks$kind, r$lengths); df$phase <- ph
  attr(df, "blocks") <- blocks; attr(df, "smo2") <- grep("^smo2_", names(df), value = TRUE); attr(df, "thb") <- grep("^thb_", names(df), value = TRUE)
  attr(df, "name") <- name; attr(df, "rr_corrected") <- rr_fix; attr(df, "auto_periods") <- auto; df
}
has_sig <- function(x) !is.null(x) && sum(is.finite(x)) >= 30
mean5 <- function(x) as.numeric(stats::filter(x, rep(1 / ES_PH_RULES$pk_s, ES_PH_RULES$pk_s), sides = 2))
sensor_label <- function(col) { s <- sub("^(smo2|thb)_", "", col); c(sensor1 = "sensor 1", sensor2 = "sensor 2", bf = "BF", da = "DA")[s] %|na|% s }
`%|na|%` <- function(a, b) ifelse(is.na(a), b, a)

# Fixed windows for the systems readings: last 300 s of baseline, last 300 s of the strength part (blocks before the first
# exercise block of at least 300 s), last 300 s of each long exercise block, first 300 s of recovery.
phase_windows <- function(df) {
  b <- attr(df, "blocks"); W <- list(); n <- nrow(df)
  add <- function(lab, i0, i1, kind) { i0 <- max(1, i0); i1 <- min(n, i1)
    if (i1 - i0 + 1 >= ES_PH_RULES$min_win) W[[length(W) + 1]] <<- data.frame(window = lab, kind = kind, i0 = i0, i1 = i1, n = i1 - i0 + 1) }
  if (all(b$phase == "record")) { add("Whole record", 1, n, "exercise"); return(do.call(rbind, W)) }
  bb <- b[b$kind == "baseline", ]; if (nrow(bb)) { i1 <- max(bb$i1); add("Baseline", i1 - ES_PH_RULES$win + 1, i1, "baseline") }
  ex <- b[b$kind == "exercise", ]
  if (nrow(ex)) {
    long <- ex[ex$dur_s >= ES_PH_RULES$win, ]; first_long <- if (nrow(long)) min(long$i0) else Inf
    st <- ex[ex$i0 < first_long & ex$dur_s < ES_PH_RULES$win, ]
    if (nrow(st)) { i0 <- min(st$i0); i1 <- min(first_long - 1, max(b$i1[b$i0 <= max(st$i1) & b$kind != "recovery"]))
      add("Resistance (end)", max(i0, i1 - ES_PH_RULES$win + 1), i1, "exercise") }
    for (k in seq_len(nrow(long))) add(paste0(if (grepl("^bout_", long$phase[k])) "Long bout" else tools::toTitleCase(long$phase[k]), " (end)"), long$i1[k] - ES_PH_RULES$win + 1, long$i1[k], "exercise")
  }
  rc <- b[b$kind == "recovery", ]; if (nrow(rc)) add("Recovery", rc$i0[1], rc$i0[1] + ES_PH_RULES$win - 1, "recovery")
  if (!length(W)) add("Whole record", 1, n, "exercise")
  do.call(rbind, W)
}
detr <- function(x) { i <- seq_along(x); ok <- is.finite(x); if (sum(ok) < 10) return(x); x - predict(lm(x ~ i, subset = ok), newdata = data.frame(i = i)) }
# Readings of one window: detrended SD, similar continuation at a tolerance in units, DFA alpha1 (4-16 s), Higuchi FD.
win_read <- function(x, tol) {
  x <- x[is.finite(x)]; if (length(x) < ES_PH_RULES$min_win) return(c(n = length(x), SD = NA, Continuation = NA, SampEn = NA, A = NA, B = NA, ContRel = NA, DFA_a1 = NA, FD = NA))
  d <- detr(x); q <- sampen_report(d, tol); qr <- sampen_report(d, 0.2 * sd(d))   # qr: tolerance relative to this window (order with the size removed)
  c(n = length(x), SD = sd(d), Continuation = 100 * q$continuation, SampEn = q$value, A = q$A, B = q$B, ContRel = 100 * qr$continuation,
    DFA_a1 = as.numeric(dfa(x, smin = 4, smax = 16, k = 8)), FD = higuchi_fd(d, ES_PH_RULES$kmax))
}
# Common tolerance: 0.2 x SD of the detrended baseline window (or of the first window) of the reference session(s)
phase_tol <- function(dfs, sig = "hr_bpm") {
  v <- vapply(dfs, function(df) { w <- phase_windows(df); x <- df[[sig]][w$i0[1]:w$i1[1]]; if (sum(is.finite(x)) < ES_PH_RULES$min_win) NA_real_ else sd(detr(x[is.finite(x)])) }, numeric(1))
  if (any(is.finite(v))) 0.2 * median(v, na.rm = TRUE) else NA_real_
}
phase_systems <- function(df, tol = NULL) {
  w <- phase_windows(df); sigs <- c(HR = "hr_bpm", RR = "rr_ms")[c(has_sig(df$hr_bpm), has_sig(df$rr_ms))]
  do.call(rbind, lapply(names(sigs), function(s) { tl <- (tol %||% list())[[s]] %||% phase_tol(list(df), sigs[[s]])
    do.call(rbind, lapply(seq_len(nrow(w)), function(k) data.frame(signal = s, window = w$window[k], kind = w$kind[k], t0_min = df$time_s[w$i0[k]] / 60,
      tol = tl, t(win_read(df[[sigs[[s]]]][w$i0[k]:w$i1[k]], tl)), check.names = FALSE))) }))
}
# Conventional readings: what is in the file, nothing else
phase_conventional <- function(df) {
  b <- attr(df, "blocks"); hr <- df$hr_bpm; out <- list(duration_min = (max(df$time_s) - min(df$time_s) + 1) / 60,
    n_ex = sum(b$kind == "exercise"), ex_min = sum(b$dur_s[b$kind == "exercise"]) / 60, exercises = unique(b$phase[b$kind == "exercise"]))
  ib <- which(df$kind == "baseline"); ie <- which(df$kind == "exercise"); ir <- which(df$kind == "rest"); ic <- which(df$kind == "recovery")
  tailn <- function(i, k) if (length(i)) tail(i, k) else integer(0)
  if (has_sig(hr)) {
    out$hr_base <- mean(hr[tailn(ib, 120)], na.rm = TRUE); out$hr_ex <- mean(hr[ie], na.rm = TRUE); out$hr_ex_sd <- sd(hr[ie], na.rm = TRUE)
    out$hr_rest <- mean(hr[ir], na.rm = TRUE); out$hr_peak <- suppressWarnings(max(mean5(hr), na.rm = TRUE))
    # HR at cessation = highest 5 s mean from 5 s before to 15 s after the end of exercise (after a resistance set HR keeps rising for a few seconds)
    hpk <- function(i_end) suppressWarnings(max(mean5(hr)[max(1, i_end - 5):min(nrow(df), i_end + 15)], na.rm = TRUE))
    if (length(ic) && length(ie)) { i_end <- max(ie); h0 <- hpk(i_end); j <- ic[1] + ES_PH_RULES$hrr_s - 1
      out$hrr60 <- if (j + 2 <= nrow(df)) h0 - mean(hr[(j - 2):(j + 2)], na.rm = TRUE) else NA_real_ }
    # HR drop 60 s into each rest that follows an exercise block, first and last
    dr <- sapply(which(b$kind == "exercise"), function(k) { if (k == nrow(b) || !b$kind[k + 1] %in% c("rest", "recovery") || b$dur_s[k + 1] < 62) return(NA)
      h0 <- hpk(b$i1[k]); j <- b$i0[k + 1] + 59; h0 - mean(hr[(j - 2):(j + 2)], na.rm = TRUE) })
    dr <- dr[is.finite(dr)]; if (length(dr) >= 2) { out$drop_first <- dr[1]; out$drop_last <- dr[length(dr)]; out$n_drop <- length(dr) }
  }
  if (has_sig(df$rr_ms)) { rr <- df$rr_ms
    rm <- function(i) { x <- rr[i]; x <- x[is.finite(x)]; if (length(x) < 60) NA_real_ else sqrt(mean(diff(x)^2)) }
    out$rmssd_base <- rm(tailn(ib, 300)); out$rmssd_rec <- if (length(ic)) rm(ic[seq_len(min(length(ic), 300))]) else NA_real_
    out$rr_base <- mean(rr[tailn(ib, 300)], na.rm = TRUE) }
  out$smo2 <- lapply(setNames(attr(df, "smo2"), attr(df, "smo2")), function(s) { x <- df[[s]]; if (!has_sig(x)) return(NULL)
    list(base = mean(x[tailn(ib, 120)], na.rm = TRUE), ex = mean(x[ie], na.rm = TRUE), min = suppressWarnings(min(mean5(x)[ie], na.rm = TRUE)),
         rest = mean(x[ir], na.rm = TRUE), rec = if (length(ic)) mean(x[tailn(ic, 60)], na.rm = TRUE) else NA_real_) })
  out$smo2 <- Filter(Negate(is.null), out$smo2)
  out$thb <- Filter(Negate(is.null), lapply(setNames(attr(df, "thb"), attr(df, "thb")), function(s) { x <- df[[s]]; if (!has_sig(x)) NULL else c(mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE)) }))
  out
}
phase_blocks_table <- function(df) {
  b <- attr(df, "blocks"); b <- b[b$dur_s > 1, ]
  d <- data.frame(Block = b$block, Phase = b$phase, Kind = b$kind, `Start (min)` = round(b$t0 / 60, 1), `Duration (s)` = b$dur_s, check.names = FALSE)
  if (has_sig(df$hr_bpm)) { d$`HR mean (bpm)` <- round(sapply(seq_len(nrow(b)), function(k) mean(df$hr_bpm[b$i0[k]:b$i1[k]], na.rm = TRUE)))
    d$`HR peak (bpm)` <- round(sapply(seq_len(nrow(b)), function(k) suppressWarnings(max(df$hr_bpm[b$i0[k]:b$i1[k]], na.rm = TRUE)))) }
  for (s in attr(df, "smo2")) if (has_sig(df[[s]])) d[[paste0("SmO2 ", sensor_label(s), " mean (%)")]] <- round(sapply(seq_len(nrow(b)), function(k) mean(df[[s]][b$i0[k]:b$i1[k]], na.rm = TRUE)), 1)
  d
}
analyse_phase_session <- function(df, tol = NULL) list(conv = phase_conventional(df), sys = phase_systems(df, tol), windows = phase_windows(df))

# Short comments that suggest what a value means. They describe; they do not grade.
comment_dfa <- function(a, sig = "HR") {
  if (!is.finite(a)) return("")
  s <- if (a >= 1.25) "slow wandering: fluctuations dominated by longer trends"
       else if (a >= 0.9) "persistent, 1/f-like: each fluctuation tends to be followed by one in the same direction"
       else if (a >= 0.6) "weakly correlated"
       else "close to uncorrelated: successive fluctuations nearly independent"
  paste0(s, if (sig == "RR") ". RR here is sampled at 1 Hz: the 0.75 reference of beat-to-beat threshold work does not apply" else ". 1 Hz HR is not the beat-to-beat \u03b11 of threshold studies")
}
comment_cont <- function(c, c_base = NA) {
  if (!is.finite(c)) return("too few matching patterns at this tolerance")
  if (!is.finite(c_base)) return(sprintf("%.0f%% of matching 2 s patterns still matched at the third second", c))
  d <- c - c_base; if (abs(d) < 5) "similar to baseline at the same tolerance"
  else if (d > 0) sprintf("%+.0f points against baseline: local patterns repeat more (more regular)", d)
  else sprintf("%+.0f points against baseline: local patterns repeat less (less predictable)", d)
}
comment_fd <- function(f) if (!is.finite(f)) "" else if (f >= 1.8) "rough, close to uncorrelated noise (2.0)" else if (f >= 1.4) "near a random walk (1.5): rough at short lags, wandering at longer ones" else "smooth, dominated by slower changes (toward 1.0)"

# -----------------------------------------------------------------------------
# Load, response and recovery of each repeated exercise
# Each exercise block is a perturbation. Response: cardiac cost = mean HR above the session baseline from the start of the
# block to 60 s after its end (bpm); SmO2 desaturation per sensor. Recovery: HR above baseline in the last 10 s of the
# following rest ("return level"). Repeatability of the recorded response: cross-sample entropy of the response (each
# segment relative to its own start) against the first repetition of the same exercise, at one tolerance in units.
# -----------------------------------------------------------------------------
ES_REP_RULES <- list(post = 60, thr = 0.20, min_first_cost = 5)
# Cross-sample entropy (m = 2) of two series at a tolerance in units: templates of x matched in y; counts returned
xsampen_report <- function(x, y, r, m = 2, min_A = 5) {
  x <- x[is.finite(x)]; y <- y[is.finite(y)]; if (min(length(x), length(y)) < m + 10 || !is.finite(r) || r <= 0) return(list(value = NA_real_, A = 0, B = 0))
  Ex <- embed(x, m + 1)[, (m + 1):1, drop = FALSE]; Ey <- embed(y, m + 1)[, (m + 1):1, drop = FALSE]; A <- B <- 0
  for (i in seq_len(nrow(Ex))) { d <- abs(Ey[, 1] - Ex[i, 1]); for (j in 2:m) d <- pmax(d, abs(Ey[, j] - Ex[i, j]))
    mB <- d <= r; B <- B + sum(mB); A <- A + sum(mB & abs(Ey[, m + 1] - Ex[i, m + 1]) <= r) }
  list(value = if (A >= min_A && B > 0) -log(A / B) else NA_real_, A = A, B = B)
}
phase_repetitions <- function(df, rules = ES_REP_RULES) {
  b <- attr(df, "blocks"); hr <- df$hr_bpm; n <- nrow(df); if (!has_sig(hr)) return(NULL)
  ib <- tail(which(df$kind == "baseline"), 120); base <- if (length(ib)) mean(hr[ib], na.rm = TRUE) else NA_real_
  if (!is.finite(base)) base <- unname(stats::quantile(hr, 0.05, na.rm = TRUE))
  ex <- which(b$kind == "exercise" & b$dur_s >= 10 & b$dur_s < ES_PH_RULES$win); if (length(ex) < 2) return(NULL)
  sm <- Filter(function(s) has_sig(df[[s]]), attr(df, "smo2")); m5 <- mean5(hr)
  seg <- function(k, x) { i <- b$i0[k]:min(n, b$i1[k] + rules$post); y <- x[i]; y - mean(y[1:3], na.rm = TRUE) }
  R <- do.call(rbind, lapply(ex, function(k) { i0 <- b$i0[k]; i1 <- b$i1[k]; w <- i0:min(n, i1 + rules$post)
    nxt <- if (k < nrow(b) && b$kind[k + 1] %in% c("rest", "recovery")) b$i1[k + 1] else min(n, i1 + rules$post)
    r <- data.frame(block = k, exercise = b$phase[k], t_min = b$t0[k] / 60, dur_s = b$dur_s[k], cost = mean(hr[w], na.rm = TRUE) - base,
                    peak = suppressWarnings(max(m5[i0:min(n, i1 + 15)], na.rm = TRUE)) - base, return_level = mean(hr[max(i1 + 1, nxt - 9):nxt], na.rm = TRUE) - base)
    for (s in sm) { x <- df[[s]]; pre <- mean(x[max(1, i0 - 10):max(1, i0 - 1)], na.rm = TRUE)
      r[[paste0(s, "_desat")]] <- pre - suppressWarnings(min(mean5(x)[i0:min(n, i1 + 10)], na.rm = TRUE)) }
    r }))
  R$rep <- ave(seq_len(nrow(R)), R$exercise, FUN = seq_along)
  first <- ave(R$cost, R$exercise, FUN = function(x) x[1]); typical <- mean(R$cost[R$rep == 1], na.rm = TRUE)
  # cost index: extra cost of this repetition over the first repetition of the same exercise, as a share of the typical
  # first-repetition cost of the session (robust to exercises whose own first cost is near zero)
  R$cost_index <- ifelse(R$rep >= 2, (R$cost - first) / typical, NA_real_)
  sigs <- c(HR = "hr_bpm", setNames(sm[1], "SmO2")); sigs <- sigs[!is.na(sigs)]
  for (s in names(sigs)) { x <- df[[sigs[[s]]]]; f1 <- R$block[R$rep == 1]
    tol <- 0.2 * stats::median(vapply(f1, function(k) sd(seg(k, x), na.rm = TRUE), numeric(1)), na.rm = TRUE)
    xs <- lapply(seq_len(nrow(R)), function(j) if (R$rep[j] < 2) list(value = NA_real_, A = NA, B = NA) else
      xsampen_report(seg(R$block[R$exercise == R$exercise[j] & R$rep == 1], x), seg(R$block[j], x), tol))
    au <- lapply(seq_len(nrow(R)), function(j) if (R$rep[j] != 1) list(value = NA_real_) else xsampen_report(seg(R$block[j], x), seg(R$block[j], x), tol))
    R[[paste0(s, "_xse")]] <- vapply(xs, `[[`, numeric(1), "value"); R[[paste0(s, "_se1")]] <- vapply(au, `[[`, numeric(1), "value"); attr(R, paste0(s, "_tol")) <- tol }
  attr(R, "base") <- base; attr(R, "typical") <- typical; R
}
# Perturbation point (retrospective): the first repetition that reaches thr and for which the median of it and every later
# repetition is also >= thr; single later repetitions may fall below thr. NA when no such repetition exists.
cost_point <- function(R, thr = ES_REP_RULES$thr) {
  if (is.null(R) || !any(R$rep >= 2)) return(NA_integer_); j2 <- which(R$rep >= 2 & is.finite(R$cost_index))
  for (j in j2) { after <- R$cost_index[j2[j2 >= j]]; if (R$cost_index[j] >= thr && length(after) >= 2 && stats::median(after) >= thr) return(j) }
  NA_integer_
}
# Around the point: return level, and the critical-slowing-down readings of the fluctuations (lag-1 autocorrelation and SD of
# detrended RR, and RR sample entropy at one tolerance) in the 300 s before and after it
cost_context <- function(df, R, j, tol_rr = NULL) {
  if (is.na(j)) return(NULL); i <- which.min(abs(df$time_s - R$t_min[j] * 60)); n <- nrow(df); out <- list(t_min = R$t_min[j], exercise = R$exercise[j])
  pre <- R[seq_len(j - 1), ]; post <- R[j:nrow(R), ]; out$return_pre <- mean(pre$return_level, na.rm = TRUE); out$return_post <- mean(post$return_level, na.rm = TRUE)
  out$cost_pre <- mean(pre$cost, na.rm = TRUE); out$cost_post <- mean(post$cost, na.rm = TRUE)
  rr <- df$rr_ms; if (has_sig(rr) && i > 300 && i + 299 <= n) {
    wr <- function(k) { x <- rr[k]; x <- x[is.finite(x)]; d <- detr(x); tl <- tol_rr %||% (0.2 * sd(d)); q <- sampen_report(d, tl)
      c(ar1 = stats::acf(d, lag.max = 1, plot = FALSE)$acf[2], sd = sd(d), se = q$value) }
    a <- wr((i - 300):(i - 1)); z <- wr(i:(i + 299)); out$ar1_pre <- a[["ar1"]]; out$ar1_post <- z[["ar1"]]; out$sd_pre <- a[["sd"]]; out$sd_post <- z[["sd"]]; out$se_pre <- a[["se"]]; out$se_post <- z[["se"]] }
  out
}
comment_cost <- function(ci) if (!is.finite(ci)) "" else if (ci >= 0.2) "costs clearly more than the first repetition" else if (ci <= -0.2) "costs clearly less than the first repetition" else "similar cost to the first repetition"
comment_xse <- function(x, a) if (!is.finite(x)) "too few matching patterns" else if (!is.finite(a)) sprintf("cross-SampEn %.2f", x) else if (x <= a * 1.15) "short patterns continue about as often as within the first response" else if (x <= a * 1.5) "short patterns continue less often than within the first response" else "few short patterns of the first response continue"
