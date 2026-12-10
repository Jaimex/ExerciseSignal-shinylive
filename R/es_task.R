# ExerciseSignal 1.0.0 - tasks: short constrained exercise bouts (families x variations x people).
# A task file holds one bout: TIME ("hh:mm:ss ms"), HeartRate(bpm) and up to four SmO2 columns; decimal commas allowed;
# an optional "Stab_Mean" row carries the standing values measured before the bout.
# Families whose files start with a period of standing before the exercise are listed in tasks/families.csv
# (pre_exercise_s); that period is removed and its last 10 s kept as standing values.
task_families <- function(dir = es_data_dir("tasks")) { f <- file.path(dir, "families.csv"); if (!file.exists(f)) return(setNames(numeric(0), character(0)))
  d <- utils::read.csv(f, stringsAsFactors = FALSE); setNames(as.numeric(d$pre_exercise_s), d$family) }
task_read <- function(path, pre_s = NULL) {
  L <- readLines(path, warn = FALSE, encoding = "UTF-8"); L[1] <- sub("^\ufeff", "", L[1])
  hdr <- strsplit(L[1], ",")[[1]]
  rd <- utils::read.csv(text = L, header = TRUE, check.names = FALSE, colClasses = "character")
  num <- function(x) suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
  stab <- rd[grepl("^Stab", rd[[1]]), , drop = FALSE]; rd <- rd[grepl(":", rd[[1]]), , drop = FALSE]
  tt <- vapply(strsplit(rd[[1]], "[: ]"), function(p) sum(as.numeric(p[1:3]) * c(3600, 60, 1)) + as.numeric(p[4]) / 1000, 0)
  nm <- sub(" SmO2.*$", "", names(rd)[-(1:2)]); nm <- gsub("Tr\u00edcep", "Triceps", nm); nm <- sub("Tricep$", "Triceps", nm)
  out <- data.frame(t = tt - tt[1], hr = num(rd[[2]]))
  for (k in seq_along(nm)) out[[nm[k]]] <- num(rd[[k + 2]])
  base <- if (nrow(stab)) setNames(vapply(stab[1, -1], num, 0), c("hr", nm)) else NULL
  b <- basename(path); p <- strsplit(sub("\\.csv$", "", b), "_")[[1]]
  if (is.null(pre_s)) pre_s <- task_families(dirname(path))[p[1]]; pre_s <- if (length(pre_s) && is.finite(pre_s)) pre_s else 0
  if (pre_s > 0 && max(out$t) > pre_s + 30) { st <- out[out$t >= pre_s - 10 & out$t < pre_s, -1, drop = FALSE]; base <- c(base, setNames(colMeans(st, na.rm = TRUE), paste0("standing_", names(st))))
    out <- out[out$t >= pre_s, , drop = FALSE]; out$t <- out$t - pre_s }
  structure(out, family = p[1], person = p[2], variation = paste(p[-(1:2)], collapse = "_"), stab = base, muscles = nm, pre_s = pre_s)
}
# 1 s grid: mean of the samples in each second, linear interpolation of gaps up to 3 s
task_grid <- function(d) {
  s <- floor(d$t); g <- 0:max(s)
  cols <- setdiff(names(d), "t")
  out <- data.frame(t = g)
  for (cc in cols) { m <- tapply(d[[cc]], s, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))
    v <- rep(NA_real_, length(g)); v[as.integer(names(m)) + 1] <- m
    ok <- which(!is.na(v)); if (length(ok) >= 2) { iv <- stats::approx(ok, v[ok], seq_along(v), rule = 1)$y
      gap <- rle(is.na(v)); ends <- cumsum(gap$lengths); st <- ends - gap$lengths + 1
      for (i in which(gap$values & gap$lengths > 3)) iv[st[i]:ends[i]] <- NA; v <- iv }
    out[[cc]] <- v }
  attributes(out)[c("family", "person", "variation", "stab", "muscles", "pre_s")] <- attributes(d)[c("family", "person", "variation", "stab", "muscles", "pre_s")]
  out
}

# ---------------------------------------------------------------------------------------------------------------------
# Readings of one bout. Conventional: HR at the start (first 5 s), peak (5 s mean) and rise; time to half the rise; SmO2 at
# the start, minimum (5 s mean) and desaturation for each site; TRIMP (task_trimp). Systems view, chosen because a bout of
# 60-120 samples is too short for entropy or fractal measures but long enough to see how the parts of the response relate:
#   distribution  how the peak desaturations are shared over the sites (normalised Shannon entropy, 1 = every site reaches
#                 a similar peak desaturation, whenever each peak occurred) and the left-right asymmetry of each muscle
#                 pair (only when the pair desaturates by at least 10 percentage points on average);
#   coordination  how many temporal patterns describe the variation across the sites that desaturated at least 5
#                 percentage points: participation ratio of the eigenvalues of their correlation matrix, (sum l)^2 / sum l^2,
#                 from 1 (one dominant pattern, to which sites can contribute in opposite directions) to the number of sites
#                 (each varies independently);
#   timing        the time each signal takes to reach half of its own response (HR rise, desaturation of each site) and the
#                 spread of those times across heart and muscles;
#   stability     the change of HR over the last 30 s (bouts of at least 30 s): whether HR was still rising at the end.
ES_TASK_RULES <- list(start_s = 5, pk_s = 5, end_s = 30, min_desat_asym = 10, still_bpm = 3, still_pp = 3, min_desat_coord = 5, jump_pp = 20)
task_valid <- function(v) sum(is.finite(v)) >= 20 && stats::sd(v, na.rm = TRUE) > 0
roll_mean <- function(v, k) as.numeric(stats::filter(v, rep(1 / k, k), sides = 2))
end_change <- function(v, rules = ES_TASK_RULES) { n <- length(v); if (n - 1 < rules$end_s) return(NA_real_); i <- (n - rules$end_s):n; ok <- is.finite(v[i]); if (sum(ok) < 10) return(NA_real_)
  unname(stats::coef(stats::lm(v[i][ok] ~ i[ok]))[2]) * rules$end_s }
task_readings <- function(g, rules = ES_TASK_RULES) {
  m <- attr(g, "muscles"); n <- nrow(g); h5 <- roll_mean(g$hr, rules$pk_s)
  hr0 <- mean(g$hr[seq_len(min(n, rules$start_s))], na.rm = TRUE); pk <- suppressWarnings(max(h5, na.rm = TRUE)); rise <- pk - hr0
  t50 <- if (is.finite(rise) && rise > 0) which(h5 >= hr0 + rise / 2)[1] - 1 else NA_real_
  site <- do.call(rbind, lapply(m, function(s) { v <- g[[s]]; v[!(v >= 0 & v <= 100)] <- NA
    if (!task_valid(v)) return(data.frame(site = s, start = NA_real_, min = NA_real_, desat = NA_real_, t_min = NA_real_, t_half = NA_real_, end_change = NA_real_, max_jump = NA_real_))
    v5 <- roll_mean(v, rules$pk_s); s0 <- mean(v[seq_len(min(n, rules$start_s))], na.rm = TRUE); ds <- s0 - min(v5, na.rm = TRUE)
    th <- if (is.finite(ds) && ds > 0) which(v5 <= s0 - ds / 2)[1] - 1 else NA_real_
    # largest change between consecutive seconds: changes of 20 percentage points or more in one second exceed what muscle
    # oxygenation can do and point to the sensor (movement, loss of contact); the site is flagged, not removed
    data.frame(site = s, start = s0, min = min(v5, na.rm = TRUE), desat = ds, t_min = which.min(v5) - 1, t_half = th, end_change = end_change(v, rules),
               max_jump = suppressWarnings(max(abs(diff(v)), na.rm = TRUE))) }))
  d <- pmax(site$desat, 0); spread <- if (all(is.finite(d)) && length(d) >= 2 && sum(d) > 0) { q <- d / sum(d); q <- q[q > 0]; -sum(q * log(q)) / log(length(d)) } else NA_real_
  pair <- unique(sub("^(Left|Right) ", "", m)); asym <- vapply(pair, function(p) { L <- site$desat[site$site == paste("Left", p)]; R <- site$desat[site$site == paste("Right", p)]
    if (length(L) != 1 || length(R) != 1 || !is.finite(L) || !is.finite(R) || mean(c(L, R)) < rules$min_desat_asym) NA_real_ else (R - L) / mean(c(L, R)) }, 0)
  # coordination of the sites that took part (desaturation of at least min_desat_coord percentage points)
  part <- site$site[is.finite(site$desat) & site$desat >= rules$min_desat_coord]
  pr <- if (length(part) >= 2) { X <- vapply(part, function(s) { v <- g[[s]]; v[!(v >= 0 & v <= 100)] <- NA; roll_mean(v, rules$pk_s) }, numeric(n))
    X <- X[stats::complete.cases(X), , drop = FALSE]; if (nrow(X) >= 20 && all(apply(X, 2, stats::sd) > 0)) { l <- eigen(stats::cor(X), symmetric = TRUE, only.values = TRUE)$values; sum(l)^2 / sum(l^2) } else NA_real_ } else NA_real_
  # timing: half-response times of HR and of the sites that took part
  th <- c(HR = if (is.finite(rise) && rise >= rules$still_bpm) t50 else NA_real_, setNames(site$t_half[match(part, site$site)], part)); th <- th[is.finite(th)]
  list(family = attr(g, "family"), person = attr(g, "person"), variation = attr(g, "variation"), dur_s = n - 1,
       hr_start = hr0, hr_peak = pk, hr_rise = rise, hr_t50 = t50, hr_end_change = end_change(g$hr, rules),
       site = site, spread = spread, asym = asym, n_part = length(part), coord_pr = pr, t_half = th,
       timing_spread = if (length(th) >= 2) diff(range(th)) else NA_real_)
}
task_row <- function(r) { s <- r$site
  out <- data.frame(family = r$family, person = r$person, variation = r$variation, dur_s = r$dur_s, hr_start = r$hr_start, hr_peak = r$hr_peak, hr_rise = r$hr_rise,
                    hr_t50 = r$hr_t50, hr_end_change = r$hr_end_change, local_spread = r$spread,
                    coord_pr = if (is.null(r$coord_pr)) NA_real_ else r$coord_pr, timing_spread = if (is.null(r$timing_spread)) NA_real_ else r$timing_spread, stringsAsFactors = FALSE)
  for (k in seq_len(nrow(s))) { nm <- gsub(" ", "_", tolower(s$site[k])); out[[paste0("desat_", nm)]] <- s$desat[k]; out[[paste0("smo2end_", nm)]] <- s$end_change[k]
    if (!is.null(s$t_half)) out[[paste0("thalf_", nm)]] <- s$t_half[k] }
  out$max_jump <- if (!is.null(s$max_jump) && any(is.finite(s$max_jump))) max(s$max_jump, na.rm = TRUE) else NA_real_
  for (p in names(r$asym)) out[[paste0("asym_", tolower(p))]] <- r$asym[[p]]
  out }
# Ranking of the variations of a family across people: Kendall's coefficient of concordance W (0 = every person ranks the
# variations differently, 1 = every person ranks them in the same order), on people with all variations, plus the variation
# that produced the largest value for each person.
kendall_w <- function(M) { M <- M[stats::complete.cases(M), , drop = FALSE]; m <- nrow(M); k <- ncol(M); if (m < 3 || k < 3) return(list(W = NA_real_, n = m))
  rk <- t(apply(M, 1, rank)); S <- sum((colSums(rk) - m * (k + 1) / 2)^2); list(W = 12 * S / (m^2 * (k^3 - k)), n = m) }
task_concordance <- function(T, value) {
  w <- stats::reshape(T[, c("person", "variation", value)], idvar = "person", timevar = "variation", direction = "wide"); M <- as.matrix(w[, -1, drop = FALSE])
  colnames(M) <- sub(paste0("^", value, "\\."), "", colnames(M)); kw <- kendall_w(M)
  top <- apply(M, 1, function(x) if (all(!is.finite(x))) NA_character_ else colnames(M)[which.max(x)])
  list(W = kw$W, n = kw$n, top = table(factor(top, levels = colnames(M))), M = M, person = w$person) }
comment_spread_local <- function(s) if (!is.finite(s)) "not available (a site is missing)" else if (s >= 0.9) "similar peak desaturation across sites" else if (s >= 0.75) "larger peak desaturation at some sites" else "peak desaturation concentrated at one or two sites"
comment_asym <- function(a) if (!is.finite(a)) "not computed (small or missing desaturation)" else if (abs(a) < 0.2) "similar on both sides" else if (a > 0) "larger on the right" else "larger on the left"
comment_end <- function(x, unit = "bpm") if (!is.finite(x)) "not computed (bout shorter than 30 s)" else if (abs(x) < 3) "little change in the last 30 s" else if (x > 0) sprintf("still rising at the end (%+.0f %s in the last 30 s)", x, unit) else sprintf("still falling at the end (%+.0f %s in the last 30 s)", x, unit)
comment_coord <- function(pr, k) if (!is.finite(pr)) "not computed (fewer than two sites desaturated by 5 percentage points)" else if (pr <= 1.5) sprintf("one dominant temporal pattern accounted for most of the variation across the %d sites", k) else if (pr <= 2.5) "about two temporal patterns were needed to describe the variation across sites" else "the sites varied largely independently of each other"
comment_timing <- function(sp) if (!is.finite(sp)) "not computed (fewer than two signals responded)" else if (sp < 10) "heart and muscles reached half their response almost together" else if (sp <= 30) "the responses were staggered in time" else "the responses were widely staggered in time"
comment_w <- function(w) if (!is.finite(w)) "too few people with every variation" else if (w >= 0.7) "most people rank the variations in the same order" else if (w >= 0.4) "partial agreement between people" else "people rank the variations differently"
rbind_fill <- function(L) { nm <- unique(unlist(lapply(L, names)))
  do.call(rbind, lapply(L, function(d) { for (k in setdiff(nm, names(d))) d[[k]] <- NA; d[, nm] })) }
task_table <- function(R) { T <- rbind_fill(lapply(R, task_row))
  for (p in unique(sub("^desat_(left|right)_", "", grep("^desat_(left|right)_", names(T), value = TRUE)))) {
    T[[paste0("desat_", p)]] <- rowMeans(T[, paste0("desat_", c("left_", "right_"), p), drop = FALSE], na.rm = TRUE); T[[paste0("desat_", p)]][is.nan(T[[paste0("desat_", p)]])] <- NA }
  T }
# Measures offered when variations of a family are compared
task_measures <- function(T, systems = TRUE) { pr <- sub("^desat_", "", grep("^desat_[a-z]+$", names(T), value = TRUE)); pr <- pr[vapply(pr, function(p) any(is.finite(T[[paste0("desat_", p)]])), TRUE)]
  c(setNames("hr_rise", "HR rise (bpm)"), setNames("hr_peak", "HR peak (bpm)"), if ("trimp" %in% names(T)) setNames("trimp", "TRIMP of the bout (units)"),
    setNames(paste0("desat_", pr), paste0(tools::toTitleCase(pr), " desaturation, mean of both sides (pp)")),
    if (systems) c(setNames("local_spread", "Distribution: spread of peak desaturation across sites (0-1)"),
                   setNames("coord_pr", "Coordination: independent time courses of the sites (1 to 4)"),
                   setNames("timing_spread", "Timing: spread of half-response times, heart and sites (s)"),
                   setNames("hr_end_change", "Stability: HR change in the last 30 s (bpm)"))) }
# TRIMP of each bout. Without a test of maximal HR or a seated rest, the HR reserve of each person is taken from that person's
# own bouts: from the lowest HR at the start of any bout to the highest 5 s peak of any bout. TRIMP is therefore relative to
# the range each person reached in these tasks; it compares variations within a person and is not comparable with the TRIMP
# of a test or a session.
task_trimp <- function(G, T, sex = "men") {
  rest <- tapply(T$hr_start, T$person, min, na.rm = TRUE); mx <- tapply(T$hr_peak, T$person, max, na.rm = TRUE)
  out <- t(vapply(seq_along(G), function(k) { p <- T$person[k]; r0 <- rest[[p]]; m0 <- mx[[p]]
    c(trimp = trimp_banister(G[[k]]$hr, r0, m0, sex = sex)$total, hrr_rest = r0, hrr_max = m0, hrr_peak_pct = 100 * (T$hr_peak[k] - r0) / (m0 - r0)) }, numeric(4)))
  as.data.frame(out)
}
# Files that run far beyond the other bouts of their family (more than 1.5 times the family median, usually because
# recording went on into recovery) are cut to the family median, so that every bout of a family covers the same work.
task_trim <- function(G) { fam <- vapply(G, function(g) attr(g, "family"), ""); n <- vapply(G, nrow, 0L)
  for (fa in unique(fam)) { i <- which(fam == fa); m <- stats::median(n[i]); for (k in i[n[i] > 1.5 * m]) { a <- attributes(G[[k]]); g <- G[[k]][seq_len(m), ]
    for (nm in c("family", "person", "variation", "stab", "muscles", "pre_s")) attr(g, nm) <- a[[nm]]; attr(g, "trimmed_from") <- n[k] - 1; G[[k]] <- g } }
  G }

# When does the difference between two muscle sites appear? For each bout, desaturation of each muscle (mean of left and
# right) relative to the first 5 s, and the difference main minus second muscle, averaged in an early and a late 10 s
# window. A bout enters only if all four sites have valid values in at least 80% of the seconds of the reference window
# and of both windows. The late window is the 10 s that end 10 s before the median duration of the bouts of that variation
# (rounded to 10 s; 100-109 s for a 120 s bout) unless given.
task_pairs <- function(g) { m <- attr(g, "muscles"); p <- unique(sub("^(Left|Right) ", "", m)); p[vapply(p, function(x) all(paste(c("Left", "Right"), x) %in% m), TRUE)] }
task_site_course <- function(G, early = c(20, 29), late = NULL, min_valid = 0.8, ref_s = 5) {
  if (!length(G)) return(NULL); n <- vapply(G, nrow, 0L)
  if (is.null(late)) { e <- 10 * round(stats::median(n - 1) / 10); late <- c(e - 20, e - 11) }
  if (late[1] <= early[2]) return(NULL)  # bouts too short for two separate windows
  pr <- task_pairs(G[[1]]); if (length(pr) < 2) return(NULL); a <- pr[1]; b <- pr[2]
  one <- function(g) { s4 <- paste(rep(c("Left", "Right"), 2), rep(c(a, b), each = 2)); if (!all(s4 %in% names(g))) return(NULL)
    V <- as.matrix(g[, s4]); V[!(V >= 0 & V <= 100)] <- NA; ok <- stats::complete.cases(V); tt <- g$t
    # share of the seconds the window should contain (not of the seconds present in the file) that are valid at all four sites
    frac <- function(w) { i <- tt >= w[1] & tt <= w[2]; sum(ok[i]) / (w[2] - w[1] + 1) }
    valid <- frac(c(0, ref_s - 1)) >= min_valid && frac(early) >= min_valid && frac(late) >= min_valid
    d <- sweep(V, 2, colMeans(V[seq_len(ref_s), , drop = FALSE], na.rm = TRUE), function(x, s0) s0 - x)
    da <- rowMeans(d[, 1:2, drop = FALSE]); db <- rowMeans(d[, 3:4, drop = FALSE])
    wm <- function(x, w) mean(x[tt >= w[1] & tt <= w[2]], na.rm = TRUE)
    data.frame(person = attr(g, "person"), valid = valid, diff_early = wm(da - db, early), diff_late = wm(da - db, late),
               a_early = wm(da, early), a_late = wm(da, late), b_early = wm(db, early), b_late = wm(db, late)) }
  R <- do.call(rbind, lapply(G, one)); if (is.null(R)) return(NULL); R$change <- R$diff_late - R$diff_early
  V <- R[R$valid, , drop = FALSE]
  tr <- do.call(rbind, lapply(G[match(V$person, vapply(G, function(g) attr(g, "person"), ""))], function(g) { s4 <- paste(rep(c("Left", "Right"), 2), rep(c(a, b), each = 2))
    X <- as.matrix(g[, s4]); X[!(X >= 0 & X <= 100)] <- NA; d <- sweep(X, 2, colMeans(X[seq_len(ref_s), , drop = FALSE], na.rm = TRUE), function(x, s0) s0 - x)
    data.frame(person = attr(g, "person"), t = g$t, a = rowMeans(d[, 1:2, drop = FALSE]), b = rowMeans(d[, 3:4, drop = FALSE])) }))
  list(site_a = a, site_b = b, early = early, late = late, per = R, n_valid = nrow(V), n = nrow(R),
       med_early = if (nrow(V)) stats::median(V$diff_early) else NA_real_, med_late = if (nrow(V)) stats::median(V$diff_late) else NA_real_,
       med_change = if (nrow(V)) stats::median(V$change) else NA_real_, n_up = sum(V$change > 0), traj = tr)
}
task_files <- function(dir = es_data_dir("tasks")) sort(setdiff(list.files(dir, pattern = "\\.csv$", full.names = TRUE), file.path(dir, "families.csv")))
