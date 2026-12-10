# ExerciseSignal 1.0.0 - plots and summary rows for tasks
cap1 <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
SITE_COLS <- c("#2f5d8a", "#60a5fa", "#b45309", "#f59e0b")
# Bout plot. With half = TRUE, a diamond marks the second at which each signal reached half of its own response (systems
# view: timing).
plot_task_bout <- function(g, r = NULL, half = FALSE) {
  m <- attr(g, "muscles"); p1 <- plot_ly(x = g$t, y = g$hr, type = "scatter", mode = "lines", line = list(color = COL$hr, width = 1.4), name = "HR (bpm)")
  # SmO2 is drawn as the change from the first 5 s of the bout: 0 = start, desaturation goes down
  s0 <- function(v) mean(v[seq_len(min(ES_TASK_RULES$start_s, length(v)))], na.rm = TRUE)
  p2 <- plot_ly(); for (k in seq_along(m)) if (task_valid(g[[m[k]]])) p2 <- add_lines(p2, x = g$t, y = g[[m[k]]] - s0(g[[m[k]]]), name = paste("SmO2", m[k]), line = list(color = SITE_COLS[(k - 1) %% 4 + 1], width = 1.2))
  if (half && !is.null(r) && length(r$t_half)) {
    h5 <- roll_mean(g$hr, 5)
    if ("HR" %in% names(r$t_half)) { x <- r$t_half[["HR"]]; p1 <- add_trace(p1, x = x, y = h5[x + 1], type = "scatter", mode = "markers", inherit = FALSE, marker = list(symbol = "diamond", size = 11, color = COL$ink),
                                                                              name = "Half of the response", hovertemplate = "HR: half of its rise at %{x} s<extra></extra>") }
    for (k in seq_along(m)) if (m[k] %in% names(r$t_half)) { x <- r$t_half[[m[k]]]; v5 <- roll_mean(g[[m[k]]], 5) - s0(g[[m[k]]])
      p2 <- add_trace(p2, x = x, y = v5[x + 1], type = "scatter", mode = "markers", marker = list(symbol = "diamond", size = 11, color = SITE_COLS[(k - 1) %% 4 + 1], line = list(color = COL$ink, width = 1)),
                      name = paste("Half desaturation,", m[k]), showlegend = FALSE, hovertemplate = paste0(m[k], ": half of its desaturation at %{x} s<extra></extra>")) } }
  subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE) |>
    layout(yaxis = list(title = "HR (bpm)"), yaxis2 = list(title = "SmO2 change (pp)", zeroline = TRUE), xaxis = list(title = "Time from the start of the bout (s)"), hovermode = "closest",
           legend = list(orientation = "h", y = -0.2), margin = list(l = 60, r = 20, t = 10, b = 40)) |> config(displaylogo = FALSE)
}
# Summary rows of one bout: conventional column (what happened) and systems column (how the response was organised).
# k: TRIMP of the bout and the HR reserve used (task_trimp); sex: weighting used.
task_rows_ui <- function(r, k = NULL, sex = "men") {
  f <- function(x, d = 0) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "n/a"); s <- r$site; ok <- is.finite(s$desat)
  th <- r$t_half; nth <- if (length(th)) paste(sprintf("%s %s s", names(th), f(th)), collapse = " \u00b7 ") else "not available"
  rows <- list(
    list(domain = "Bout", avg = paste0(f(r$dur_s), " s"), avg_sub = sprintf("%s \u00b7 %s \u00b7 %s", r$family, gsub("_", " ", r$variation), r$person), sig = NULL),
    list(domain = "Heart rate", avg = paste0(f(r$hr_start), " \u2192 ", f(r$hr_peak), " bpm"), avg_sub = sprintf("start (first 5 s) \u2192 peak (highest 5 s mean); rise %s bpm; half of the rise reached at %s s", f(r$hr_rise), f(r$hr_t50)),
         sig = if (is.finite(r$hr_end_change)) sub("-", "\u2212", sprintf("Stability: %+.0f bpm in the last 30 s", r$hr_end_change), fixed = TRUE) else "Stability: n/a",
         sig_sub = paste0(comment_end(r$hr_end_change), ". A heart rate still rising at the end means the cardiovascular response had not settled: a longer bout of the same variation would cost more than this one suggests.")))
  if (!is.null(k) && is.finite(k$trimp)) rows[[length(rows) + 1]] <- list(domain = "Internal load",
    avg = paste0(f(k$trimp, 1), " TRIMP"),
    avg_sub = sprintf("Banister TRIMP, weighting for %s. HR reserve of this person taken from the tasks: %s bpm (lowest start of any bout) to %s bpm (highest peak of any bout); this bout peaked at %s%% of it. Compare variations within a person, not with tests or sessions.",
                      sex, f(k$hrr_rest), f(k$hrr_max), f(k$hrr_peak_pct)), sig = NULL)
  rows <- c(rows, list(
    list(domain = "Muscle oxygenation", avg = if (any(ok)) paste(sprintf("%s %s", s$site[ok], f(s$desat[ok])), collapse = " \u00b7 ") else "not recorded",
         avg_sub = tagList("desaturation of each site from the start of the bout to its lowest 5 s mean (percentage points)",
           { j <- which(is.finite(s$max_jump %||% rep(NA_real_, nrow(s))) & s$max_jump >= ES_TASK_RULES$jump_pp)
             if (length(j)) tags$div(class = "es-flag", sprintf("Check the sensor: %s changed by up to %s percentage points in one second, faster than muscle oxygenation can change (movement or loss of contact). Readings of %s are shown but should not be interpreted.",
                                                         paste(s$site[j], collapse = " and "), paste(f(s$max_jump[j]), collapse = " and "), if (length(j) > 1) "these sites" else "this site")) }),
         sig = sprintf("Distribution: spread %s", f(r$spread, 2)), sig_sub = paste0(comment_spread_local(r$spread), ". Normalised entropy of the four peak desaturations: 1 = every site reached the same peak, lower = the local demand concentrated on one or two sites.")),
    list(domain = "Left and right", avg = if (any(ok)) paste(sprintf("%s %s \u2192 %s%%", s$site[ok], f(s$start[ok]), f(s$min[ok])), collapse = " \u00b7 ") else "not recorded", avg_sub = "SmO2 at the start \u2192 lowest 5 s mean",
         sig = paste0("Distribution: asymmetry ", paste(sprintf("%s %s", names(r$asym), ifelse(is.finite(r$asym), sub("-", "\u2212", sprintf("%+.2f", r$asym), fixed = TRUE), "n/a")), collapse = " \u00b7 ")),
         sig_sub = paste0(paste(sprintf("%s: %s", names(r$asym), vapply(r$asym, comment_asym, "")), collapse = "; "), ". (right \u2212 left) / mean of the pair, computed when the pair desaturated by at least 10 percentage points.")),
    list(domain = "Timing and coordination", avg = nth,
         avg_sub = "seconds each signal took to reach half of its own response: the rise of HR and the desaturation of each site that desaturated by at least 5 percentage points",
         sig = sprintf("Timing: spread %s s \u00b7 Coordination: participation ratio %s (%d site%s)", f(r$timing_spread), f(r$coord_pr, 1), r$n_part %||% 0L, if (isTRUE((r$n_part %||% 0L) == 1)) "" else "s"),
         sig_sub = paste0(cap1(comment_timing(r$timing_spread)), "; ", comment_coord(r$coord_pr, r$n_part %||% 0L),
                          ". Timing: the range of the half-response times (diamonds in the plot when this view is on). Coordination: participation ratio of the correlations between the sites' time courses, from 1 (one dominant temporal pattern, to which sites can contribute in opposite directions) to the number of sites (each varies independently)."))))
  rows
}
plot_task_family <- function(T, value, ylab) {
  v <- sort(unique(T$variation)); md <- vapply(v, function(x) stats::median(T[[value]][T$variation == x], na.rm = TRUE), 0); v <- v[order(md)]
  p <- plot_ly()
  for (pp in unique(T$person)) { d <- T[T$person == pp, ]; d <- d[match(v, d$variation), ]
    p <- add_trace(p, x = gsub("_", " ", v), y = d[[value]], type = "scatter", mode = "lines+markers", line = list(color = "rgba(107,114,128,0.35)", width = 1),
                   marker = list(color = "rgba(107,114,128,0.6)", size = 6), name = pp, showlegend = FALSE, hovertemplate = paste0(pp, ": %{y:.1f}<extra></extra>")) }
  p <- add_trace(p, x = gsub("_", " ", v), y = sort(md), type = "scatter", mode = "markers", marker = list(color = COL$mag, size = 14, symbol = "line-ew-open", line = list(width = 3)), name = "Median")
  layout(p, xaxis = list(title = "", categoryorder = "array", categoryarray = gsub("_", " ", v)), yaxis = list(title = ylab), margin = list(l = 60, r = 20, t = 10, b = 60)) |> config(displaylogo = FALSE)
}
plot_task_ranks <- function(con, ylab) {
  M <- con$M; if (!length(M)) return(plotly_empty()); R <- t(apply(M, 1, function(x) { r <- rank(-x, na.last = "keep"); r }))
  plot_ly(x = gsub("_", " ", colnames(M)), y = con$person, z = R, type = "heatmap", colorscale = list(c(0, "#9b1150"), c(1, "#f7f7f9")), reversescale = FALSE,
          colorbar = list(title = "Rank (1 = largest)"), hovertemplate = paste0("%{y} \u00b7 %{x}: rank %{z}<extra>", ylab, "</extra>")) |>
    layout(yaxis = list(title = "", autorange = "reversed"), xaxis = list(title = ""), margin = list(l = 60, r = 10, t = 10, b = 60)) |> config(displaylogo = FALSE)
}
plot_task_course <- function(k) {
  if (is.null(k) || !k$n_valid) return(plotly_empty() |> layout(title = list(text = "Too few bouts with valid data in both windows", font = list(size = 12))))
  tr <- k$traj; tt <- sort(unique(tr$t)); ma <- tapply(tr$a, tr$t, stats::median, na.rm = TRUE); mb <- tapply(tr$b, tr$t, stats::median, na.rm = TRUE)
  sh <- lapply(list(k$early, k$late), function(w) list(type = "rect", xref = "x", yref = "paper", x0 = w[1], x1 = w[2] + 1, y0 = 0, y1 = 1, fillcolor = "rgba(155,17,80,0.10)", line = list(width = 0)))
  p1 <- plot_ly(x = as.numeric(names(ma)), y = -as.numeric(ma), type = "scatter", mode = "lines", name = paste(k$site_a, "(median)"), line = list(color = SITE_COLS[1], width = 2)) |>
    add_lines(x = as.numeric(names(mb)), y = -as.numeric(mb), name = paste(k$site_b, "(median)"), line = list(color = SITE_COLS[3], width = 2)) |>
    layout(shapes = sh, xaxis = list(title = "Time from the start of the bout (s)"), yaxis = list(title = "SmO2 change from the first 5 s (pp)", zeroline = TRUE))
  V <- k$per[k$per$valid, ]; p2 <- plot_ly()
  for (i in seq_len(nrow(V))) p2 <- add_trace(p2, x = c("Early", "Late"), y = c(V$diff_early[i], V$diff_late[i]), type = "scatter", mode = "lines+markers", line = list(color = "rgba(107,114,128,0.5)"),
                                              marker = list(color = "rgba(107,114,128,0.8)"), name = V$person[i], showlegend = FALSE, hovertemplate = paste0(V$person[i], ": %{y:.1f} pp<extra></extra>"))
  p2 <- layout(p2, xaxis = list(title = sprintf("Windows %d\u2013%d s and %d\u2013%d s", k$early[1], k$early[2], k$late[1], k$late[2])), yaxis = list(title = paste("Desaturation,", k$site_a, "minus", k$site_b, "(pp)")))
  subplot(p1, p2, widths = c(0.65, 0.35), titleX = TRUE, titleY = TRUE, margin = 0.07) |> layout(legend = list(orientation = "h", y = -0.25), margin = list(l = 60, r = 10, t = 10, b = 50)) |> config(displaylogo = FALSE)
}
