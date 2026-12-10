# ExerciseSignal 1.0.0 - plots and summary rows for tasks (sourced with local = TRUE after COL is defined)
SITE_COLS <- c("#2f5d8a", "#60a5fa", "#b45309", "#f59e0b")
plot_task_bout <- function(g) {
  m <- attr(g, "muscles"); p1 <- plot_ly(x = g$t, y = g$hr, type = "scatter", mode = "lines", line = list(color = COL$hr, width = 1.4), name = "HR (bpm)")
  p2 <- plot_ly(); for (k in seq_along(m)) if (task_valid(g[[m[k]]])) p2 <- add_lines(p2, x = g$t, y = g[[m[k]]], name = paste("SmO2", m[k]), line = list(color = SITE_COLS[(k - 1) %% 4 + 1], width = 1.2))
  subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE) |>
    layout(yaxis = list(title = "HR (bpm)"), yaxis2 = list(title = "SmO2 (%)"), xaxis = list(title = "Time from the start of the bout (s)"), hovermode = "x unified",
           legend = list(orientation = "h", y = -0.2), margin = list(l = 60, r = 20, t = 10, b = 40)) |> config(displaylogo = FALSE)
}
task_rows_ui <- function(r) {
  f <- function(x, d = 0) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "n/a"); s <- r$site; ok <- is.finite(s$desat)
  rows <- list(
    list(domain = "Bout", avg = paste0(f(r$dur_s), " s"), avg_sub = sprintf("%s \u00b7 %s \u00b7 %s", r$family, gsub("_", " ", r$variation), r$person), sig = NULL),
    list(domain = "Heart rate", avg = paste0(f(r$hr_start), " \u2192 ", f(r$hr_peak), " bpm"), avg_sub = sprintf("start (first 5 s) \u2192 peak (5 s mean); rise %s bpm; half of the rise reached at %s s", f(r$hr_rise), f(r$hr_t50)),
         sig = if (is.finite(r$hr_end_change)) sprintf("%+.0f bpm in the last 30 s", r$hr_end_change) else "n/a", sig_sub = paste0(comment_end(r$hr_end_change), ". Shown for bouts of at least 30 s.")),
    list(domain = "Muscle oxygenation", avg = if (any(ok)) paste(sprintf("%s %s", sub("^(Left|Right) ", "\\1 ", s$site[ok]), f(s$desat[ok])), collapse = " \u00b7 ") else "not recorded",
         avg_sub = "desaturation from the start of the bout to the lowest 5 s mean (percentage points)",
         sig = sprintf("Spread of peak desaturation %s", f(r$spread, 2)), sig_sub = paste0(comment_spread_local(r$spread), ". 1 = every site reached the same peak desaturation, whenever it occurred; lower = one or two sites desaturated much more. The time course is in Compare variations.")),
    list(domain = "Left and right", avg = if (any(ok)) paste(sprintf("%s %s \u2192 %s%%", s$site[ok], f(s$start[ok]), f(s$min[ok])), collapse = " \u00b7 ") else "not recorded", avg_sub = "start \u2192 minimum",
         sig = paste(sprintf("%s %s", names(r$asym), ifelse(is.finite(r$asym), sprintf("%+.2f", r$asym), "n/a")), collapse = " \u00b7 "),
         sig_sub = paste(sprintf("%s: %s", names(r$asym), vapply(r$asym, comment_asym, "")), collapse = "; ")))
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
  p1 <- plot_ly(x = as.numeric(names(ma)), y = as.numeric(ma), type = "scatter", mode = "lines", name = paste(k$site_a, "(median)"), line = list(color = SITE_COLS[1], width = 2)) |>
    add_lines(x = as.numeric(names(mb)), y = as.numeric(mb), name = paste(k$site_b, "(median)"), line = list(color = SITE_COLS[3], width = 2)) |>
    layout(shapes = sh, xaxis = list(title = "Time from the start of the bout (s)"), yaxis = list(title = "Desaturation from the first 5 s (pp)"))
  V <- k$per[k$per$valid, ]; p2 <- plot_ly()
  for (i in seq_len(nrow(V))) p2 <- add_trace(p2, x = c("Early", "Late"), y = c(V$diff_early[i], V$diff_late[i]), type = "scatter", mode = "lines+markers", line = list(color = "rgba(107,114,128,0.5)"),
                                              marker = list(color = "rgba(107,114,128,0.8)"), name = V$person[i], showlegend = FALSE, hovertemplate = paste0(V$person[i], ": %{y:.1f} pp<extra></extra>"))
  p2 <- layout(p2, xaxis = list(title = sprintf("Windows %d\u2013%d s and %d\u2013%d s", k$early[1], k$early[2], k$late[1], k$late[2])), yaxis = list(title = paste(k$site_a, "minus", k$site_b, "(pp)")))
  subplot(p1, p2, widths = c(0.65, 0.35), titleX = TRUE, titleY = TRUE, margin = 0.07) |> layout(legend = list(orientation = "h", y = -0.25), margin = list(l = 60, r = 10, t = 10, b = 50)) |> config(displaylogo = FALSE)
}
