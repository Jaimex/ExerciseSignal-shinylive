# ExerciseSignal 1.0.0 - how the internal load of a session was organised in time: four small plots that show what each
# reading of the systems view counts.
#   pulses      heart rate (5 s mean) with the load pulses found on it (rises of at least 15 bpm that fall back by 10 bpm)
#   intervals   the gaps between consecutive pulses; burstiness B = (sd - mean) / (sd + mean) of these gaps
#   parts       pulses counted in five equal parts of the session; spread = normalised entropy of the counts
#   evenness    share of the session time against share of the TRIMP accumulated; evenness = normalised entropy of the
#               TRIMP of each minute (1 = the same TRIMP every minute, the curve on the diagonal)
org_layout <- function(p, x, y) layout(p, xaxis = list(title = x), yaxis = list(title = y), showlegend = FALSE, margin = list(l = 55, r = 10, t = 10, b = 45)) |> config(displaylogo = FALSE)
plot_org_pulses <- function(df, L) {
  if (is.null(L) || !length(L$t)) return(plotly_empty())
  i <- df$time_s >= min(L$t) & df$time_s <= max(L$t); h5 <- as.numeric(stats::filter(df$hr_bpm, rep(1 / 5, 5), sides = 2))
  p <- plot_ly(x = df$time_s[i] / 60, y = h5[i], type = "scatter", mode = "lines", line = list(color = "#9ca3af", width = 1), hoverinfo = "skip")
  if (length(L$pulse_t)) p <- add_trace(p, x = L$pulse_t / 60, y = approx(df$time_s, h5, L$pulse_t)$y, type = "scatter", mode = "markers", inherit = FALSE,
                                        marker = list(color = COL$mag, size = 9), hovertemplate = "pulse at %{x:.1f} min<extra></extra>")
  org_layout(p, "Time (min)", "HR, 5 s mean (bpm)")
}
plot_org_intervals <- function(L) {
  iv <- diff(L$pulse_t) / 60; if (length(iv) < 2) return(plotly_empty())
  p <- plot_ly(x = seq_along(iv), y = iv, type = "bar", marker = list(color = COL$purple), hovertemplate = "gap %{x}: %{y:.1f} min<extra></extra>")
  layout(p, shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = mean(iv), y1 = mean(iv), line = list(color = COL$ink, dash = "dot")))) |>
    org_layout("Gap between consecutive pulses (order)", "Gap (min)")
}
plot_org_parts <- function(L, parts = ES_LOAD_RULES$parts) {
  if (!length(L$pulse_t)) return(plotly_empty()); t0 <- min(L$t); dur <- max(L$t) - t0 + 1
  cnt <- tabulate(pmin(parts, 1 + floor(parts * (L$pulse_t - t0) / dur)), parts)
  plot_ly(x = paste0(seq_len(parts), "/", parts), y = cnt, type = "bar", marker = list(color = COL$mag), hovertemplate = "part %{x}: %{y} pulses<extra></extra>") |>
    org_layout("Part of the session (equal durations)", "Load pulses")
}
plot_org_even <- function(L) {
  if (is.null(L) || !is.finite(L$trimp) || L$trimp <= 0) return(plotly_empty())
  x <- (L$t - min(L$t)) / (max(L$t) - min(L$t)); y <- L$cum / max(L$cum)
  plot_ly(x = 100 * x, y = 100 * y, type = "scatter", mode = "lines", line = list(color = COL$mag, width = 2), hovertemplate = "%{x:.0f}% of the time, %{y:.0f}% of the TRIMP<extra></extra>") |>
    add_lines(x = c(0, 100), y = c(0, 100), line = list(color = COL$ink, dash = "dot", width = 1), hoverinfo = "skip", inherit = FALSE) |>
    org_layout("Share of the session time (%)", "Share of the TRIMP (%)")
}
