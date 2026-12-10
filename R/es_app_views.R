# Colours shared by the interface and its plots.
COL <- list(mag = "#9b1150", ink = "#1f2937", grey = "#6b7280", blue = "#2f5d8a", amber = "#b45309", purple = "#5b4b8a",
            work = "rgba(155,17,80,0.08)", hr = "#b91c1c", smo2 = "#2f5d8a", power = "#4b5563", rr = "#7f1d1d")

# ExerciseSignal v6.8 - plots and tables for HR zones, within-session dynamics and session comparison
# ExerciseSignal - plots and tables for the course of a test, its comparison with other tests and the reading rows of the interface


# ---------------------------------------------------------------- within-session dynamics
# What the load does not explain, over time. Two numbers per window: how large it is (SD) and how it is organised
# in time (DFA alpha1, 4-16 s); plus HR-SmO2 coupling over the whole stretch.
CX_READ <- c(
  SD = "Size of what the load does not explain (bpm for HR, percentage points for SmO2). Rises when the response wanders away from the load: drift, heat, posture, emotion, or a model that no longer fits.",
  Continuation = "Sample entropy translated: of the pairs of 2 s patterns that matched within the tolerance, the share that still matched at the third second (= exp(\u2212SampEn)); SampEn is shown below the percentage. Lower continuation (higher entropy) means local patterns repeat less. Read only at the same tolerance in units: a tolerance relative to each series' SD changes the answer.",
  DFA_a1 = "Organisation in time over 4\u201316 s: about 0.5 uncorrelated, 1.0 persistent (1/f-like), 1.5 slow wandering. For 1 Hz signals; not the RR-interval \u03b11 used for exercise thresholds. Simulated change between repeated sessions about 0.09.")
cx_table_html <- function(p) {
  sigs <- unique(p$signal); mets <- intersect(names(CX_READ), unique(p$metric))
  if (!length(sigs)) return(tags$p("A continuous stretch of at least 300 s of modelled signal is needed."))
  support <- function(sg) { r <- p[p$signal == sg, ][1, ]; sprintf("%s (%d s)", sg, r$n) }
  gv <- function(sg, mt) { v <- p$value[p$signal == sg & p$metric == mt]; if (length(v)) v else NA_real_ }
  cell <- function(sg, mt) { r <- p[p$signal == sg & p$metric == mt, ]
    if (mt == "Continuation") { u <- if (sg == "HR") "bpm" else "pp"
      sub <- sprintf("tolerance \u00b1%.2f %s; %s of %s pattern pairs; SampEn %s", gv(sg, "Tol"), u, format(gv(sg, "A"), big.mark = ","), format(gv(sg, "B"), big.mark = ","),
                     if (is.finite(gv(sg, "SampEn"))) formatC(gv(sg, "SampEn"), format = "f", digits = 2) else "n/a")
      if (!nrow(r) || !is.finite(r$value)) return(tags$td(class = "cxv", "n/a", tags$div(class = "es-note", "too few matching patterns for a stable estimate")))
      return(tags$td(class = "cxv", tags$div(class = "cxn", sprintf("SampEn %.2f", gv(sg, "SampEn"))), tags$div(class = "es-note", sprintf("%.0f%% continued \u00b7 %s", r$value, sub)))) }
    if (!nrow(r) || !is.finite(r$value)) return(tags$td(class = "cxv", "n/a"))
    tags$td(class = "cxv", tags$div(class = "cxn", formatC(r$value, format = "f", digits = 2))) }
  tags$table(class = "cx-table",
    tags$thead(tags$tr(tags$th("Whole stretch"), lapply(sigs, function(s) tags$th(support(s))), tags$th("How to read"))),
    tags$tbody(lapply(mets, function(mt) tags$tr(tags$td(class = "cxm", CX_LABELS[[mt]], info_i(paste("tests", mt))), lapply(sigs, function(sg) cell(sg, mt)), tags$td(class = "cxr", CX_READ[[mt]])))))
}
# Within-session dynamics: the external load on top, then the size and the organisation in time of the residuals, window by
# window, on one time axis. Each line names its signal and scale; RR intervals (when present) are not load-adjusted.
SRC_LAB <- c(HR = "HR residual, 1 Hz (4\u201316 s)", SmO2 = "SmO2 residual, 1 Hz (4\u201316 s)", RR = "RR intervals (4\u201316 beats), not adjusted")
plot_dynamics <- function(cx, df, a) {
  cols <- c(HR = COL$hr, SmO2 = COL$smo2, RR = "#7f1d1d"); xr <- range(df$time_s / 60)
  L <- load_lab(df)
  p1 <- plot_ly(x = df$time_s / 60, y = df$power_w, type = "scatter", mode = "lines", line = list(color = COL$power, width = 1), name = L$lab, showlegend = FALSE) |>
    layout(yaxis = list(title = sub(" (", "<br>(", L$lab, fixed = TRUE)))
  p2 <- plot_ly(); p3 <- plot_ly(); drawn <- FALSE
  for (nm in intersect(c("HR", "SmO2"), names(cx$rolling))) { r <- cx$rolling[[nm]]; if (is.null(r) || all(!is.finite(r$SD))) next; drawn <- TRUE
    lab <- SRC_LAB[[nm]]
    p2 <- add_lines(p2, x = r$t_min, y = r$SD, name = lab, legendgroup = nm, line = list(color = cols[[nm]], width = 2),
                    hovertemplate = paste0(nm, " residual SD %{y:.2f} ", if (nm == "HR") "bpm" else "pp", " (window centred at %{x:.1f} min)<extra></extra>"))
    p3 <- add_lines(p3, x = r$t_min, y = r$DFA_a1, name = lab, legendgroup = nm, showlegend = FALSE, line = list(color = cols[[nm]], width = 2),
                    hovertemplate = paste0(lab, ": \u03b11 %{y:.2f} (window centred at %{x:.1f} min)<extra></extra>")) }
  rr <- cx$rolling$RR
  if (!is.null(rr) && any(is.finite(rr$DFA_a1))) p3 <- add_lines(p3, x = rr$t_min, y = rr$DFA_a1, name = SRC_LAB[["RR"]], line = list(color = cols[["RR"]], width = 1.5, dash = "dash"),
    hovertemplate = "RR intervals: \u03b11 %{y:.2f} (window centred at %{x:.1f} min)<extra></extra>")
  if (!drawn) return(plot_ly() |> layout(annotations = list(list(text = "Needs a modelled HR or SmO2 signal with at least 195 s without gaps", showarrow = FALSE, xref = "paper", yref = "paper", x = .5, y = .5))))
  ref <- function(y) list(type = "line", xref = "x", yref = "y3", x0 = xr[1], x1 = xr[2], y0 = y, y1 = y, line = list(color = "#d1d5db", dash = "dot", width = 1))
  q <- subplot(p1, p2 |> layout(yaxis = list(title = "Residual SD<br>(bpm or pp)")), p3 |> layout(yaxis = list(title = "DFA \u03b11")),
          nrows = 3, shareX = TRUE, titleY = TRUE, heights = c(0.25, 0.375, 0.375), margin = 0.02) |>
    layout(xaxis = list(title = "Time (min); each point summarises the 120 s window centred on it", range = xr),
           legend = list(orientation = "h", y = -0.2, yanchor = "top"), margin = list(l = 70, r = 15, t = 10, b = 40)) |> config(displaylogo = FALSE) |> plotly_build()
  q$x$layout$shapes <- c(work_shapes(df$time_s, a$seg), list(ref(0.5), ref(1), ref(1.5)))   # set after building: subplot drops layout shapes
  q
}
# Within-session dynamics of two sessions on one time axis (time from the start of each session)
plot_dcca <- function(cx) {
  d <- cx$coupling$dcca; p <- plot_ly(); cols <- c(`HR-SmO2 (raw signals)` = COL$grey, `HR-SmO2 (beyond load)` = COL$mag)
  if (is.null(d) || !nrow(d)) return(p |> layout(annotations = list(list(text = "Needs HR and SmO2 with a common continuous stretch of at least 200 s", showarrow = FALSE, xref = "paper", yref = "paper", x = .5, y = .5)), xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)))
  for (pr in unique(d$pair)) { dd <- d[d$pair == pr, ]
    p <- add_trace(p, x = dd$scale_s, y = dd$rho, type = "scatter", mode = "lines+markers", name = pr, line = list(color = cols[[pr]]), marker = list(color = cols[[pr]])) }
  layout(p, xaxis = list(title = "Time scale (s)", type = "log", tickmode = "array", tickvals = ES_CX_RULES$dcca_scales, ticktext = as.character(ES_CX_RULES$dcca_scales)), yaxis = list(title = "\u03c1DCCA", range = c(-1, 1)),
         shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0, line = list(color = "#9ca3af", dash = "dot"))),
         legend = list(orientation = "h", y = -0.25), margin = list(l = 55, r = 15, t = 10, b = 40)) |> config(displaylogo = FALSE)
}
# ---------------------------------------------------------------- longitudinal
# Labels are templates: {load}, {unit} and {per} are filled from the session's external load (long_ind())
LONG_IND <- data.frame(
  key = c("mean_hr_work", "mean_power_work", "ratio_hr_load", "srpe_load", "z45_pct",
          "hr_G", "hr_decouple_pct", "hr_tau_off_med", "smo2_tau_reox_med",
          "hr_resid_sd", "hr_cont", "hr_dfa_a1", "smo2_dfa_a1", "rho_res_32"),
  label = c("Mean HR in work (bpm)", "Mean {load} in work ({unit})", "Mean HR / mean {load} in work (ratio)", "sRPE load (AU)", "Time in Z4-Z5, work (%)",
            "HR {per} (model gain)", "HR {per}, 2nd vs 1st half (%)", "HR recovery \u03c4, median of bouts (s)", "SmO2 reoxygenation \u03c4, median (s)",
            "HR not explained by load, SD (bpm)", "HR residual, similar continuation (%, common tolerance)", "HR residual DFA \u03b11", "SmO2 residual DFA \u03b11", "HR-SmO2 \u03c1DCCA beyond load, 32 s"),
  group = c(rep("Averages", 5), rep("Response and recovery", 4), rep("What the load does not explain", 5)), stringsAsFactors = FALSE)
long_ind <- function(ld = LOAD_TYPES$power) { x <- LONG_IND
  lab <- x$label; Encoding(lab) <- "UTF-8"                 # the source file is UTF-8 whatever the session locale
  lab <- gsub("{load}", ld$noun, gsub("{unit}", ld$unit, gsub("{per}", ld$per, lab, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  Encoding(lab) <- "UTF-8"; x$label <- lab; x }
session_row <- function(a, cx, zones) {
  T <- a$traditional$session
  cs <- if (is.null(cx)) data.frame(hr_dfa_a1 = NA_real_, smo2_dfa_a1 = NA_real_, rho_res_32 = NA_real_) else complexity_summary(cx)[, c("hr_dfa_a1", "smo2_dfa_a1", "rho_res_32")]
  data.frame(mean_hr_work = T$mean_hr_work, mean_power_work = T$mean_power_work,
             ratio_hr_load = if (is.finite(T$mean_power_work) && T$mean_power_work > 0) T$mean_hr_work / T$mean_power_work else NA_real_, srpe_load = T$srpe_load,
             z45_pct = if (identical(attr(zones, "source"), "declared")) sum(zones$work_pct[zones$zone %in% c("Z4 80-90%", "Z5 >90%")]) else NA_real_,
             hr_G = a$summary$hr_G, hr_decouple_pct = a$summary$hr_decouple_pct,
             hr_tau_off_med = median(a$kinetics$hr_tau_off, na.rm = TRUE), smo2_tau_reox_med = median(a$kinetics$smo2_tau_reox, na.rm = TRUE),
             hr_resid_sd = a$summary$hr_resid_sd, cs)
}

# One row per session, conventional averages next to the systems readings (Compare, three or more sessions)
session_table <- function(L, ld = LOAD_TYPES$power) {
  LI <- long_ind(ld); keys <- c("mean_hr_work", "mean_power_work", "ratio_hr_load", "hr_G", "hr_decouple_pct", "hr_tau_off_med", "hr_resid_sd", "hr_cont", "hr_dfa_a1")
  keys <- keys[keys %in% names(L) & sapply(keys, function(k) k %in% names(L) && any(is.finite(L[[k]])))]
  dg <- c(mean_hr_work = 1, mean_power_work = if (ld$type == "power") 0 else 1, ratio_hr_load = 2, hr_G = 2, hr_decouple_pct = 1, hr_tau_off_med = 0, hr_resid_sd = 2, hr_cont = 0, hr_dfa_a1 = 2)
  cols <- lapply(keys, function(k) ifelse(is.finite(L[[k]]), formatC(L[[k]], format = "f", digits = dg[[k]]), "n/a"))
  out <- data.frame(L$label, ifelse(L$reference, "yes", ""), cols, check.names = FALSE, stringsAsFactors = FALSE)
  names(out) <- c("Session", "Reference", LI$label[match(keys, LI$key)]); out
}
