# =============================================================================
# ExerciseSignal - views for tests (incremental tests with power): plots, tables, summary rows and the three questions.
# Sourced by app.R after COL is defined.
# =============================================================================
# ---------------------------------------------------------------------------
# Plots and tables
# ---------------------------------------------------------------------------
# shapes set on the built figure: with subplot(), layout(shapes = ) is dropped in plotly 4.10
with_shapes <- function(p, sh) { p <- plotly_build(p); p$x$layout$shapes <- sh; p }
work_shapes <- function(t, seg) {
  r <- rle(seg$segment == "work"); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  lapply(which(r$values), function(j) list(type = "rect", xref = "x", yref = "paper", x0 = t[s[j]] / 60, x1 = t[e[j]] / 60,
                                           y0 = 0, y1 = 1, fillcolor = COL$work, line = list(width = 0), layer = "below"))
}
plot_signals <- function(df, seg, model_hr = NULL, model_smo2 = NULL) {
  tm <- df$time_s / 60
  L <- load_lab(df)
  p1 <- plot_ly(x = tm, y = df$power_w, type = "scatter", mode = "lines", line = list(color = COL$power, width = 1), name = L$lab)
  p2 <- plot_ly(x = tm, y = df$hr_bpm, type = "scatter", mode = "lines", line = list(color = COL$hr, width = 1.2), name = "HR (bpm)")
  gap <- !is.finite(df$power_w)
  if (!is.null(model_hr)) p2 <- add_lines(p2, x = tm, y = ifelse(gap, NA, model_hr$fitted), line = list(color = COL$ink, dash = "dot", width = 1), name = paste0("HR, ", L$noun, " model"))
  p3 <- plot_ly(x = tm, y = df$smo2_pct, type = "scatter", mode = "lines", line = list(color = COL$smo2, width = 1.2), name = "SmO2 (%)")
  if (!is.null(model_smo2)) p3 <- add_lines(p3, x = tm, y = ifelse(gap, NA, model_smo2$fitted), line = list(color = COL$ink, dash = "dot", width = 1), name = paste0("SmO2, ", L$noun, " model   "))
  has_s <- any(is.finite(df$smo2_pct))
  subplot(c(list(p1, p2), if (has_s) list(p3)), nrows = if (has_s) 3 else 2, shareX = TRUE, titleY = TRUE) |>
    layout(hovermode = "x unified", legend = list(orientation = "h", y = -0.2, yanchor = "top"),
           xaxis = list(title = "Time (min)"), yaxis = list(title = L$lab), yaxis2 = list(title = "HR (bpm)"),
           yaxis3 = list(title = "SmO2 (%)"), margin = list(l = 60, r = 20, t = 10, b = 40), paper_bgcolor = "white", plot_bgcolor = "white") |>
    with_shapes(work_shapes(df$time_s, seg)) |> config(displaylogo = FALSE)
}
# ---------------------------------------------------------------------------
# Tables
# ---------------------------------------------------------------------------
fmt <- function(x, d = 1) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "n/a")
# ---------------------------------------------------------------------------
# v5.2: two readings of the same session
# ---------------------------------------------------------------------------



# One row per domain: the average on the left, what the signal adds on the right (highlighted when a
# reporting threshold is crossed)
two_readings <- function(a, cx = NULL) {
  T <- a$traditional$session; S <- a$summary; k <- a$kinetics; R <- ES_SIG_RULES; L <- load_lab(a); dl <- if (L$type == "power") 0 else 1
  f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
  sg <- function(x, d = 0) if (length(x) && is.finite(x)) { x <- round(x, d); paste0(if (x > 0) "+" else if (x < 0) "\u2212" else "", formatC(abs(x), format = "f", digits = d)) } else "n/a"
  fl <- function(v) { v <- v[is.finite(v)]; if (length(v) >= 2) paste0(f(v[1]), " \u2192 ", f(v[length(v)]), " s") else if (length(v) == 1) paste0(f(v), " s") else "not identified" }
  tr <- function(fe) { r <- a$trends[a$trends$feature == fe, ]; nrow(r) && is.finite(r$change_pct) && abs(r$change_pct) >= R$kin_change_pct && (r$lo > 0 || r$hi < 0) }
  dec <- function(x) is.finite(x) && abs(x) >= R$decouple_pct
  res <- L$type == "power" && is.finite(S$hr_resid_sd) && S$hr_resid_sd > R$resid_hr_sd   # the review threshold was set on cycling sessions
  out <- list(
    list(domain = "Work", avg = paste0(f(T$mean_power_work, dl), " \u00b1 ", f(T$sd_power_work, dl), " ", L$unit), avg_sub = paste0("mean \u00b1 SD in work \u00b7 ", T$n_bouts, if (isTRUE(T$n_bouts == 1)) " bout \u00b7 " else " bouts \u00b7 ", f(T$work_min, 1), " min"), sig = NULL),
    list(domain = "Heart", avg = paste0(f(T$mean_hr), " \u00b1 ", f(T$sd_hr), " bpm"), avg_sub = paste0("session mean \u00b1 SD \u00b7 in work ", f(T$mean_hr_work), " \u00b1 ", f(T$sd_hr_work), " bpm \u00b7 peak ", f(T$peak_hr), " bpm"),
         sig = paste0("recovery \u03c4 ", fl(k$hr_tau_off)),
         sig_sub = paste0(sg(S$hr_decouple_pct), "% HR ", L$per, ", 2nd vs 1st half \u00b7 ", f(S$hr_resid_sd, 1), " bpm SD not explained by load"),
         flag = tr("hr_tau_off") || dec(S$hr_decouple_pct) || res),
    list(domain = "Muscle oxygen", avg = paste0(f(T$mean_smo2, 1), " \u00b1 ", f(T$sd_smo2, 1), "%"), avg_sub = paste0("session mean \u00b1 SD \u00b7 in work ", f(T$mean_smo2_work, 1), " \u00b1 ", f(T$sd_smo2_work, 1), "% \u00b7 minimum ", f(T$min_smo2, 1), "%"),
         sig = paste0("reoxygenation \u03c4 ", fl(k$smo2_tau_reox)),
         sig_sub = paste0(sg(S$smo2_decouple_pct), "% desaturation ", L$per, ", 2nd vs 1st half", if (!is.null(a$model_smo2) && is.finite(a$model_smo2$delay %||% NA)) paste0(" \u00b7 lags ", L$noun, " by ", a$model_smo2$delay, " s") else ""),
         flag = tr("smo2_tau_reox") || dec(S$smo2_decouple_pct)),
    list(domain = "Perception", avg = paste0(f(T$srpe), " / 10"), avg_sub = paste0("sRPE \u00b7 ", f(T$srpe_load), " AU load"),
         sig = "Athlete-reported effort", sig_sub = "Review alongside the measured response", flag = FALSE)
  )
  # rows whose signal was not collected are dropped; systems cells that cannot be computed are left out (sig = NULL)
  if (!is.finite(T$mean_smo2)) out[[3]] <- NULL
  if (!is.finite(T$srpe)) out[[length(out)]] <- NULL else out[[length(out)]]$sig <- NULL
  if (!is.null(cx)) { p <- cx$profile; gv <- function(mt) { v <- p$value[p$signal == "HR" & p$metric == mt]; if (length(v)) v else NA_real_ }
    if (is.finite(gv("DFA_a1"))) out[[length(out) + 1]] <- list(domain = "Dynamics",
      avg = paste0(f(T$sd_hr_work, 1), " bpm"), avg_sub = "SD of HR in work: size of the fluctuation, not its order",
      sig = paste0(if (is.finite(gv("SampEn"))) paste0("SampEn ", f(gv("SampEn"), 2), " (", f(gv("Continuation")), "% continued) \u00b7 ") else "", "\u03b11 ", f(gv("DFA_a1"), 2)),
      sig_sub = paste0("HR residual. SampEn at \u00b1", f(gv("Tol"), 2), " bpm; \u03b11: ", sub("\\..*$", "", comment_dfa(gv("DFA_a1")))), flag = FALSE) }
  out
}

dt_plain <- function(d, page = FALSE) datatable(d, rownames = FALSE, fillContainer = FALSE, options = list(dom = if (page) "tp" else "t", paging = page, ordering = FALSE, pageLength = 20), class = "compact stripe")

# Compare: traditional and signal features side by side
compare_table <- function(a, b, la, lb) {
  ta <- a$traditional$session; tb <- b$traditional$session; sa <- a$summary; sb <- b$summary; L <- load_lab(a)
  tr <- setNames(c("mean_power_work", "mean_hr", "peak_hr", "mean_smo2", "min_smo2", "srpe_load"),
                 c(sprintf("Mean %s, work (%s)", L$noun, L$unit), "Mean HR (bpm)", "Peak HR (bpm)", "Mean SmO2 (%)", "Minimum SmO2 (%)", "sRPE load (AU)"))
  sg <- setNames(c("hr_G", "hr_resid_sd", "hr_decouple_pct"),
                 c(sprintf("HR %s (%s)", L$per, L$per_unit), "HR not explained by load, SD (bpm)", sprintf("HR-%s decoupling (%%)", L$noun)))
  row <- function(lab, x, y, view) data.frame(View = view, Measure = lab, A = fmt(x, 2), B = fmt(y, 2),
                                              `Second minus first` = fmt(y - x, 2), check.names = FALSE)
  out <- rbind(do.call(rbind, Map(function(l, v) row(l, ta[[v]], tb[[v]], "Conventional"), names(tr), tr)),
               do.call(rbind, Map(function(l, v) row(l, sa[[v]], sb[[v]], "Response to load"), names(sg), sg)))
  names(out)[3:4] <- c(la, lb); out
}

# ---------------------------------------------------------------------------
# Session reading helpers: data quality, the three questions, recovery
# ---------------------------------------------------------------------------
is_ramp <- function(df, a) { w <- which(a$seg$segment == "work" & is.finite(df$power_w))
  max(a$seg$bout) == 1 && length(w) >= 120 && isTRUE(suppressWarnings(cor(seq_along(w), df$power_w[w])) > 0.8) }
peak30 <- function(v) suppressWarnings(max(stats::filter(v, rep(1 / 30, 30), sides = 2), na.rm = TRUE))
# Sensors, valid seconds, model fit and RR beats, so that every number can be judged before it is read
quality_strip <- function(df, a, cx = NULL) {
  pct <- function(v) if (any(is.finite(v))) sprintf("%.0f%% of %d s", 100 * mean(is.finite(v)), nrow(df)) else "not recorded"
  rr <- attr(df, "rr"); f1 <- function(x) if (length(x) && is.finite(x)) sprintf("%.1f%%", 100 * x) else "n/a"
  item <- function(lab, val, ok) tags$span(class = paste("es-q", if (ok) "ok" else "no"), tags$b(lab), " ", val)
  tags$div(class = "es-qrow",
    item(load_lab(df)$name, pct(df$power_w), any(is.finite(df$power_w))),
    item("HR", paste0(pct(df$hr_bpm), if (!is.null(a$model_hr)) sprintf(" \u00b7 model R\u00b2 %s", f1(a$model_hr$r2)) else ""), any(is.finite(df$hr_bpm))),
    item("SmO2", paste0(pct(df$smo2_pct), if (!is.null(a$model_smo2)) sprintf(" \u00b7 model R\u00b2 %s \u00b7 lag %d s", f1(a$model_smo2$r2), as.integer(a$model_smo2$delay %||% 0)) else ""), any(is.finite(df$smo2_pct))),
    item("RR intervals", if (is.null(rr)) "not in file" else sprintf("%d beats \u00b7 %s corrected", nrow(rr), f1(attr(rr, "corrected"))), !is.null(rr)),
    item("sRPE", if (is.finite(df$srpe[1])) sprintf("%s / 10", df$srpe[1]) else "not recorded", is.finite(df$srpe[1])),
    if (nrow(df) >= 540) tags$span(class = "es-q info", "first 180 s excluded from the model and residuals"))
}
# Three plain answers: what load was reached, what changed once the load is accounted for, what would confirm it
session_takeaways <- function(df, a, cx = NULL) {
  T <- a$traditional$session; f <- function(x, d = 0) formatC(x, format = "f", digits = d); L <- load_lab(a)
  ramp <- L$type == "power" && is_ramp(df, a)
  w <- which(a$seg$segment == "work"); pk <- peak30(df$power_w)
  load <- if (L$type == "playerload") sprintf("%s; PlayerLoad %s \u00b1 %s AU/min in %s, %s AU in total over %s min.",
            if (max(a$seg$bout) == 1) "No separate bouts found" else sprintf("%d bouts of higher load (%s min)", T$n_bouts, f(T$work_min, 1)),
            f(T$mean_power_work, 1), f(T$sd_power_work, 1), if (max(a$seg$bout) == 1) "the session" else "those bouts", f(sum(df$power_w, na.rm = TRUE) / 60), f(T$duration_min, 1))
          else if (ramp || max(a$seg$bout) == 1) sprintf("Peak power %s W (highest 30 s mean); %s min of work.", f(pk), f(T$work_min, 1))
          else sprintf("%d work bouts, %s \u00b1 %s W in work, %s min of work in a %s min session.", T$n_bouts, f(T$mean_power_work), f(T$sd_power_work), f(T$work_min, 1), f(T$duration_min, 1))
  S <- a$summary; R <- ES_SIG_RULES; adj <- character(0)
  dc <- cx$coupling$dcca; g32 <- function(pr) { v <- dc$rho[dc$pair == pr & dc$scale_s == 32]; if (length(v) && is.finite(v)) v else NA_real_ }
  r0 <- g32("HR-SmO2 (raw signals)"); r1 <- g32("HR-SmO2 (beyond load)")
  cpl <- character(0)
  if (is.finite(r0) && is.finite(r1)) cpl <- c(cpl, sprintf("HR-SmO2 coupling at 32 s: %s in the recorded signals, %s once the response to load is removed%s.", f(r0, 2), f(r1, 2),
      if (abs(r1) < 0.2 && abs(r0) >= 0.3) " (most of the joint pattern follows the load; a single residual value is imprecise)" else ""))
  tr <- function(fe, lab) { r <- a$trends[a$trends$feature == fe, ]
    if (nrow(r) && is.finite(r$change_pct) && abs(r$change_pct) >= R$kin_change_pct && (r$lo > 0 || r$hi < 0)) adj <<- c(adj, sprintf("%s %s by %s%% from the first to the last fitted bout.", lab, if (r$change_pct > 0) "lengthened" else "shortened", f(abs(r$change_pct)))) }
  tr("hr_tau_off", "HR recovery time constant"); tr("smo2_tau_reox", "SmO2 reoxygenation time constant")
  if (is.finite(S$hr_decouple_pct) && abs(S$hr_decouple_pct) >= R$decouple_pct) adj <- c(adj, sprintf("Each %s cost %s%% %s HR in the second half of the work.", L$word, f(abs(S$hr_decouple_pct)), if (S$hr_decouple_pct > 0) "more" else "less"))
  if (L$type == "power" && is.finite(S$hr_resid_sd) && S$hr_resid_sd > R$resid_hr_sd) adj <- c(adj, sprintf("HR departs from the response predicted from %s by %s bpm (residual SD).", L$noun, f(S$hr_resid_sd, 1)))
  if (L$type == "playerload" && is.finite(S$hr_resid_sd)) adj <- c(adj, sprintf("HR departs from the response predicted from PlayerLoad by %s bpm (residual SD). With PlayerLoad there is no absolute review threshold: compare it between tasks or sessions of the same player.", f(S$hr_resid_sd, 1)))
  # question 1: magnitude; question 2: did the response follow the load; question 3: what the load leaves, and its order
  mag <- c(load, if (is.finite(T$mean_hr_work)) sprintf("HR %s bpm in %s, peak %s bpm.", f(T$mean_hr_work), if (max(a$seg$bout) == 1) "the session" else "work", f(T$peak_hr)))
  fol <- adj[!grepl("departs from the response", adj)]
  if (is.finite(S$hr_G)) fol <- c(sprintf("HR rose %s bpm %s; %s explains %s%% of the HR variance%s.", f(S$hr_G, 2), L$per, L$name, f(100 * S$hr_r2, 1),
                               if (!is.null(a$model_smo2) && is.finite(a$model_smo2$delay %||% NA)) sprintf("; SmO2 lags %s by %s s", L$noun, f(a$model_smo2$delay)) else ""), fol)
  if (length(fol) <= 1 && is.finite(S$hr_G)) fol <- c(fol, "No change in cost per unit of load or in recovery crossed the review thresholds.")
  if (!length(fol)) fol <- "No modelled HR or SmO2 in this file: only the averages can be read."
  ord <- adj[grepl("departs from the response", adj)]
  p <- if (!is.null(cx)) cx$profile else NULL; gv <- function(mt) { v <- p$value[p$signal == "HR" & p$metric == mt]; if (length(v)) v else NA_real_ }
  if (!is.null(p) && is.finite(gv("SD"))) {
    ord <- c(sprintf("What %s does not explain: SD %s bpm over %s s.", L$noun, f(gv("SD"), 1), p$n[p$signal == "HR"][1]),
             if (is.finite(gv("Continuation"))) sprintf("Similar continuation %s%% at \u00b1%s bpm (SampEn %s): the share of matching 2 s patterns that still matched at the third second.",
                f(gv("Continuation")), f(gv("Tol"), 2), f(gv("SampEn"), 2)) else "Too few matching patterns for a stable SampEn.",
             if (is.finite(gv("DFA_a1"))) sprintf("DFA \u03b11 (4\u201316 s) %s: %s.", f(gv("DFA_a1"), 2), if (gv("DFA_a1") < 0.75) "close to uncorrelated" else if (gv("DFA_a1") < 1.25) "persistent" else "slow wandering"),
             "Read these against tests of the same person, at the same tolerance (Compare tests).")
  }
  ord <- c(ord, cpl)
  if (!length(ord)) ord <- "Needs a modelled signal with a continuous stretch of at least 300 s."
  adj <- c(fol, ord)
  nxt <- if (ramp && !is.null(a$model_hr)) {
    pwu <- { i0 <- min(w); b <- max(1, i0 - 60):max(1, i0 - 1); v <- median(df$power_w[b], na.rm = TRUE); if (is.finite(v) && v > 0) v else median(df$power_w[w[1:60]]) }
    p70 <- 0.7 * pk; dh <- a$model_hr$G * (p70 - pwu); ds <- if (!is.null(a$model_smo2)) -a$model_smo2$G * (p70 - pwu) else NA
    sprintf("A constant-power stage at 70%% of peak (about %s W) would test the model's steady-state prediction: HR about %s bpm above the warm-up%s.", f(p70), f(dh),
            if (is.finite(ds)) sprintf(", SmO2 about %s percentage points below it", f(ds)) else "") }
    else if (length(adj) && any(grepl("lengthened|more HR|departs from the response predicted from power", adj))) "Repeat the same protocol on another day and compare the two tests (Compare tests): a change that persists beyond the simulated repeatability is worth acting on."
    else if (L$type == "playerload") "Compare this session with a reference task or with sessions of the same content for the same player (Compare tests); repeating the task on another day would show whether a change persists."
    else "Compare this test with earlier tests of the same person (Compare tests) before drawing conclusions."
  list(load = load, adjusted = adj, nxt = nxt, mag = mag, fol = fol, ord = ord)
}
