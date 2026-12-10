# =============================================================================
# ExerciseSignal 1.0 - load, response and recovery in exercise tests, exercise tasks and exercise sessions, read conventionally and with
# complexity measures. A work in progress: updated versions are released with a change log (CHANGES.md).
# Shiny interface. Tests: incremental tests with power (R/es_signal.R, R/es_complexity.R, R/es_test_views.R).
# Tasks: short bouts of exercise families and their variations (R/es_task.R, R/es_task_views.R).
# Sessions: exercise sessions read by phase and set by set (R/es_phase.R); internal load and its organisation (R/es_load.R).
#
# Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir,
# monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso
# NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado
# pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à
# Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte
# 2021-2027 [NORTE2030]
# =============================================================================
# The functions live in the ExerciseSignal package (folder R/). Start the platform with ExerciseSignal::run_app(), or from
# the source folder with pkgload::load_all() followed by run_app(); either way the package is attached before this file runs.
# The browser version (Shinylive, built by tools/build_shinylive.R) has no installed package: the files of R/ are copied
# next to this file and sourced in their package order.
suppressPackageStartupMessages({ library(shiny); library(bslib); library(plotly); library(DT)
  if (!"package:ExerciseSignal" %in% search()) {
    if (file.exists(file.path("R", "es_core.R"))) for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f, local = FALSE)
    else library(ExerciseSignal)
  } })
FUNDING_TEXT <- "Projeto HEALTH-UNORTE II - Promoção da Saúde_UNorte: abordagens integradas para prevenir, monitorizar e tratar doenças cardiovasculares, neurológicas, infeciosas e cancro (Aviso NORTE2030-2024-12 - SACCCT - Projetos integrados de ICDT - Consórcio UNORTE) cofinanciado pelo Fundo Europeu de Desenvolvimento Regional (FEDER), através de Incentivos à Investigação, desenvolvimento e inovação, no âmbito do Programa Regional do Norte 2021-2027 [NORTE2030]"
ORDER <- order_series(7)

# ---------------------------------------------------------------------------
# Project database (de-identified, distributed with the platform; see inst/extdata/project/README.md)
# Tests: 18 incremental cycling tests from HEALTH-UNORTE II (HR, RR intervals, vastus lateralis SmO2, power).
# Tasks: 461 bouts of six exercise families (jumps, lunges, push-ups, running, squats, throws) in six variations each, HR and four SmO2 sites.
# Sessions: 3 exercise sessions (one resistance circuit, two concurrent sessions) with HR, RR, two SmO2 and two THb sensors.
# ---------------------------------------------------------------------------
attach_rr_hu2 <- function(df, f) {
  fr <- file.path(dirname(f), "rr", sub("\\.csv$", "_rr.csv", basename(f))); if (!file.exists(fr)) return(df)
  rr <- read.csv(fr); rr <- rr[is.finite(rr$rr_ms) & rr$rr_ms > 250 & rr$rr_ms < 2000, ]
  bt <- cumsum(rr$rr_ms) / 1000; bt <- bt + median(rr$time_s - bt)          # beat times on the session clock
  attr(df, "rr") <- clean_rr(data.frame(time_s = bt, rr_ms = rr$rr_ms)); df
}
HU2_FILES <- list.files(es_data_dir("hu2"), pattern = "^HU2_test[0-9]+\\.csv$", full.names = TRUE)
HU2_FILES <- HU2_FILES[order(as.integer(sub("HU2_test([0-9]+)\\.csv", "\\1", basename(HU2_FILES))))]
TEST_DATA <- setNames(lapply(HU2_FILES, function(f) attach_rr_hu2(read_session(read.csv(f)), f)), sprintf("Test %s", sub("HU2_test([0-9]+)\\.csv", "\\1", basename(HU2_FILES))))
SES_FILES <- sort(list.files(es_data_dir("sessions"), pattern = "^S[0-9]+_.*\\.csv$", full.names = TRUE))
ses_name <- function(f) { b <- sub("\\.csv$", "", basename(f)); sprintf("Case %s · %s training", sub("^S([0-9]+)_.*", "\\1", b), sub("^S[0-9]+_", "", b)) }
SES_DATA <- setNames(lapply(SES_FILES, function(f) read_phase_session(read.csv(f), ses_name(f))), vapply(SES_FILES, ses_name, ""))
SES_NOTE <- c("Case 1 · resistance training" = "Resistance circuit: 5 min seated baseline, three rounds of five exercises (squat, bench press, forward lunge, low row, hip thrust; about 30 s each, about 90 s rest, about 135 s between rounds) and 5 min of recovery.",
              "Case 2 · concurrent training" = "Concurrent session: baseline, two sets of five resistance exercises (squat, bench press, forward lunge, low row, stiff-leg deadlift) with longer rests, a 10 min run and 5 min of recovery.",
              "Case 3 · concurrent training" = "Concurrent session: baseline, two rounds of five resistance exercises (squat, bench press, forward lunge, low row, hip thrust), a 10 min run and 6 min of recovery.")
BOOT <- local({
  # Test analyses are cached under the version of the test model; complexity is computed on demand.
  MODEL_VERSION <- "8.0.0"; f <- es_cache_file("es_v8_cache.rds")
  cc <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  res <- if (!is.null(cc) && identical(cc$data, TEST_DATA) && identical(cc$version, MODEL_VERSION)) cc$res else {
    r <- lapply(TEST_DATA, analyse_session, test = FALSE); if (length(r)) try(saveRDS(list(version = MODEL_VERSION, data = TEST_DATA, res = r), es_cache_file("es_v8_cache.rds", write = TRUE)), silent = TRUE); r }
  list(data = TEST_DATA, res = res)
})

TASKS <- local({
  fs <- task_files(); f <- es_cache_file("es_tasks_cache.rds"); ff <- es_data_dir("tasks", "families.csv")
  key <- paste(c(basename(fs), file.size(fs), if (file.exists(ff)) readLines(ff, warn = FALSE)), collapse = "|")
  cc <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  if (!is.null(cc) && identical(cc$key, key) && identical(cc$rules, ES_TASK_RULES)) cc$val else {
    G <- task_trim(lapply(fs, function(x) task_grid(task_read(x)))); R <- lapply(G, task_readings)
    val <- list(G = G, R = R, T = if (length(R)) task_table(R) else NULL); if (length(fs)) try(saveRDS(list(key = key, rules = ES_TASK_RULES, val = val), es_cache_file("es_tasks_cache.rds", write = TRUE)), silent = TRUE); val }
})
THEME <- bs_theme(version = 5, bg = "#ffffff", fg = COL$ink, primary = COL$mag, secondary = COL$purple,
                  base_font = font_collection("Segoe UI", "Helvetica Neue", "Arial", "sans-serif"))
CSS <- ".es-guide{max-width:980px;line-height:1.55}.es-guide table{border-collapse:collapse;margin:.6rem 0}.es-guide th,.es-guide td{border:1px solid #e5e7eb;padding:4px 8px;vertical-align:top}.es-guide h2{font-size:1.4rem}.es-guide h3{font-size:1.15rem;margin-top:1.4rem}.es-guide h4{font-size:1rem;margin-top:1rem}

body{background:#f7f7f9;}
.navbar{border-bottom:1px solid #e5e7eb;}
.card{border:1px solid #e5e7eb;border-radius:10px;box-shadow:none;}
.card-header{background:#ffffff;font-weight:600;color:#1f2937;border-bottom:1px solid #f0f0f3;}
.es-note{font-size:.82rem;color:#6b7280;}
.es-list li{margin-bottom:.35rem;font-size:.92rem;}
.es-trad{border-left:4px solid #9ca3af;padding-left:.8rem;}
.es-sig{border-left:4px solid #9b1150;padding-left:.8rem;}
.es-h{font-size:.8rem;text-transform:uppercase;letter-spacing:.05em;color:#6b7280;margin-bottom:.4rem;font-weight:600;}
.es-kpi-grid{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:.8rem;margin:.5rem 0 1rem;}
.es-kpi{background:#fff;border:1px solid #e5e7eb;border-top:3px solid #9b1150;border-radius:10px;padding:1rem;min-height:132px;}
.es-kpi-title{font-size:.78rem;text-transform:uppercase;letter-spacing:.05em;color:#6b7280;font-weight:700;margin-bottom:.55rem;}
.es-kpi-main{font-size:1.28rem;font-weight:700;color:#1f2937;line-height:1.25;}
.es-kpi-sub{font-size:.82rem;color:#6b7280;margin-top:.35rem;}
.es-insight{border-left:4px solid #9b1150;background:#fff;border-radius:7px;padding:.65rem .85rem;margin:.45rem 0;font-size:.92rem;}
.es-caption{font-size:.78rem;color:#6b7280;}
@media(max-width:900px){.es-kpi-grid{grid-template-columns:repeat(2,minmax(0,1fr));}}
@media(max-width:520px){.es-kpi-grid{grid-template-columns:1fr;}}
.es-footer{font-size:.68rem;color:#6b7280;line-height:1.45;padding:.8rem 1.4rem;border-top:1px solid #e5e7eb;background:#fff;}
table.dataTable{font-size:.82rem;}
.cx-table{width:100%;border-collapse:collapse;font-size:.86rem;background:#fff;}
.cx-table th{font-size:.72rem;text-transform:uppercase;letter-spacing:.05em;color:#6b7280;text-align:left;padding:.5rem;border-bottom:1px solid #e5e7eb;background:#fafafb;}
.cx-table td{padding:.45rem .5rem;border-bottom:1px solid #f0f0f3;vertical-align:top;}
.cxm{font-weight:600;color:#1f2937;width:22%;} .cxr{color:#6b7280;font-size:.78rem;width:34%;} .cxn{font-size:1.05rem;font-weight:700;}
.zb{display:inline-block;font-size:.7rem;padding:.05rem .4rem;border-radius:8px;margin-top:.15rem;}
.z0{background:#f3f4f6;color:#6b7280;} .z2{background:#fef3c7;color:#92400e;} .z3{background:#9b1150;color:#fff;} .zn{background:#fff;color:#9ca3af;border:1px dashed #d1d5db;}
.es-why{background:#fbf3f7;border-left:4px solid #9b1150;padding:.8rem 1rem;border-radius:8px;font-size:.9rem;}
.es-rd{display:grid;grid-template-columns:150px 1fr 1fr;gap:0;border:1px solid #e5e7eb;border-radius:10px;overflow:hidden;background:#fff;}
.es-rd > div{padding:.75rem 1rem;border-bottom:1px solid #f0f0f3;}
.es-rd .hd{font-size:.72rem;text-transform:uppercase;letter-spacing:.06em;color:#6b7280;font-weight:700;background:#fafafb;}
.es-rd .dm{font-weight:700;color:#1f2937;display:flex;align-items:center;}
.es-rd .avg{color:#4b5563;}
.es-rd .big{font-size:1.25rem;font-weight:700;line-height:1.2;}
.es-rd .sub{font-size:.78rem;color:#6b7280;margin-top:.2rem;}
.es-rd .sig{border-left:3px solid #e5e7eb;}
.es-rd .sig.on{border-left:3px solid #9b1150;background:#fbf3f7;}
.es-rd .sig.on .big{color:#9b1150;}
.es-rd.one{grid-template-columns:150px 1fr;}
.es-qrow{display:flex;flex-wrap:wrap;gap:.4rem;margin:.2rem 0 .7rem;}
.es-q{font-size:.76rem;padding:.2rem .55rem;border-radius:12px;border:1px solid #e5e7eb;background:#fff;color:#4b5563;}
.es-q.ok b{color:#166534;} .es-q.no{color:#9ca3af;border-style:dashed;} .es-q.info{background:#f3f4f6;}
.es-takes{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:.8rem;margin:0 0 1rem;}
.es-take{display:block;background:#fff;border:1px solid #e5e7eb;border-top:3px solid #9b1150;border-radius:10px;padding:.8rem 1rem;font-size:.9rem;color:inherit;text-decoration:none;}
.es-take:hover{box-shadow:0 2px 8px rgba(0,0,0,.08);color:inherit;} .es-take:nth-child(1){border-top-color:#6b7280;} .es-take:nth-child(2){border-top-color:#2f5d8a;}
.es-confirm{font-size:.88rem;color:#374151;margin:-.4rem 0 1rem;}
.es-take ul{padding-left:1.1rem;margin:0;} .es-take li{margin-bottom:.3rem;}
.es-take-t{font-size:.74rem;text-transform:uppercase;letter-spacing:.05em;color:#6b7280;font-weight:700;margin-bottom:.4rem;}
@media(max-width:900px){.es-takes{grid-template-columns:1fr;}}
@media(max-width:600px){.es-rd{grid-template-columns:repeat(2,minmax(0,1fr));}.es-rd>.hd{display:none;}.es-rd>.dm{grid-column:1/-1;background:#fafafb;}.es-rd>div{padding:.5rem;}.es-rd .big{font-size:1rem;}}"

CSS <- paste0(CSS, ".es-step{background:#fff;border:1px solid #e5e7eb;border-radius:10px;padding:.8rem 1rem;margin-bottom:.8rem;}.es-step-n{font-size:.72rem;text-transform:uppercase;letter-spacing:.06em;color:#9b1150;font-weight:700;}.cxc{font-size:.76rem;color:#6b7280;}")

# ---------------------------------------------------------------------------
# Session plots
# ---------------------------------------------------------------------------
phase_shapes <- function(df, w = NULL) {
  b <- attr(df, "blocks"); b <- b[b$kind == "exercise", ]
  sh <- lapply(seq_len(nrow(b)), function(k) list(type = "rect", xref = "x", yref = "paper", x0 = b$t0[k] / 60, x1 = b$t1[k] / 60, y0 = 0, y1 = 1,
                                                  fillcolor = COL$work, line = list(width = 0), layer = "below"))
  if (!is.null(w)) sh <- c(sh, lapply(seq_len(nrow(w)), function(k) list(type = "rect", xref = "x", yref = "paper", x0 = df$time_s[w$i0[k]] / 60, x1 = df$time_s[w$i1[k]] / 60,
                                                  y0 = 0, y1 = 1, fillcolor = "rgba(0,0,0,0)", line = list(width = 1, dash = "dot", color = COL$grey), layer = "below")))
  sh
}
plot_phase <- function(df, w = NULL) {
  tm <- df$time_s / 60; P <- list(); yl <- character(0)
  if (has_sig(df$hr_bpm)) { P[[length(P) + 1]] <- plot_ly(x = tm, y = df$hr_bpm, type = "scatter", mode = "lines", line = list(color = COL$hr, width = 1.1), name = "HR (bpm)"); yl <- c(yl, "HR (bpm)") }
  if (has_sig(df$rr_ms)) { P[[length(P) + 1]] <- plot_ly(x = tm, y = df$rr_ms, type = "scatter", mode = "lines", line = list(color = COL$rr, width = .8), name = "RR (ms, 1 Hz)"); yl <- c(yl, "RR (ms)") }
  sm <- Filter(function(s) has_sig(df[[s]]), attr(df, "smo2"))
  if (length(sm)) { p <- plot_ly(); cl <- c(COL$smo2, "#60a5fa"); for (k in seq_along(sm)) p <- add_lines(p, x = tm, y = df[[sm[k]]], line = list(color = cl[(k - 1) %% 2 + 1], width = 1), name = paste("SmO2", sensor_label(sm[k])))
    P[[length(P) + 1]] <- p; yl <- c(yl, "SmO2 (%)") }
  if (!length(P)) return(plotly_empty())
  ax <- setNames(lapply(yl, function(t) list(title = t)), c("yaxis", paste0("yaxis", seq_along(yl))[-1]))
  do.call(layout, c(list(subplot(P, nrows = length(P), shareX = TRUE, titleY = TRUE), hovermode = "x unified",
    legend = list(orientation = "h", y = -0.12), margin = list(l = 60, r = 20, t = 10, b = 40), xaxis = list(title = "Time (min)")), ax)) |>
    with_shapes(phase_shapes(df, w)) |> config(displaylogo = FALSE)
}
plot_repetitions <- function(R, j = NA) {
  if (is.null(R) || !nrow(R)) return(plotly_empty()); cl <- c("1" = "#9ca3af", "2" = COL$mag, "3" = COL$ink, "4" = COL$amber)
  p1 <- plot_ly(); for (k in sort(unique(R$rep))) { d <- R[R$rep == k, ]
    p1 <- add_trace(p1, x = d$t_min, y = d$cost, type = "scatter", mode = "markers", marker = list(size = 10, color = cl[as.character(min(k, 4))]), name = paste("Repetition", k),
                    text = gsub("_", " ", d$exercise), hovertemplate = "%{text}<br>%{x:.1f} min: %{y:.0f} bpm above baseline<extra></extra>") }
  p1 <- add_trace(p1, x = R$t_min, y = R$return_level, type = "scatter", mode = "lines+markers", line = list(color = COL$blue, dash = "dot"), marker = list(size = 5, color = COL$blue), name = "Return level (end of rest)")
  p2 <- plot_ly(R[R$rep >= 2, ], x = ~t_min, y = ~cost_index, type = "bar", marker = list(color = ifelse(R$cost_index[R$rep >= 2] >= ES_REP_RULES$thr, COL$mag, "#d1d5db")), name = "Cost index", showlegend = FALSE, textposition = "none",
                text = ~gsub("_", " ", exercise), hovertemplate = "%{text}: %{y:+.2f}<extra></extra>")
  sh <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, yref = "y2", y0 = ES_REP_RULES$thr, y1 = ES_REP_RULES$thr, line = list(dash = "dot", color = COL$grey, width = 1)))
  if (!is.na(j)) sh <- c(sh, list(list(type = "line", xref = "x", x0 = R$t_min[j], x1 = R$t_min[j], yref = "paper", y0 = 0, y1 = 1, line = list(color = COL$mag, width = 2))))
  subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE, heights = c(.62, .38)) |>
    layout(yaxis = list(title = "bpm above baseline"), yaxis2 = list(title = "Cost index"), xaxis = list(title = "Time (min)"), legend = list(orientation = "h", y = -0.2), margin = list(l = 60, r = 20, t = 10, b = 40)) |>
    with_shapes(sh) |> config(displaylogo = FALSE)
}
rep_table_html <- function(R) {
  if (is.null(R) || !nrow(R)) return(tags$p("No exercise is repeated in this session."))
  f <- function(x, d = 0) if (is.finite(x)) formatC(x, format = "f", digits = d) else "–"
  sm <- grep("_desat$", names(R), value = TRUE)
  tags$table(class = "cx-table", tags$thead(tags$tr(lapply(c("Set", "Cardiac cost (bpm)", "Return level (bpm)", if (length(sm)) "SmO2 desaturation (pp)", "Cost index", "Patterns shared with the first repetition: cross-SampEn HR / SmO2"), tags$th))),
    tags$tbody(lapply(seq_len(nrow(R)), function(k) { r <- R[k, ]
      tags$tr(tags$td(class = "cxm", sprintf("%s · repetition %d", gsub("_", " ", r$exercise), r$rep), tags$div(class = "cxc", sprintf("%.1f min, %d s", r$t_min, as.integer(r$dur_s)))),
        tags$td(f(r$cost)), tags$td(f(r$return_level)), if (length(sm)) tags$td(paste(vapply(sm, function(c) f(r[[c]], 0), ""), collapse = " / ")),
        tags$td(tags$b(if (r$rep == 1) "reference" else sprintf("%+.2f", r$cost_index)), tags$div(class = "cxc", if (r$rep == 1) "" else comment_cost(r$cost_index))),
        tags$td(if (r$rep == 1) tags$span(class = "cxc", sprintf("own pattern: %s / %s", f(r$HR_se1, 2), f(r$SmO2_se1 %||% NA, 2))) else
          tagList(tags$b(sprintf("%s / %s", f(r$HR_xse, 2), f(r$SmO2_xse %||% NA, 2))), tags$div(class = "cxc", comment_xse(r$SmO2_xse %||% r$HR_xse, R$SmO2_se1[R$exercise == r$exercise & R$rep == 1] %||% R$HR_se1[R$exercise == r$exercise & R$rep == 1]))))) })))
}
plot_phase_compare <- function(R) {
  if (is.null(R) || !nrow(R)) return(plotly_empty())
  lv <- c("Baseline", grep("Resistance", unique(R$window), value = TRUE), setdiff(unique(R$window), c("Baseline", "Recovery", grep("Resistance", unique(R$window), value = TRUE))), "Recovery")
  R$window <- factor(R$window, levels = intersect(lv, unique(R$window))); cl <- c("#9b1150", "#2f5d8a", "#b45309", "#166534", "#5b4b8a")
  mk <- function(sig, met, yt, leg) { p <- plot_ly(); cs <- unique(R$case)
    for (k in seq_along(cs)) { d <- R[R$case == cs[k] & R$signal == sig, ]; d <- d[order(d$window), ]
      p <- add_trace(p, x = as.character(d$window), y = d[[met]], type = "scatter", mode = "lines+markers", name = cs[k], legendgroup = cs[k], showlegend = leg,
                     line = list(color = cl[(k - 1) %% 5 + 1]), marker = list(color = cl[(k - 1) %% 5 + 1], size = 8)) }
    layout(p, yaxis = list(title = yt), xaxis = list(categoryorder = "array", categoryarray = levels(R$window))) }
  sigs <- unique(R$signal)
  P <- unlist(lapply(seq_along(sigs), function(j) list(mk(sigs[j], "SampEn", paste(sigs[j], "sample entropy"), j == 1), mk(sigs[j], "DFA_a1", paste(sigs[j], "DFA α1"), FALSE))), recursive = FALSE)
  subplot(P, nrows = length(sigs), titleY = TRUE, margin = .07) |> layout(legend = list(orientation = "h", y = -0.15), margin = list(l = 60, r = 20, t = 10, b = 40)) |> config(displaylogo = FALSE)
}
# Summary rows of a session: conventional reading of what was collected; systems reading only where it can be computed
session_load <- function(df, hr_max = NA_real_, sex = "men") {
  if (!has_sig(df$hr_bpm)) return(NULL); ib <- tail(which(df$kind == "baseline"), 120)
  rest <- if (length(ib)) mean(df$hr_bpm[ib], na.rm = TRUE) else unname(stats::quantile(df$hr_bpm, 0.05, na.rm = TRUE))
  pk <- is.na(hr_max); mx <- if (pk) suppressWarnings(max(mean5(df$hr_bpm), na.rm = TRUE)) else hr_max
  from <- if (any(df$kind != "baseline")) min(df$time_s[df$kind != "baseline"]) else NULL
  L <- load_organisation(df$hr_bpm, df$time_s, rest, mx, from = from, sex = sex); L$hr_max_from_peak <- pk; L
}
# TRIMP of an incremental test: resting HR from the seated rest before the first watt, HRmax = peak of the test (5 s mean)
test_load <- function(df, sex = "men") {
  if (!has_sig(df$hr_bpm) || !any(df$power_w > 0, na.rm = TRUE)) return(NULL); w <- which(df$power_w > 0); i0 <- min(w); i1 <- max(w)
  rest <- if (i0 > 30) mean(df$hr_bpm[max(1, i0 - 120):(i0 - 1)], na.rm = TRUE) else unname(stats::quantile(df$hr_bpm, 0.05, na.rm = TRUE))
  mx <- suppressWarnings(max(mean5(df$hr_bpm[1:i1]), na.rm = TRUE))
  load_organisation(df$hr_bpm[i0:i1], df$time_s[i0:i1], rest, mx, sex = sex)
}
plot_load <- function(df, L) {
  if (is.null(L) || !is.finite(L$trimp)) return(plotly_empty())
  p <- plot_ly(x = L$t / 60, y = L$cum, type = "scatter", mode = "lines", line = list(color = COL$mag, width = 2), name = "Cumulative TRIMP")
  if (length(L$pulse_t)) p <- add_trace(p, x = L$pulse_t / 60, y = approx(L$t, L$cum, L$pulse_t)$y, type = "scatter", mode = "markers", marker = list(color = COL$ink, size = 7, symbol = "line-ns-open"), name = "Load pulse")
  layout(p, xaxis = list(title = "Time (min)"), yaxis = list(title = "Cumulative TRIMP"), legend = list(orientation = "h", y = -0.3), margin = list(l = 60, r = 20, t = 10, b = 40)) |> with_shapes(phase_shapes(df)) |> config(displaylogo = FALSE)
}
session_rows <- function(df, an) {
  C <- an$conv; S <- an$sys; f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
  rows <- list(list(domain = "Session", avg = paste0(f(C$duration_min, 1), " min"),
    avg_sub = sprintf("%d exercise blocks, %s min of exercise: %s", C$n_ex, f(C$ex_min, 1), paste(gsub("_", " ", C$exercises), collapse = ", ")), sig = NULL))
  L <- an$load; if (!is.null(L) && is.finite(L$trimp))
    rows[[length(rows) + 1]] <- list(domain = "Internal load", avg = paste0(f(L$trimp), " TRIMP"),
      avg_sub = paste0(f(L$trimp_min, 2), " per minute over ", f(L$duration_min), " min after baseline · HR reserve from ", f(L$hr_rest), " to ", f(L$hr_max), " bpm · weighting for ", L$sex, if (isTRUE(L$hr_max_from_peak)) " (session peak; enter HRmax for an absolute value)" else ""),
      sig = sprintf("%s pulses per 10 min · burstiness %s · spread %s · evenness %s", f(L$pulses_10min, 1), f(L$burstiness, 2), f(L$spread, 2), f(L$evenness, 2)),
      sig_sub = paste0(comment_burst(L$burstiness), "; ", comment_spread(L$spread), "; ", comment_even(L$evenness), "."))
  win <- function(sig) { d <- S[S$signal == sig, ]; if (!nrow(d)) NULL else d }
  sysline <- function(sig, unit) { d <- win(sig); if (is.null(d)) return(NULL); b <- d[d$kind == "baseline", ][1, ]; o <- d[d$kind != "baseline", ]
    if (!nrow(o) || !is.finite(b$DFA_a1)) return(NULL); e <- o[which(o$kind == "exercise")[length(which(o$kind == "exercise"))] %||% 1, ]
    list(sig = sprintf("SampEn %s → %s · α1 %s → %s", f(b$SampEn, 2), f(e$SampEn, 2), f(b$DFA_a1, 2), f(e$DFA_a1, 2)),
         sig_sub = sprintf("Baseline → %s, ±%s %s. α1: %s. Continuation: %s.", tolower(e$window), f(b$tol, if (unit == "bpm") 2 else 1), unit,
                           sub("\\..*$", "", comment_dfa(e$DFA_a1, sig)), comment_cont(e$Continuation, b$Continuation))) }
  if (is.finite(C$hr_ex %||% NA)) { s <- sysline("HR", "bpm")
    rows[[length(rows) + 1]] <- c(list(domain = "Heart rate", avg = paste0(f(C$hr_ex), " ± ", f(C$hr_ex_sd), " bpm"),
      avg_sub = paste0("mean ± SD in exercise · baseline ", f(C$hr_base), " · peak ", f(C$hr_peak), " bpm",
                       if (is.finite(C$hrr60 %||% NA)) paste0(" · drop 60 s after the last exercise ", f(C$hrr60), " bpm") else "",
                       if (is.finite(C$drop_first %||% NA)) paste0(" · after the first and last rest-preceded block ", f(C$drop_first), " and ", f(C$drop_last), " bpm") else "")), s) }
  if (is.finite(C$rr_base %||% NA)) { s <- sysline("RR", "ms")
    rows[[length(rows) + 1]] <- c(list(domain = "Heart-rate variability", avg = paste0(f(C$rmssd_base), " → ", f(C$rmssd_rec), " ms"),
      avg_sub = paste0("RMSSD, baseline → first 5 min of recovery; mean RR at baseline ", f(C$rr_base), " ms. From RR sampled at 1 Hz: an approximation, not beat-to-beat")), s) }
  for (s in names(C$smo2)) { v <- C$smo2[[s]]
    rows[[length(rows) + 1]] <- list(domain = paste("SmO2", sensor_label(s)), avg = paste0(f(v$ex, 1), "%"),
      avg_sub = paste0("mean in exercise · baseline ", f(v$base, 1), "% · minimum ", f(v$min, 1), "% · in rests ", f(v$rest, 1), "%", if (is.finite(v$rec)) paste0(" · end of recovery ", f(v$rec, 1), "%") else ""), sig = NULL) }
  R <- an$rep; if (!is.null(R) && any(R$rep >= 2)) { j <- an$point; cx <- an$point_ctx
    f1 <- R$rep == 1; f2 <- R$rep >= 2
    rows[[length(rows) + 1]] <- list(domain = "Load, response, recovery",
      avg = paste0(f(mean(R$cost[f1])), " → ", f(mean(R$cost[f2])), " bpm"),
      avg_sub = paste0("cardiac cost per set (mean HR above baseline, set + 60 s): first repetitions → later repetitions of the same exercises · return level between sets ",
                       f(mean(R$return_level[f1])), " → ", f(mean(R$return_level[f2])), " bpm above baseline"),
      sig = if (is.na(j)) "No sustained rise in cost" else sprintf("Cost rose from %s min (%s, repetition %d)", f(R$t_min[j], 1), gsub("_", " ", R$exercise[j]), R$rep[j]),
      sig_sub = if (is.na(j)) "Nominally repeated exercises had a similar cardiac cost." else
        paste0("From this point the nominally repeated exercises cost ", f(100 * (cx$cost_post / cx$cost_pre - 1)), "% more; return level ", f(cx$return_pre), " → ", f(cx$return_post), " bpm",
               if (is.finite(cx$se_pre %||% NA)) paste0("; RR SampEn ", f(cx$se_pre, 2), " → ", f(cx$se_post, 2), " (", if (cx$se_post < cx$se_pre) "more regular" else "less regular", ")") else "", "."),
      flag = !is.na(j)) }
  if (length(C$thb)) rows[[length(rows) + 1]] <- list(domain = "Total haemoglobin", avg = paste(vapply(names(C$thb), function(s) paste0(f(C$thb[[s]][["mean"]], 2)), ""), collapse = " / "),
      avg_sub = paste0("session mean, ", paste(vapply(names(C$thb), sensor_label, ""), collapse = " / "), " (device units)"), sig = NULL)
  rows
}
rows_html <- function(rows, sys) {
  sys <- sys && any(vapply(rows, function(r) !is.null(r$sig), TRUE))
  tags$div(class = paste("es-rd", if (!sys) "one"),
    tags$div(class = "hd", ""), tags$div(class = "hd", "Conventional summary"), if (sys) tags$div(class = "hd sig", "What the systems analysis adds"),
    lapply(rows, function(r) tagList(tags$div(class = "dm", r$domain), tags$div(class = "avg", tags$div(class = "big", r$avg), tags$div(class = "sub", r$avg_sub)),
      if (sys) tags$div(class = paste("sig", if (isTRUE(r$flag)) "on" else ""), if (!is.null(r$sig)) tagList(tags$div(class = "big", r$sig), tags$div(class = "sub", r$sig_sub))))))
}
window_table_html <- function(S) {
  if (is.null(S) || !nrow(S)) return(tags$p("No window of at least 120 s with HR or RR."))
  f <- function(x, d) if (is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
  tags$table(class = "cx-table", tags$thead(tags$tr(lapply(c("Signal · window", "Detrended SD", "Sample entropy (SampEn, m = 2)", "DFA α1 (4–16 s)"), tags$th))),
    tags$tbody(lapply(seq_len(nrow(S)), function(k) { r <- S[k, ]; b <- S[S$signal == r$signal & S$kind == "baseline", ][1, ]; u <- if (r$signal == "HR") "bpm" else "ms"
      tags$tr(tags$td(class = "cxm", paste(r$signal, "·", r$window), tags$div(class = "cxc", sprintf("%.0f s from %.1f min", r$n, r$t0_min))),
        tags$td(f(r$SD, 1), " ", u),
        tags$td(tags$b(f(r$SampEn, 2)), tags$div(class = "cxc", sprintf("±%s %s: %s of %s matching pairs continued (%s%%). %s. At 0.2 SD of this window (size removed): %s%% continued.", f(r$tol, if (u == "bpm") 2 else 1), u, r$A, r$B, f(r$Continuation, 0),
          if (identical(r$kind, "baseline")) comment_cont(r$Continuation) else comment_cont(r$Continuation, b$Continuation), f(r$ContRel, 0)))),
        tags$td(tags$b(f(r$DFA_a1, 2)), tags$div(class = "cxc", comment_dfa(r$DFA_a1, r$signal)))) })))
}

# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------
guide_view <- function() if (file.exists("www/guide.html")) card(fill = FALSE, card_body(class = "es-guide", includeHTML("www/guide.html"))) else NULL
NO_DB <- "The project database (inst/extdata/project in the source folder) was not found. Add a CSV file, or download a template to see the format."
test_page <- card(fill = FALSE, card_body(
  uiOutput("quality"),
  card(fill = FALSE, card_header("Test summary"), uiOutput("readings")),
  uiOutput("takeaways"),
  tags$div(id = "sec-timeline", card(fill = FALSE, card_header(textOutput("timeline_title", inline = TRUE)), plotlyOutput("p_signals2", height = "380px"))),
  conditionalPanel("input.systems_t",
    tags$div(id = "sec-recovery", card(fill = FALSE, card_header("Recovery after cessation"), uiOutput("recovery_ui"))),
    tags$div(id = "sec-dynamics"),
    card(fill = FALSE, card_header("Along the test: what power does not explain"), plotlyOutput("p_dynamics", height = "540px"),
      tags$p(class = "es-note", "Residual = observed minus the response predicted from power. Middle: its SD. Bottom: DFA α1 of the residuals over box sizes of 4–16 s in 120 s windows moved in 30 s steps; dotted lines at 0.5, 1.0 and 1.5. When the file has RR intervals, their α1 (4–16 beats) is drawn dashed.")),
    layout_columns(col_widths = c(7, 5),
      card(fill = FALSE, card_header("What remains after accounting for power?"), uiOutput("cx_table")),
      card(fill = FALSE, card_header("Do heart and muscle still vary together?"), plotlyOutput("p_dcca", height = "290px"),
        tags$p(class = "es-note", "Grey: recorded signals, which share the response to power. Magenta: residuals.")))),
  accordion(open = FALSE,
    accordion_panel("Internal load of the test (TRIMP)", uiOutput("test_trimp"))),
  downloadButton("xlsx", "Export test (XLSX)", class = "btn-outline-secondary my-3")))
ui <- page_navbar(
  title = tags$img(src = "exercisesignal_logo.png", height = "40px"),
  window_title = "ExerciseSignal", theme = THEME, fillable = FALSE, id = "view", selected = "Learn",
  header = tags$head(tags$style(HTML(CSS)), tags$link(rel = "icon", href = "exercisesignal_logo.png")),
  nav_panel("Learn",
    includeHTML("www/lesson-fragment.html"),
    div(class = "eslesson", actionButton("lesson_session", "Explore the exercise sessions"), actionButton("lesson_test", "Explore the ramp test"), actionButton("lesson_tasks", "Explore the exercise tasks"), actionButton("lesson_sets", "Explore the repeated sets"), actionButton("lesson_order", "Try changing the order"))),
  nav_panel("Data",
    layout_sidebar(
      sidebar = sidebar(width = 380,
        tags$div(class = "es-step", tags$div(class = "es-step-n", "1 · What to read"),
          radioButtons("kind", NULL, c("Tests", "Tasks", "Sessions"), inline = TRUE), uiOutput("kind_note")),
        tags$div(class = "es-step", tags$div(class = "es-step-n", "2 · Data"),
          radioButtons("source", NULL, c("Project database" = "db", "Add CSV" = "csv"), inline = TRUE),
          conditionalPanel("input.source == 'db'", selectInput("pick", NULL, choices = NULL, selectize = FALSE), uiOutput("db_note"),
            actionButton("open", "Open", class = "btn-primary")),
          conditionalPanel("input.source == 'csv'",
            textInput("up_name", "Name", "My record"),
            fileInput("csv", NULL, multiple = TRUE, accept = c(".csv", "text/csv"), placeholder = "one or more CSV files"),
            actionButton("analyse", "Analyse and open", class = "btn-primary"),
            tags$div(downloadButton("template", "CSV template", class = "btn-outline-secondary btn-sm mt-2")),
            uiOutput("csv_note")))),
      card(fill = FALSE, card_header(textOutput("preview_title", inline = TRUE)), plotlyOutput("p_preview", height = "460px")),
      card(fill = FALSE, card_header("Blocks"), DTOutput("t_blocks", height = "auto")))),
  nav_panel("Tests",
    layout_columns(col_widths = c(7, 5), selectInput("test", "Test", choices = names(TEST_DATA), width = "100%", selectize = FALSE),
      tags$div(class = "d-flex justify-content-end align-items-end gap-3 mt-2", selectInput("sex_t", "Sex (TRIMP weighting)", c("Men" = "men", "Women" = "women"), width = "150px", selectize = FALSE),
        input_switch("systems_t", "Explore the pattern behind the summary", value = FALSE))),
    navset_card_underline(
      nav_panel("One test", test_page),
      nav_panel("Compare tests",
        selectizeInput("cmp_tests", "Two tests side by side; three or more as a table", choices = names(TEST_DATA), selected = head(names(TEST_DATA), 2), multiple = TRUE, width = "100%"),
        tags$p(class = "es-note", "Each test is a different person: differences are between people, not change over time. One tolerance in bpm is used for every test."),
        uiOutput("cmp_test_body")))),
  nav_panel("Tasks",
    layout_columns(col_widths = c(3, 3, 3, 3), selectInput("tfam", "Exercise family", choices = NULL, width = "100%", selectize = FALSE),
      selectInput("tvar", "Variation", choices = NULL, width = "100%", selectize = FALSE), selectInput("tper", "Person", choices = NULL, width = "100%", selectize = FALSE),
      tags$div(class = "d-flex justify-content-end align-items-end mt-2", input_switch("systems_k", "Explore the pattern behind the summary", value = FALSE))),
    navset_card_underline(
      nav_panel("One bout",
        tags$p(class = "es-note", "A task is one short bout of an exercise variation. The summary gives the conventional readings: how far heart rate rose and how much each muscle site desaturated. The switch above adds three readings of how the response was organised: whether the sites reached similar peak desaturation, whether one side desaturated more, and whether heart rate was still rising in the last 30 s."),
        card(fill = FALSE, card_header("Bout summary"), uiOutput("task_rows")),
        card(fill = FALSE, card_header("Heart rate and muscle oxygenation during the bout"), plotlyOutput("p_task", height = "420px"))),
      nav_panel("Compare variations",
        tags$p(class = "es-note", "Each line is one person across the variations of the family; the magenta mark is the median. Changing the variation changes the constraints of the task, and the response can move between the heart and the muscles and between muscles. The switch above adds whether people agree on the hardest variation and when the difference between muscles appears."),
        selectInput("tmeas", "Measure", choices = NULL, width = "360px", selectize = FALSE),
        card(fill = FALSE, card_header("The same family, different variations"), plotlyOutput("p_task_fam", height = "380px")),
        conditionalPanel("input.systems_k",
        card(fill = FALSE, card_header("Is the hardest variation the same for everyone?"), uiOutput("task_w"), plotlyOutput("p_task_rank", height = "360px")),
        card(fill = FALSE, card_header("Does the difference between muscle sites emerge early or build during the bout?"),
          tags$p(class = "es-note", "For the variation chosen above: desaturation of each muscle (mean of left and right) from the first 5 s, median of the people, with an early window (20–29 s) and a late window (the 10 s that end 10 s before the usual end of the bout). Right, the difference between the two muscles in each window, one line per person. Bouts enter only with valid values at all four sites in at least 80% of the seconds that the first 5 s and each window should contain (seconds missing from the file count as invalid)."),
          uiOutput("task_course_txt"), plotlyOutput("p_task_course", height = "360px"))),
        card(fill = FALSE, card_header("Medians by variation"), tableOutput("t_task_fam"))),
      nav_panel("Add task files",
        tags$p("One CSV per bout, named Family_Person_Variation.csv, with TIME (hh:mm:ss ms), HeartRate(bpm) and up to four SmO2 columns named \"Left …\" and \"Right …\" (decimal commas are accepted). An optional row starting with Stab_Mean holds standing values before the bout."),
        fileInput("tcsv", NULL, multiple = TRUE, accept = c(".csv", "text/csv"), placeholder = "one or more task files"),
        uiOutput("task_up_note")))),
  nav_panel("Sessions",
    layout_columns(col_widths = c(7, 5), selectInput("ses", "Session", choices = names(SES_DATA), width = "100%", selectize = FALSE),
      tags$div(class = "d-flex justify-content-end align-items-end gap-3 mt-2", selectInput("sex_s", "Sex (TRIMP weighting)", c("Men" = "men", "Women" = "women"), width = "150px", selectize = FALSE),
        numericInput("hrmax_s", "HRmax (bpm; empty = session peak)", value = NA, min = 120, max = 230, width = "190px"),
        input_switch("systems_s", "Explore the pattern behind the summary", value = FALSE))),
    navset_card_underline(
      nav_panel("One session",
        uiOutput("ses_note"),
        card(fill = FALSE, card_header("Session summary"), uiOutput("ses_rows")),
        card(fill = FALSE, card_header("Continuous data (shaded: exercise; dotted: fixed windows)"), plotlyOutput("p_ses", height = "460px")),
        card(fill = FALSE, card_header("Internal load of the session and how it was distributed in time"),
          tags$p("TRIMP (Banister): minutes of exercise weighted by the fraction of heart-rate reserve used, with the weighting for men or women chosen above. Load pulses: rises of at least 15 bpm in heart rate that fall back by at least 10 bpm, usually one per set or effort (ticks). Three questions follow. How intermittent? Pulses per 10 min. How regular? Burstiness of the gaps between pulses: −1 when every gap has the same length (a metronome), about 0 when gaps vary as much as random arrivals, towards +1 when pulses come in clusters separated by long gaps. How distributed? Spread of the pulses over five equal parts of the session: 1 when each part holds the same number of pulses, lower when they gather in some parts. Evenness applies the same idea to TRIMP minute by minute."),
          plotlyOutput("p_load", height = "300px")),
        card(fill = FALSE, card_header("Load, response and recovery of each set: did nominally repeated sets cost more?"),
          tags$p("Each set is a perturbation. Cardiac cost: mean HR above the baseline from the start of the set to 60 s after it. Return level: HR above baseline at the end of the following rest. The cost index compares each repetition with the first repetition of the same exercise. The magenta line marks, retrospectively, the first repetition that reaches +0.20 (20% of a typical first-round set) and from which the median of the remaining repetitions also stays at or above +0.20; single later sets may fall below it. These readings use HR only and assume each repetition had the same external load (mass, repetitions, tempo), which the file does not record."),
          plotlyOutput("p_reps", height = "420px"),
          conditionalPanel("input.systems_s", uiOutput("rep_table"),
            tags$p(class = "es-note", "Repeatability of the recorded response: cross-sample entropy of the response to a repetition against the response to the first repetition of the same exercise (each segment from the start of the set to 60 s after it, relative to its own start; one tolerance in units per signal). Lower values mean that more short patterns of the first response continue in the later one; compare with the entropy of the first response with itself. Shared short patterns do not guarantee the same overall shape or peak timing."))),
        conditionalPanel("input.systems_s",
          card(fill = FALSE, card_header("How did fluctuations change across five-minute periods?"), tags$p("Read the spread first, then the percentage of short patterns that continue. Compare like phases and check the tolerance before interpreting a difference."), uiOutput("ses_windows"),
            tags$p(class = "es-note", "Windows of 300 s: the end of baseline, the end of the resistance part, the end of a long exercise block and the start of recovery. Each window is detrended linearly before SD and SampEn (m = 2); DFA detrends within its boxes. Windows are anchored to the periods of the record (marked in the file or found from HR), not to clock times. SampEn uses one tolerance in units for every window of the session, so that changes between windows are not produced by the definition of similar. Read changes between windows of the same person, not absolute values.")))),
      nav_panel("Compare sessions",
        selectizeInput("cmp_ses", "Sessions", choices = names(SES_DATA), selected = names(SES_DATA), multiple = TRUE, width = "100%"),
        uiOutput("cmp_ses_note"),
        card(fill = FALSE, card_header("Conventional summary"), tableOutput("t_cmp_ses_conv")),
        card(fill = FALSE, card_header("Did nominally repeated sets cost more?"), tableOutput("t_cmp_ses_cost")),
        conditionalPanel("input.systems_s",
          card(fill = FALSE, card_header("Fixed windows at one tolerance for every session"), plotlyOutput("p_cmp_ses", height = "460px"), tableOutput("t_cmp_ses_sys"))),
        card(fill = FALSE, card_header("Heart rate of each session"), plotlyOutput("p_cmp_ses_hr", height = "300px"))))),
  nav_panel("Tutorial",
    card(fill = FALSE, card_header("Keep the values, change the order"),
      tags$p("The five series below contain exactly the same 181 values, so their mean, SD, extremes and histogram are identical. Choose two, guess which repeats its local patterns more, then reveal the readings. Move the template (black diamonds) to see how SampEn counts: its first two values match wherever two successive values lie within the tolerance of them (light marks); the matches whose next value also agrees with the template's third (dark marks) survive."),
      layout_columns(col_widths = c(3, 9),
        tags$div(
          selectInput("ord_a", "First series", choices = setNames(names(ORDER_LAB), ORDER_LAB), selected = "B", selectize = FALSE),
          selectInput("ord_b", "Second series", choices = setNames(names(ORDER_LAB), ORDER_LAB), selected = "D", selectize = FALSE),
          sliderInput("ord_i", "Template starts at sample", min = 1, max = ORDER_N - 2, value = 60, step = 1),
          checkboxInput("ord_show", "Reveal the readings", FALSE),
          uiOutput("ord_table")),
        plotlyOutput("p_order", height = "430px")),
      tags$p(class = "es-note", "Tolerance ±1.2 units (0.2 SD) for every series, because the values are the same. Similar continuation = exp(−SampEn). DFA α1 over boxes of 4–16 samples.")),
    guide_view()),
  footer = tags$div(class = "es-footer",
    tags$div(sprintf("ExerciseSignal %s - research use; the interpretations have not been validated against outcomes.", ES_SIGNAL_VERSION)),
    tags$div(FUNDING_TEXT))
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------
server <- function(input, output, session) {
  store <- reactiveValues(tdata = BOOT$data, tres = BOOT$res, sdata = SES_DATA, kG = TASKS$G, kR = TASKS$R, kT = TASKS$T)
  observeEvent(input$lesson_session, {
    available <- names(store$sdata)
    target <- available[startsWith(available, "Case 2")]
    if (length(target)) updateSelectInput(session, "ses", selected = target[1])
    nav_select("view", "Sessions", session = session)
  })
  observeEvent(input$lesson_test, {
    if ("Test 10" %in% names(store$tdata)) updateSelectInput(session, "test", selected = "Test 10")
    nav_select("view", "Tests", session = session)
  })
  observeEvent(input$lesson_order, nav_select("view", "Tutorial", session = session))
  observeEvent(input$lesson_tasks, { updateSelectInput(session, "tfam", selected = "Squat"); nav_select("view", "Tasks", session = session) })
  observeEvent(input$lesson_sets, { t <- names(store$sdata)[startsWith(names(store$sdata), "Case 1")]
    if (length(t)) updateSelectInput(session, "ses", selected = t[1]); nav_select("view", "Sessions", session = session) })
  cxc <- new.env(parent = emptyenv())
  KIND <- reactive(input$kind %||% "Tests")
  items <- function(k) if (k == "Tests") names(store$tdata) else if (k == "Tasks") (if (is.null(store$kT)) character(0) else sort(unique(store$kT$family))) else names(store$sdata)
  observe({ ch <- items(KIND()); updateSelectInput(session, "pick", choices = ch, selected = if (isTRUE(isolate(input$pick) %in% ch)) isolate(input$pick) else ch[1]) })
  observe(updateSelectInput(session, "test", choices = names(store$tdata), selected = if (isTRUE(isolate(input$test) %in% names(store$tdata))) isolate(input$test) else names(store$tdata)[1]))
  observe(updateSelectInput(session, "ses", choices = names(store$sdata), selected = if (isTRUE(isolate(input$ses) %in% names(store$sdata))) isolate(input$ses) else names(store$sdata)[1]))
  output$kind_note <- renderUI(tags$p(class = "es-note", if (KIND() == "Tests") "Incremental tests with power: the response is read against the load, then what the load does not explain."
                                      else if (KIND() == "Tasks") "Exercise tasks: short bouts of the variations of an exercise family; how the response is shared between heart and muscles, when the difference between muscles appears, and how people differ."
                                      else "Exercise sessions: internal load and its organisation, set by set responses and recovery, and windows of comparable phases."))
  output$db_note <- renderUI(if (!length(items(KIND()))) tags$p(class = "es-note", NO_DB) else tags$p(class = "es-note", if (KIND() == "Tests") sprintf("Project database: %d incremental cycling tests.", length(TEST_DATA)) else if (KIND() == "Tasks") sprintf("%d bouts of %d people in six exercise families.", length(TASKS$R), length(unique(TASKS$T$person))) else sprintf("%d real exercise sessions.", length(SES_DATA))))
  output$csv_note <- renderUI(tags$div(class = "es-note mt-2", if (KIND() == "Tests")
    "Required: time_s and power_w (W). Optional: hr_bpm, smo2_pct, srpe and rr_ms (beat-to-beat intervals, one row per beat)."
    else if (KIND() == "Tasks") "Add task files on the Tasks page (Add task files)."
    else "Required: time_s and at least one of hr_bpm, rr_ms or smo2_*. Optional: phase (baseline, exercise names, rest, recovery), segment_id and thb_*. Without a phase column, baseline, bouts of exercise and recovery are found from heart rate."))
  observeEvent(input$open, { req(input$pick)
    if (KIND() == "Tests") { updateSelectInput(session, "test", selected = input$pick); nav_select("view", "Tests", session = session) }
    else if (KIND() == "Tasks") { updateSelectInput(session, "tfam", selected = input$pick); nav_select("view", "Tasks", session = session) }
    else { updateSelectInput(session, "ses", selected = input$pick); nav_select("view", "Sessions", session = session) } })
  observeEvent(input$analyse, {
    req(input$csv); nm0 <- trimws(input$up_name); if (!nzchar(nm0)) nm0 <- "My record"; files <- input$csv; added <- character(0)
    withProgress(message = "Analysing", value = 0, for (i in seq_len(nrow(files))) {
      incProgress(1 / nrow(files), detail = files$name[i])
      raw <- tryCatch(read.csv(files$datapath[i], check.names = FALSE), error = function(e) NULL)
      if (is.null(raw)) { showNotification(paste("Could not read", files$name[i]), type = "error"); next }
      nm <- make.unique(c(items(KIND()), paste(nm0, "-", sub("\\.csv$", "", files$name[i]))))[length(items(KIND())) + 1]
      ok <- tryCatch({ if (KIND() == "Tests") { df <- read_session(raw); store$tdata[[nm]] <- df; store$tres[[nm]] <- analyse_session(df, test = FALSE) }
                       else store$sdata[[nm]] <- read_phase_session(raw, nm); TRUE },
                     error = function(e) { showNotification(paste(files$name[i], ":", conditionMessage(e)), type = "error"); FALSE })
      if (ok) added <- c(added, nm) })
    if (length(added)) { if (KIND() == "Tests") { updateSelectInput(session, "test", choices = names(store$tdata), selected = added[1]); nav_select("view", "Tests", session = session) }
      else { updateSelectInput(session, "ses", choices = names(store$sdata), selected = added[1]); nav_select("view", "Sessions", session = session) }
      showNotification(sprintf("Added %d file(s).", length(added)), type = "message") }
  })
  output$template <- downloadHandler(function() if (KIND() == "Tests") "exercisesignal_test_template.csv" else "exercisesignal_session_template.csv", function(file) {
    if (KIND() == "Tests") { d <- sim_session(list(), 1)[1:600, ]; d <- d[, intersect(c("time_s", "power_w", "hr_bpm", "smo2_pct"), names(d))] }
    else { t <- 1:900; ph <- c(rep("baseline", 300), rep(c(rep("squat", 30), rep("rest", 90)), 3), rep("recovery", 240))
      d <- data.frame(time_s = t, phase = ph, hr_bpm = round(70 + 50 * (ph == "squat") + rnorm(900, 0, 2)), rr_ms = NA, smo2_sensor1_pct = round(60 - 20 * (ph == "squat") + rnorm(900), 1)); d$rr_ms <- round(60000 / d$hr_bpm) }
    write.csv(d, file, row.names = FALSE, na = "") })
  # Data: preview of the record chosen in the database
  PREV <- reactive({ req(input$pick); k <- KIND(); validate(need(input$pick %in% items(k), NO_DB)); list(k = k, nm = input$pick) })
  output$preview_title <- renderText({ p <- PREV(); paste(p$nm, if (p$k == "Tests") "(shaded: work found from power)" else if (p$k == "Tasks") "(HR rise by variation; one line per person)" else "(shaded: exercise blocks)") })
  output$p_preview <- renderPlotly({ p <- PREV(); if (p$k == "Tests") plot_signals(store$tdata[[p$nm]], store$tres[[p$nm]]$seg) else if (p$k == "Tasks") plot_task_family(store$kT[store$kT$family == p$nm, ], "hr_rise", "HR rise (bpm)") else plot_phase(store$sdata[[p$nm]]) })
  output$t_blocks <- renderDT({ p <- PREV(); if (p$k == "Sessions") return(dt_plain(phase_blocks_table(store$sdata[[p$nm]]), page = TRUE))
    if (p$k == "Tasks") { T <- store$kT[store$kT$family == p$nm, ]; return(dt_plain(data.frame(Variation = gsub("_", " ", names(table(T$variation))), Bouts = as.integer(table(T$variation)), check.names = FALSE))) }
    b <- store$tres[[p$nm]]$traditional$bouts; dt_plain(data.frame(Bout = b$bout, `Work (s)` = b$work_s, `Power (W)` = paste(b$mean_power, "±", b$sd_power), `HR (bpm)` = paste(b$mean_hr, "±", b$sd_hr), `Peak HR` = b$peak_hr, check.names = FALSE)) })

  # Tests
  TT <- reactive({ validate(need(length(store$tdata) > 0, NO_DB), need(input$test %in% names(store$tdata), "Choose a test")); input$test })
  SYS <- reactive(isTRUE(input$systems_t %||% TRUE))
  D <- reactive(store$tdata[[TT()]]); A <- reactive(store$tres[[TT()]]); CX <- reactive(cx_for(TT()))
  cx_for <- function(l) { if (!is.null(cxc[[l]])) return(cxc[[l]]); r <- withProgress(message = "Computing dynamics", analyse_complexity(store$tdata[[l]], store$tres[[l]], nsurr = 0)); cxc[[l]] <- r; r }
  output$quality <- renderUI(quality_strip(D(), A()))
  output$readings <- renderUI(rows_html(two_readings(A(), if (SYS()) CX() else NULL), SYS()))
  output$takeaways <- renderUI({ k <- session_takeaways(D(), A(), if (SYS()) CX() else NULL)
    box <- function(t, href, body) tags$a(class = "es-take", href = href, tags$div(class = "es-take-t", t), body); off <- tags$p(class = "es-note", "Switch on the complexity layer to answer it.")
    tagList(tags$div(class = "es-takes", box("1 · What magnitude was reached?", "#sec-timeline", tags$ul(lapply(k$mag, tags$li))),
      box("2 · Did the response follow the load?", "#sec-recovery", if (SYS()) tags$ul(lapply(head(k$fol, 3), tags$li)) else off),
      box("3 · What does the load not explain?", "#sec-dynamics", if (SYS()) tags$ul(lapply(head(k$ord, 4), tags$li)) else off)),
      if (SYS()) tags$p(class = "es-confirm", tags$b("What would confirm it: "), k$nxt)) })
  output$timeline_title <- renderText(if (SYS()) "Timeline with the response predicted from power (dashed)" else "Timeline")
  output$p_signals2 <- renderPlotly(if (SYS()) plot_signals(D(), A()$seg, A()$model_hr, A()$model_smo2) else plot_signals(D(), A()$seg))
  output$recovery_ui <- renderUI({ k <- A()$kinetics; lb <- nrow(k); f <- function(x) if (length(x) && is.finite(x)) sprintf("%.0f s", x) else "not identified"
    tags$p(sprintf("Recovery time constant after cessation: HR %s, SmO2 reoxygenation %s.", f(k$hr_tau_off[lb]), f(k$smo2_tau_reox[lb])),
           tags$span(class = "es-note", " Identified when the 95% profile interval is closed and its upper limit is below three time constants.")) })
  output$p_dynamics <- renderPlotly(plot_dynamics(CX(), D(), A()))
  output$cx_table <- renderUI(tagList(cx_table_html(CX()$profile),
    if (!is.null(CX()$rr)) tags$p(class = "es-note mt-2", sprintf("RR intervals (not load-adjusted): DFA α1 over 4–16 beats = %s (%s), from %d beats after the first 180 s.",
      fmt(CX()$rr$DFA_a1, 2), sub("\\..*$", "", comment_dfa(CX()$rr$DFA_a1)), CX()$rr$n_beats))))
  output$p_dcca <- renderPlotly(plot_dcca(CX()))
  output$test_trimp <- renderUI({ L <- test_load(D(), input$sex_t %||% "men"); f <- function(x, d = 0) if (is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
    if (is.null(L)) return(tags$p("Heart rate is needed.")); tags$p(sprintf("TRIMP %s units over %s min of exercise (%s per minute), from %s bpm at rest to %s bpm at the peak of the test (weighting for %s). In an exhaustive test the peak approximates maximal HR, so this value can anchor the TRIMP of the person's sessions.",
      f(L$trimp), f(L$duration_min, 1), f(L$trimp_min, 2), f(L$hr_rest), f(L$hr_max), L$sex)) })
  HAS_XLSX <- requireNamespace("writexl", quietly = TRUE)   # absent in some browser (WebAssembly) builds: the export falls back to CSV
  output$xlsx <- downloadHandler(function() paste0("exercisesignal_", gsub("[^A-Za-z0-9]+", "_", TT()), if (HAS_XLSX) ".xlsx" else "_conventional.csv"), function(file) { a <- A(); cx <- CX()
    if (!HAS_XLSX) return(utils::write.csv(a$traditional$session, file, row.names = FALSE))
    writexl::write_xlsx(list(conventional = a$traditional$session, response_to_load = a$summary, recovery = a$kinetics, residual_whole_stretch = cx$profile,
      coupling_dcca = cx$coupling$dcca %||% data.frame(), samples = cbind(D(), a$seg, hr_predicted = a$model_hr$fitted %||% NA, smo2_predicted = a$model_smo2$fitted %||% NA)), file) })
  # Compare tests
  CT <- reactive({ s <- intersect(input$cmp_tests, names(store$tdata)); validate(need(length(s) >= 2, "Choose at least two tests.")); s })
  hr_stretch <- function(l) cx_series(store$tdata[[l]], store$tres[[l]])$HR
  common_tol <- function(ls) { v <- vapply(ls, function(l) { x <- hr_stretch(l); if (length(x) >= ES_CX_RULES$min_n) sd(x) else NA_real_ }, numeric(1)); if (any(is.finite(v))) 0.2 * median(v, na.rm = TRUE) else NA_real_ }
  cont_at <- function(l, tol) { x <- hr_stretch(l); if (!is.finite(tol) || length(x) < ES_CX_RULES$min_n) return(sampen_report(numeric(0), 1)); sampen_report(x, tol) }
  output$cmp_test_body <- renderUI({ s <- CT()
    if (length(s) == 2) return(tagList(card(fill = FALSE, card_header("Conventional summary and complexity layer, side by side"), tableOutput("t_cmp"))))
    card(fill = FALSE, card_header("Indicators by test"), tableOutput("t_long"), uiOutput("t_long_note")) })
  output$t_cmp <- renderTable({ s <- CT(); req(length(s) == 2); a <- store$tres[[s[1]]]; b <- store$tres[[s[2]]]; tab <- compare_table(a, b, "First", "Second")
    tab$View[tab$View == "Response to load"] <- "Complexity layer: response to power"
    if (SYS()) { ca <- complexity_summary(cx_for(s[1])); cb <- complexity_summary(cx_for(s[2])); ks <- c("hr_dfa_a1", "smo2_dfa_a1", "rho_res_32")
      tol <- common_tol(s); qa <- cont_at(s[1], tol); qb <- cont_at(s[2], tol)
      pc <- function(q) if (is.finite(q$continuation)) sprintf("%.0f%% (%s of %s)", 100 * q$continuation, q$A, q$B) else "n/a"
      tab <- rbind(tab, data.frame(View = "Complexity layer: beyond the load", Measure = sprintf("HR residual, similar continuation at ±%.2f bpm", tol), First = pc(qa), Second = pc(qb),
        `Second minus first` = if (is.finite(qa$continuation) && is.finite(qb$continuation)) sprintf("%+.0f points", 100 * (qb$continuation - qa$continuation)) else "n/a", check.names = FALSE),
        data.frame(View = "Complexity layer: beyond the load", Measure = long_ind(load_lab(a))$label[match(ks, LONG_IND$key)], First = fmt(unlist(ca[ks]), 2), Second = fmt(unlist(cb[ks]), 2),
          `Second minus first` = fmt(unlist(cb[ks]) - unlist(ca[ks]), 2), check.names = FALSE)) }
    tab[!(tab$First == "n/a" & tab$Second == "n/a"), ] }, striped = TRUE, hover = TRUE, spacing = "xs", width = "100%")
  LONG <- reactive({ s <- CT(); L <- do.call(rbind, lapply(s, function(l) session_row(store$tres[[l]], if (SYS()) cx_for(l) else NULL, hr_zones(store$tdata[[l]], store$tres[[l]]$seg, max(store$tdata[[l]]$hr_bpm, na.rm = TRUE)))))
    L$date <- as.Date(NA); L$label <- s; L$reference <- TRUE
    if (SYS()) { tol <- common_tol(s); L$hr_cont <- vapply(s, function(l) 100 * cont_at(l, tol)$continuation, numeric(1)); attr(L, "tol") <- tol }; L })
  output$t_long <- renderTable(session_table(LONG(), load_lab(store$tres[[CT()[1]]])), striped = TRUE, hover = TRUE, spacing = "xs", width = "100%", align = "l")
  output$t_long_note <- renderUI({ tol <- attr(LONG(), "tol"); if (is.finite(tol %||% NA)) tags$p(class = "es-note", sprintf("Similar continuation at one tolerance for every test: ±%.2f bpm (0.2 × the median residual SD of the tests shown).", tol)) })

  # Sessions
  SS <- reactive({ validate(need(length(store$sdata) > 0, NO_DB), need(input$ses %in% names(store$sdata), "Choose a session")); input$ses })
  SYSS <- reactive(isTRUE(input$systems_s %||% TRUE))
  SD_ <- reactive(store$sdata[[SS()]]); HRMAX <- reactive({ v <- input$hrmax_s; if (is.null(v) || !is.finite(v)) NA_real_ else v })
  SA <- reactive({ a <- analyse_phase_session(SD_()); a$load <- session_load(SD_(), HRMAX(), input$sex_s %||% "men"); a$rep <- phase_repetitions(SD_()); a$point <- cost_point(a$rep); a$point_ctx <- cost_context(SD_(), a$rep, a$point); a })
  output$p_reps <- renderPlotly(plot_repetitions(SA()$rep, SA()$point))
  output$p_load <- renderPlotly(plot_load(SD_(), SA()$load))
  output$rep_table <- renderUI(rep_table_html(SA()$rep))
  output$ses_note <- renderUI(tags$p(class = "es-note", SES_NOTE[SS()] %|na|% "Uploaded session.", if (isTRUE(attr(SD_(), "auto_periods"))) " Periods (baseline, bouts, rests, recovery) were found from heart rate because the file has no phase column; check them in the plot." else "", " Signals at 1 Hz. RR is given once per second in these files, so RR-based readings are approximations of beat-to-beat analysis.",
    if (has_sig(SD_()$rr_ms)) sprintf(" %.1f%% of RR samples were more than 20%% from the running median and were interpolated.", 100 * (attr(SD_(), "rr_corrected") %||% 0))))
  output$ses_rows <- renderUI(rows_html(session_rows(SD_(), SA()), SYSS()))
  output$p_ses <- renderPlotly(plot_phase(SD_(), if (SYSS()) SA()$windows else NULL))
  output$ses_windows <- renderUI(window_table_html(SA()$sys))
  CS <- reactive({ s <- intersect(input$cmp_ses, names(store$sdata)); validate(need(length(s) >= 2, "Choose at least two sessions.")); s })
  CSYS <- reactive({ s <- CS(); dfs <- store$sdata[s]; tol <- list(HR = phase_tol(dfs, "hr_bpm"), RR = phase_tol(dfs, "rr_ms"))
    R <- do.call(rbind, lapply(s, function(l) { x <- phase_systems(store$sdata[[l]], tol); if (is.null(x)) NULL else cbind(case = sub(" ·.*$", "", l), x) })); attr(R, "tol") <- tol; R })
  output$cmp_ses_note <- renderUI(tags$div(class = "es-why mb-2", tags$b("Comparability: "), "each session is a different person and the content differs (resistance circuit against concurrent sessions). Compare windows of the same kind (baseline, end of the resistance part, end of the run, recovery); the tolerance is the same for every session."))
  output$t_cmp_ses_conv <- renderTable({ s <- CS(); f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else NA_character_
    C <- lapply(s, function(l) { c0 <- phase_conventional(store$sdata[[l]]); L <- session_load(store$sdata[[l]], HRMAX(), input$sex_s %||% "men"); c(c0, if (!is.null(L)) L[c("trimp", "pulses_10min", "burstiness", "spread")]) })
    m <- list("Duration (min)" = function(c) f(c$duration_min, 1), "Exercise time (min)" = function(c) f(c$ex_min, 1), "HR at baseline (bpm)" = function(c) f(c$hr_base),
              "HR in exercise, mean (bpm)" = function(c) f(c$hr_ex), "HR peak (bpm)" = function(c) f(c$hr_peak), "HR drop 60 s after the last exercise (bpm)" = function(c) f(c$hrr60),
              "RMSSD baseline / recovery (ms, 1 Hz RR)" = function(c) if (is.finite(c$rmssd_base %||% NA)) paste(f(c$rmssd_base), "/", f(c$rmssd_rec)) else NA_character_,
              "TRIMP (session peak as HRmax unless entered)" = function(c) f(c$trimp, 0),
              "Load pulses per 10 min · burstiness · spread" = function(c) if (is.finite(c$pulses_10min %||% NA)) paste(f(c$pulses_10min, 1), "·", f(c$burstiness, 2), "·", f(c$spread, 2)) else NA_character_,
              "SmO2 minimum, sensor 1 / sensor 2 (%)" = function(c) if (length(c$smo2)) paste(vapply(c$smo2, function(v) f(v$min, 1), ""), collapse = " / ") else NA_character_)
    d <- data.frame(Measure = names(m), sapply(C, function(c) vapply(m, function(g) g(c) %||% NA_character_, "")), check.names = FALSE); names(d)[-1] <- s
    d[rowSums(!is.na(d[, -1, drop = FALSE])) > 0, ] }, striped = TRUE, hover = TRUE, spacing = "xs", width = "100%", na = "not recorded")
  output$p_cmp_ses <- renderPlotly(plot_phase_compare(CSYS()))
  output$t_cmp_ses_cost <- renderTable({ s <- CS(); f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else "–"
    do.call(rbind, lapply(s, function(l) { d <- store$sdata[[l]]; R <- phase_repetitions(d); if (is.null(R) || !any(R$rep >= 2)) return(data.frame(Session = l, `Cost per set, first → later repetitions (bpm)` = "no repeated exercise", `Point (retrospective, index ≥ +0.20)` = "–",
        `Return level before → after (bpm)` = "–", `RR SampEn 300 s before → after` = "–", check.names = FALSE))
      j <- cost_point(R); cx <- cost_context(d, R, j)
      data.frame(Session = l, `Cost per set, first → later repetitions (bpm)` = paste(f(mean(R$cost[R$rep == 1])), "→", f(mean(R$cost[R$rep >= 2]))),
        `Point (retrospective, index ≥ +0.20)` = if (is.na(j)) "none" else sprintf("%s min, %s %d", f(R$t_min[j], 1), gsub("_", " ", R$exercise[j]), R$rep[j]),
        `Return level before → after (bpm)` = if (is.na(j)) "–" else paste(f(cx$return_pre), "→", f(cx$return_post)),
        `RR SampEn 300 s before → after` = if (is.na(j) || !is.finite(cx$se_pre %||% NA)) "–" else paste(f(cx$se_pre, 2), "→", f(cx$se_post, 2)), check.names = FALSE) })) },
    striped = TRUE, hover = TRUE, spacing = "xs", width = "100%")
  output$t_cmp_ses_sys <- renderTable({ R <- CSYS(); tol <- attr(R, "tol"); f <- function(x, d) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "n/a")
    data.frame(Case = R$case, Signal = R$signal, Window = R$window, `SampEn` = f(R$SampEn, 2), `Continuation (%)` = f(R$Continuation, 0), `At 0.2 SD of the window (%)` = f(R$ContRel, 0), `DFA α1` = f(R$DFA_a1, 2), `Detrended SD` = f(R$SD, 1), check.names = FALSE) },
    striped = TRUE, hover = TRUE, spacing = "xs", width = "100%", caption = "Tolerance: 0.2 × the median SD of the detrended baseline windows of the sessions shown.")
  output$p_cmp_ses_hr <- renderPlotly({ s <- CS(); p <- plot_ly(); cl <- c("#9b1150", "#2f5d8a", "#b45309", "#166534")
    for (k in seq_along(s)) { d <- store$sdata[[s[k]]]; p <- add_lines(p, x = d$time_s / 60, y = d$hr_bpm, name = s[k], line = list(color = cl[(k - 1) %% 4 + 1], width = 1)) }
    layout(p, xaxis = list(title = "Time (min)"), yaxis = list(title = "HR (bpm)"), legend = list(orientation = "h", y = -0.25)) |> config(displaylogo = FALSE) })

  # Tasks
  observe({ T <- store$kT; ch <- if (is.null(T)) character(0) else sort(unique(T$family)); updateSelectInput(session, "tfam", choices = ch, selected = if (isTRUE(isolate(input$tfam) %in% ch)) isolate(input$tfam) else ch[1]) })
  SYSK <- reactive(isTRUE(input$systems_k))
  TF <- reactive({ validate(need(!is.null(store$kT), "No task files found.")); req(input$tfam); store$kT[store$kT$family == input$tfam, ] })
  observe({ T <- TF(); v <- sort(unique(T$variation)); updateSelectInput(session, "tvar", choices = setNames(v, gsub("_", " ", v)), selected = if (isTRUE(isolate(input$tvar) %in% v)) isolate(input$tvar) else v[1])
    p <- sort(unique(T$person)); updateSelectInput(session, "tper", choices = p, selected = if (isTRUE(isolate(input$tper) %in% p)) isolate(input$tper) else p[1])
    m <- task_measures(T, SYSK()); updateSelectInput(session, "tmeas", choices = m, selected = if (isTRUE(isolate(input$tmeas) %in% m)) isolate(input$tmeas) else m[1]) })
  TK <- reactive({ req(input$tvar, input$tper); i <- which(vapply(store$kR, function(r) identical(r$family, input$tfam) && identical(r$variation, input$tvar) && identical(r$person, input$tper), TRUE))
    validate(need(length(i) == 1, "This person has no file for this variation.")); i })
  output$task_rows <- renderUI(rows_html(task_rows_ui(store$kR[[TK()]]), SYSK()))
  output$p_task <- renderPlotly(plot_task_bout(store$kG[[TK()]]))
  MEAS <- reactive({ m <- task_measures(TF(), SYSK()); req(input$tmeas %in% m); list(key = input$tmeas, lab = names(m)[m == input$tmeas]) })
  output$p_task_fam <- renderPlotly({ M <- MEAS(); plot_task_family(TF(), M$key, M$lab) })
  CON <- reactive(task_concordance(TF(), MEAS()$key))
  output$task_w <- renderUI({ k <- CON(); tags$p(sprintf("First choice: %s, largest in %d of %d people with data. Kendall's W for the order of all variations = %s, on the %d people with every variation (%s). All first choices: %s.",
    gsub("_", " ", names(k$top)[which.max(k$top)]), max(k$top), sum(k$top), if (is.finite(k$W)) sprintf("%.2f", k$W) else "n/a", k$n, comment_w(k$W),
    paste(sprintf("%s %d", gsub("_", " ", names(k$top)), as.integer(k$top))[k$top > 0], collapse = ", ")), tags$span(class = "es-note", " People can agree on the first choice and disagree on the rest. W describes agreement between these people in one bout per variation; it is not a test, and how far the order would repeat on another day is unknown.")) })
  output$p_task_rank <- renderPlotly(plot_task_ranks(CON(), MEAS()$lab))
  KC <- reactive({ req(input$tvar); i <- which(vapply(store$kR, function(r) identical(r$family, input$tfam) && identical(r$variation, input$tvar), TRUE)); task_site_course(store$kG[i]) })
  output$task_course_txt <- renderUI({ k <- KC(); if (is.null(k)) return(tags$p("Not available for this variation (two muscle pairs and bouts long enough for two separate windows are needed)."))
    f <- function(x) if (is.finite(x)) sprintf("%.1f", x) else "n/a"
    tags$p(sprintf("%s minus %s, median of %d of %d people with valid data: %s pp early, %s pp late (median change within people %s pp; first minus second higher late than early in %d of %d).",
                   k$site_a, k$site_b, k$n_valid, k$n, f(k$med_early), f(k$med_late), f(k$med_change), k$n_up, k$n_valid)) })
  output$p_task_course <- renderPlotly(plot_task_course(KC()))
  output$t_task_fam <- renderTable({ T <- TF(); m <- task_measures(T, SYSK()); v <- sort(unique(T$variation))
    d <- data.frame(Variation = gsub("_", " ", v), Bouts = vapply(v, function(x) sum(T$variation == x), 0L), check.names = FALSE)
    for (k in seq_along(m)) d[[names(m)[k]]] <- vapply(v, function(x) { y <- T[[m[k]]][T$variation == x]; if (any(is.finite(y))) formatC(stats::median(y, na.rm = TRUE), format = "f", digits = if (m[k] == "local_spread") 2 else 0) else "–" }, "")
    d }, striped = TRUE, hover = TRUE, spacing = "xs", width = "100%")
  observeEvent(input$tcsv, { f <- input$tcsv; added <- 0
    for (i in seq_len(nrow(f))) { ok <- tryCatch({ tmp <- file.path(tempdir(), f$name[i]); file.copy(f$datapath[i], tmp, overwrite = TRUE); g <- task_grid(task_read(tmp)); r <- task_readings(g)
        store$kG <- c(store$kG, list(g)); store$kR <- c(store$kR, list(r)); TRUE }, error = function(e) { showNotification(paste(f$name[i], ":", conditionMessage(e)), type = "error"); FALSE })
      if (ok) added <- added + 1 }
    if (added) { store$kT <- task_table(store$kR); showNotification(sprintf("Added %d task file(s).", added), type = "message") } })
  output$task_up_note <- renderUI(tags$p(class = "es-note", sprintf("%d bouts available.", length(store$kR))))

  # Guide: keep the values, change the order
  output$p_order <- renderPlotly({
    tol <- 0.2 * sd(ORDER$A); i <- input$ord_i %||% 60; mk <- function(k) {
      x <- ORDER[[k]]; mt <- order_matches(x, i, tol); t <- seq_along(x) - 1
      pts <- function(p, j, col, sz, sym = "circle") if (length(j)) add_trace(p, x = t[j], y = x[j], type = "scatter", mode = "markers", inherit = FALSE, marker = list(color = col, size = sz, symbol = sym), showlegend = FALSE) else p
      plot_ly(x = t, y = x, type = "scatter", mode = "lines", line = list(color = "#4b5563", width = 1), name = ORDER_LAB[[k]], showlegend = FALSE) |>
        pts(c(mt$m2, mt$m2 + 1), "#f9a8d4", 7) |> pts(c(mt$m3, mt$m3 + 1, mt$m3 + 2), "#9b1150", 7) |> pts(i:(i + 2), "#111827", 9, "diamond") |>
        layout(yaxis = list(title = ORDER_LAB[[k]], titlefont = list(size = 11)),
               annotations = list(list(text = sprintf("this template: %d matches at 2 points, %d still at 3", length(mt$m2), length(mt$m3)), x = 1, xref = "paper", y = 1.08, yref = "paper", showarrow = FALSE, xanchor = "right", font = list(size = 11)))) }
    subplot(mk(input$ord_a %||% "B"), mk(input$ord_b %||% "D"), nrows = 2, shareX = TRUE, titleY = TRUE) |> layout(xaxis = list(title = "Sample")) })
  output$ord_table <- renderUI({ req(isTRUE(input$ord_show)); tol <- 0.2 * sd(ORDER$A)
    row <- function(k) { x <- ORDER[[k]]; q <- sampen_report(x, tol)
      tags$tr(tags$td(k), tags$td(sprintf("%.0f%%", 100 * q$continuation)), tags$td(sprintf("%.2f", q$value)), tags$td(sprintf("%.2f", as.numeric(dfa(x, smin = 4, smax = 16, k = 8))))) }
    tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th(""), tags$th("Continuation"), tags$th("SampEn"), tags$th("α1"))), tags$tbody(lapply(unique(c(input$ord_a, input$ord_b)), row))) })
}
shinyApp(ui, server)
