# =============================================================================
# ExerciseSignal 1.0 - load, response and recovery in exercise tests, exercise tasks and exercise sessions, read conventionally and with
# a systems view. Demonstration with the project database only (no uploads); updated versions are released with a change log (CHANGES.md).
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
SES_LAB <- c("1" = "resistance circuit", "2" = "concurrent session", "3" = "concurrent circuit")
ses_name <- function(f) { k <- sub("^S([0-9]+)_.*", "\\1", basename(f)); l <- unname(SES_LAB[k]); sprintf("Case %s \u00b7 %s", k, if (is.na(l)) gsub("^S[0-9]+_|\\.csv$", "", basename(f)) else l) }
SES_DATA <- setNames(lapply(SES_FILES, function(f) read_phase_session(read.csv(f), ses_name(f))), vapply(SES_FILES, ses_name, ""))
SES_SEX <- setNames(vapply(SES_FILES, session_sex, ""), names(SES_DATA))
SES_NOTE <- c("Case 1 \u00b7 resistance circuit" = "Resistance circuit performed by a female athlete: 5 min seated baseline, three rounds of five exercises (squat, bench press, forward lunge, low row, hip thrust; about 30 s each, about 90 s rest, about 135 s between rounds) and 5 min of recovery.",
              "Case 2 \u00b7 concurrent session" = "Concurrent session performed by a male athlete: baseline, two consecutive sets of five resistance exercises (squat, bench press, forward lunge, low row, stiff-leg deadlift) with longer rests, a 10 min run and 5 min of recovery.",
              "Case 3 \u00b7 concurrent circuit" = "Concurrent circuit performed by a female athlete: baseline, two rounds of five resistance exercises (squat, bench press, forward lunge, low row, hip thrust), a 10 min run and 6 min of recovery.")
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
                  base_font = font_collection("Inter", "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"), "border-radius" = "0.6rem", "link-color" = COL$mag)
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

CSS <- paste0(CSS, ".es-about{background:#fff;border:1px solid #e5e7eb;border-radius:10px;padding:.7rem 1rem;margin:.2rem 0 1rem;}.es-about summary{font-weight:600;color:#9b1150;cursor:pointer;}.es-about-grid{display:grid;grid-template-columns:1fr 1fr;gap:1rem;margin-top:.6rem;font-size:.9rem;}.es-about-grid p{margin-bottom:.4rem;}",
  ".es-howto{font-size:.84rem;color:#374151;background:#f9fafb;border-radius:8px;padding:.55rem .8rem;margin:.6rem 0 0;}",
  ".es-hero{background:#fff;border:1px solid #e5e7eb;border-top:4px solid #9b1150;border-radius:10px;padding:1.1rem 1.3rem;margin-bottom:1rem;}.es-hero h3{font-size:1.35rem;margin-bottom:.6rem;}",
  ".es-props{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:.7rem;}.es-prop{border:1px solid #e5e7eb;border-left:4px solid #9b1150;border-radius:8px;padding:.6rem .8rem;display:flex;flex-direction:column;gap:.25rem;font-size:.88rem;}.es-prop em{font-size:.78rem;color:#6b7280;font-style:normal;}",
  ".es-cases{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:.8rem;}.es-case{border:1px solid #e5e7eb;border-radius:10px;padding:.8rem 1rem;font-size:.88rem;display:flex;flex-direction:column;gap:.35rem;}.es-case p{color:#4b5563;margin:0;flex-grow:1;}.es-case-n{font-size:.7rem;text-transform:uppercase;letter-spacing:.06em;color:#9b1150;font-weight:700;}",
  ".es-org{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:.6rem;margin-bottom:.8rem;}.es-org div{border:1px solid #e5e7eb;border-top:3px solid #9b1150;border-radius:8px;padding:.5rem .7rem;font-size:.8rem;color:#6b7280;}.es-org b{display:block;font-size:1.15rem;color:#1f2937;}",
  ".es-flag{margin-top:.35rem;padding:.35rem .55rem;border-radius:6px;background:#fff7ed;border-left:3px solid #b45309;color:#7c2d12;font-size:.78rem;}",
  "@media (max-width: 900px){.es-props,.es-cases,.es-org,.es-about-grid{grid-template-columns:1fr;}}",
  ".es-step{background:#fff;border:1px solid #e5e7eb;border-radius:10px;padding:.8rem 1rem;margin-bottom:.8rem;}.es-step-n{font-size:.72rem;text-transform:uppercase;letter-spacing:.06em;color:#9b1150;font-weight:700;}.cxc{font-size:.76rem;color:#6b7280;}")
# Visual layer of release 1.0.0: the same palette (magenta, ink, blue, purple), with softer surfaces, clearer navigation,
# value boxes that lead with the number and round (i) buttons that open a note on each indicator.
CSS <- paste0(CSS, ":root{--es-mag:#9b1150;--es-mag-soft:#fbf1f6;--es-ink:#1f2937;--es-line:#e8e4ed;--es-bg:#f6f4f8;--es-purple:#5b4b8a;}",
  "body{background:var(--es-bg);color:var(--es-ink);}",
  ".navbar{background:#fff !important;border-bottom:0;box-shadow:0 1px 0 var(--es-line),0 4px 16px rgba(91,75,138,.06);}",
  ".navbar .nav-link{font-weight:500;color:#4b5563;border-bottom:3px solid transparent;}.navbar .nav-link.active,.navbar .nav-link:hover{color:var(--es-mag) !important;border-bottom-color:var(--es-mag);}",
  ".card{border:1px solid var(--es-line);border-radius:14px;box-shadow:0 1px 2px rgba(31,41,55,.04);}",
  ".card-header{display:flex;align-items:center;gap:.25rem;font-size:.98rem;padding:.75rem 1.1rem;border-bottom:1px solid #f1edf4;}",
  ".nav-underline .nav-link.active,.nav-underline .nav-link:hover{color:var(--es-mag);border-bottom-color:var(--es-mag);}",
  ".es-i{display:inline-flex;align-items:center;justify-content:center;width:18px;height:18px;border-radius:50%;border:1.5px solid var(--es-mag);color:var(--es-mag);background:#fff;",
  "font:italic 700 11px/1 Georgia,'Times New Roman',serif;cursor:pointer;margin-left:.35rem;flex:none;vertical-align:middle;text-transform:none;letter-spacing:0;user-select:none;}",
  ".es-i:hover,.es-i:focus{background:var(--es-mag);color:#fff;outline:none;}.es-i-static{cursor:default;margin:0 .1rem;}",
  ".popover{max-width:380px;font-size:.86rem;border-color:var(--es-line);box-shadow:0 10px 28px rgba(31,41,55,.14);}.popover-header{background:var(--es-mag-soft);color:var(--es-mag);font-weight:600;font-size:.88rem;}",
  ".es-start{display:flex;justify-content:space-between;align-items:center;gap:1rem;background:linear-gradient(90deg,#fbf1f6,#f1eef9);border:1px solid #eadff0;border-radius:12px;padding:.6rem 1rem;margin:.2rem 0 1rem;font-size:.9rem;}",
  ".es-lock{display:inline-flex;align-items:center;gap:.45rem;background:#fff;border:1px dashed #d6cce0;border-radius:999px;padding:.3rem .5rem .3rem .8rem;font-size:.82rem;color:#374151;white-space:nowrap;}",
  ".es-lock-t{font-size:.66rem;text-transform:uppercase;letter-spacing:.06em;color:var(--es-purple);font-weight:700;}",
  ".es-hero{background:linear-gradient(120deg,#9b1150 0%,#74276f 55%,#5b4b8a 100%);color:#fff;border:0;box-shadow:0 6px 20px rgba(91,75,138,.18);}.es-hero h3,.es-hero b{color:#fff;}.es-hero p{opacity:.95;}",
  ".es-about{border:1px solid var(--es-line);border-left:4px solid var(--es-mag);border-radius:12px;}",
  ".es-rd{border:1px solid var(--es-line);border-radius:14px;}.es-rd .hd.sig{background:var(--es-mag-soft);color:var(--es-mag);}.es-rd .dm{gap:.15rem;}",
  ".es-org div{position:relative;background:linear-gradient(180deg,#fff,#fcf8fb);border:1px solid var(--es-line);border-top:3px solid var(--es-mag);border-radius:10px;padding:.6rem 1.9rem .6rem .8rem;}",
  ".es-org b{color:var(--es-mag);font-size:1.3rem;}.es-org .es-i{position:absolute;top:.5rem;right:.5rem;margin:0;}",
  ".es-prop{background:#fff;}.es-case{background:#fff;transition:box-shadow .15s,transform .15s;}.es-case:hover{box-shadow:0 6px 18px rgba(91,75,138,.14);transform:translateY(-1px);}",
  ".btn{border-radius:999px;}.form-select,.form-control{border-radius:10px;border-color:#ddd5e4;}",
  ".form-switch .form-check-input:checked{background-color:var(--es-mag);border-color:var(--es-mag);}.form-switch .form-check-label{font-weight:600;color:var(--es-mag);}",
  ".es-rd .sig{position:relative;}.es-rd .sig .es-i{position:absolute;top:.75rem;right:.75rem;margin:0;}.es-rd .sig:has(.es-i) .big{padding-right:1.6rem;}",
  ".navbar{min-height:100px;padding-top:.4rem;padding-bottom:.4rem;}.navbar-brand{padding:0;margin-right:0;}.navbar-header{margin-right:3.5rem;}.es-logo{height:82px;width:auto;display:block;}.es-start .btn{white-space:nowrap;}",
  ".navbar .nav-link{font-size:1.2rem;font-weight:600;letter-spacing:.01em;padding:1.9rem 1.25rem !important;}",
  "@media (max-width:768px){.es-logo{height:52px;}.navbar .nav-link{font-size:1rem;padding:.6rem .8rem !important;}}",
  "/* readable width on large screens: content and navbar capped and centred, so plots keep a proportion in which trends can be read */",
  ".navbar > .container-fluid,.bslib-page-navbar > .tab-content,.bslib-page-navbar > div > .tab-content,.navbar + .container-fluid > .tab-content,.tab-content.html-fill-container{max-width:1380px;margin-left:auto !important;margin-right:auto !important;width:100%;}",
  ".es-ctrl{display:flex;flex-direction:column;align-items:flex-end;gap:.35rem;padding-top:.4rem;}.es-ctrl .form-check{white-space:nowrap;margin-bottom:0;}.es-ctrl .shiny-input-container{width:auto !important;margin-bottom:0;}",
  ".cx-table th .es-i{margin-left:.25rem;}.es-howto{background:#faf8fc;border:1px solid #efeaf3;}")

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
    legend = list(orientation = "h", y = -0.2, yanchor = "top"), margin = list(l = 60, r = 20, t = 10, b = 40), xaxis = list(title = "Time (min)")), ax)) |>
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
  tags$table(class = "cx-table", tags$thead(tags$tr(tags$th("Set"), tags$th("Cardiac cost (bpm)", info_i("sessions cost")), tags$th("Return level (bpm)", info_i("sessions return")), if (length(sm)) tags$th("SmO2 desaturation (pp)"),
      tags$th("Cost index", info_i("sessions cost_index")), tags$th("Patterns shared with the first repetition: cross-SampEn HR / SmO2", info_i("sessions xsampen")))),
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
  subplot(P, nrows = length(sigs), titleY = TRUE, margin = .07) |> layout(legend = list(orientation = "h", y = -0.2, yanchor = "top"), margin = list(l = 60, r = 20, t = 10, b = 40)) |> config(displaylogo = FALSE)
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
  if (length(L$pulse_t)) p <- add_trace(p, x = L$pulse_t / 60, y = approx(L$t, L$cum, L$pulse_t)$y, type = "scatter", mode = "markers", inherit = FALSE, marker = list(color = COL$ink, size = 9, symbol = "line-ns-open", line = list(width = 2, color = COL$ink)), name = "Load pulse")
  layout(p, xaxis = list(title = "Time (min)"), yaxis = list(title = "Cumulative TRIMP"), legend = list(orientation = "h", y = -0.3), margin = list(l = 60, r = 20, t = 10, b = 40)) |> with_shapes(phase_shapes(df)) |> config(displaylogo = FALSE)
}
session_rows <- function(df, an) {
  C <- an$conv; S <- an$sys; f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
  rows <- list(list(domain = "Session", avg = paste0(f(C$duration_min, 1), " min"),
    avg_sub = sprintf("%d exercise blocks, %s min of exercise: %s", C$n_ex, f(C$ex_min, 1), paste(gsub("_", " ", C$exercises), collapse = ", ")), sig = NULL))
  L <- an$load; if (!is.null(L) && is.finite(L$trimp))
    rows[[length(rows) + 1]] <- list(domain = "Internal load", avg = paste0(f(L$trimp), " TRIMP"),
      avg_sub = paste0(f(L$trimp_min, 2), " per minute over ", f(L$duration_min), " min after baseline · HR reserve from ", f(L$hr_rest), " to ", f(L$hr_max), " bpm · weighting for ", L$sex, if (isTRUE(L$hr_max_from_peak)) " (session peak, fixed in this demonstration)" else ""),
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
rows_html <- function(rows, sys, ctx = "") {
  sys <- sys && any(vapply(rows, function(r) !is.null(r$sig), TRUE))
  tags$div(class = paste("es-rd", if (!sys) "one"),
    tags$div(class = "hd", ""), tags$div(class = "hd", "Conventional summary"), if (sys) tags$div(class = "hd sig", "What the systems view adds"),
    lapply(rows, function(r) tagList(tags$div(class = "dm", r$domain, info_i(paste(ctx, sub("^SmO2 .*", "SmO2", r$domain)))), tags$div(class = "avg", tags$div(class = "big", r$avg), tags$div(class = "sub", r$avg_sub)),
      if (sys) tags$div(class = paste("sig", if (isTRUE(r$flag)) "on" else ""), if (!is.null(r$sig)) tagList(info_i(paste(ctx, sub("^SmO2 .*", "SmO2", r$domain), "sys")), tags$div(class = "big", r$sig), tags$div(class = "sub", r$sig_sub))))))
}
window_table_html <- function(S) {
  if (is.null(S) || !nrow(S)) return(tags$p("No window of at least 120 s with HR or RR."))
  f <- function(x, d) if (is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
  tags$table(class = "cx-table", tags$thead(tags$tr(tags$th("Signal · window"), tags$th("Detrended SD"), tags$th("Sample entropy (SampEn, m = 2)", info_i("tests Continuation")), tags$th("DFA α1 (4–16 s)", info_i("tests DFA_a1")))),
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
guide_view <- function() if (file.exists("www/guide.html")) card(fill = FALSE, card_header("Guide to the indicators"), card_body(class = "es-guide", includeHTML("www/guide.html"))) else NULL
NO_DB <- "The project database (inst/extdata/project in the source folder) was not found."
SYS_LABEL <- "Systems view: how the response is organised"
# A short explanation at the top of each page: what is measured, what the conventional summary says, what the systems view adds.
about <- function(title, conv, sys) tags$details(class = "es-about", open = NA, tags$summary(title),
  tags$div(class = "es-about-grid", tags$div(class = "es-trad", tags$div(class = "es-h", "Conventional summary"), conv),
           tags$div(class = "es-sig", tags$div(class = "es-h", "Systems view (switch above)"), sys)))
howto <- function(...) tags$p(class = "es-howto", tags$b("How to read it. "), ...)
# A fixed setting of the demonstration (sex for the TRIMP weighting, maximal heart rate), shown instead of an input
lock_chip <- function(text, why) tags$div(class = "es-lock", tags$span(class = "es-lock-t", "Fixed in the demo"), tags$span(text), bslib::popover(tags$span(class = "es-i", role = "button", tabindex = "0", "i"), why, title = "Why is this fixed?"))
test_page <- card(fill = FALSE, card_body(
  uiOutput("quality"),
  card(fill = FALSE, card_header("Test summary"), uiOutput("readings")),
  uiOutput("takeaways"),
  tags$div(id = "sec-timeline", card(fill = FALSE, card_header(textOutput("timeline_title", inline = TRUE)), plotlyOutput("p_signals2", height = "380px"))),
  conditionalPanel("input.systems_t",
    tags$div(id = "sec-recovery", card(fill = FALSE, card_header("Recovery after cessation", info_i("tests recovery")), uiOutput("recovery_ui"))),
    tags$div(id = "sec-dynamics"),
    card(fill = FALSE, card_header("Along the test: what power does not explain", info_i("tests along")), plotlyOutput("p_dynamics", height = "540px"),
      tags$p(class = "es-note", "Residual = observed minus the response predicted from power. Middle: its SD. Bottom: DFA α1 of the residuals over box sizes of 4–16 s in 120 s windows moved in 30 s steps; dotted lines at 0.5, 1.0 and 1.5. When the file has RR intervals, their α1 (4–16 beats) is drawn dashed.")),
    layout_columns(col_widths = c(7, 5),
      card(fill = FALSE, card_header("What remains after accounting for power?", info_i("tests remains")), uiOutput("cx_table")),
      card(fill = FALSE, card_header("Do heart and muscle still vary together?", info_i("tests Coupling")), plotlyOutput("p_dcca", height = "290px"),
        tags$p(class = "es-note", "Grey: recorded signals, which share the response to power. Magenta: residuals.")))),
  card(fill = FALSE, card_header("Internal load of the test (TRIMP)", info_i("tests TRIMP")), uiOutput("test_trimp"))))
ui <- page_navbar(
  title = tags$img(src = "exercisesignal_logo.png", class = "es-logo", alt = "ExerciseSignal"),
  window_title = "ExerciseSignal", theme = THEME, fillable = FALSE, id = "view", selected = "Tests",
  header = tags$head(tags$style(HTML(CSS)),
    # bookmark and tab icons: the emblem of the logo (www/), also copied to the root of the browser version
    tags$link(rel = "icon", href = "favicon.ico", sizes = "any"), tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "favicon-32.png"),
    tags$link(rel = "icon", type = "image/png", sizes = "16x16", href = "favicon-16.png"), tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png"),
    tags$link(rel = "manifest", href = "site.webmanifest"), tags$meta(name = "theme-color", content = "#9b1150")),
  nav_panel("Tests",
    tags$div(class = "es-start", tags$span(tags$b("New to the systems view?"), " The Tutorial walks through six worked cases, each opening the record it describes. Every indicator has an ", tags$span(class = "es-i es-i-static", "i"), " button that explains it."),
      actionButton("go_tutorial", "Open the Tutorial", class = "btn-sm btn-primary")),
    layout_columns(col_widths = c(6, 6), selectInput("test", "Test", choices = names(TEST_DATA), width = "100%", selectize = FALSE),
      tags$div(class = "es-ctrl", input_switch("systems_t", SYS_LABEL, value = FALSE), uiOutput("lock_t"))),
    about("About this page: an incremental cycling test",
      tags$p("Power rose step by step until the person stopped. The conventional summary reports what was reached (peak power, heart rate, muscle oxygen saturation), how the response followed the load and how quickly heart rate recovered."),
      tags$p("The response predicted from power is removed and what remains is read: its size, its predictability at a stated tolerance (sample entropy) and its persistence (DFA \u03b11), and whether heart and muscle still vary together once their shared dependence on power is removed.")),
    navset_card_underline(id = "tests_tab",
      nav_panel("One test", test_page),
      nav_panel("Compare tests",
        selectizeInput("cmp_tests", "Two tests side by side; three or more as a table", choices = names(TEST_DATA), selected = head(names(TEST_DATA), 2), multiple = TRUE, width = "100%"),
        tags$p(class = "es-note", "Each test is a different person: differences are between people, not change over time. One tolerance in bpm is used for every test."),
        uiOutput("cmp_test_body")))),
  nav_panel("Tasks",
    layout_columns(col_widths = c(3, 3, 2, 4), selectInput("tfam", "Exercise family", choices = NULL, width = "100%", selectize = FALSE),
      selectInput("tvar", "Variation", choices = NULL, width = "100%", selectize = FALSE), selectInput("tper", "Person", choices = NULL, width = "100%", selectize = FALSE),
      tags$div(class = "es-ctrl", input_switch("systems_k", SYS_LABEL, value = FALSE), lock_chip("TRIMP weighting: men", "Fixed in this demonstration: sex is not recorded in the task files. The heart-rate reserve comes from each person's own bouts."))),
    about("About this page: short exercise tasks",
      tags$p("Each file is one bout of 60\u2013120 s of an exercise variation (six families, six variations each), with heart rate and muscle oxygen saturation (SmO2) at four sites: two muscles, left and right. The conventional summary reports how far heart rate rose, the internal load of the bout (TRIMP) and how much each site desaturated."),
      tags$p("A bout is too short for entropy or fractal measures, which need hundreds of samples, but long enough to see how the parts of the response relate. The systems view reads four properties: ", tags$b("distribution"), " (were the sites and sides loaded alike?), ",
             tags$b("timing"), " (did heart and muscles reach half their response together?), ", tags$b("coordination"), " (how many temporal patterns describe the variation across sites?) and ", tags$b("stability"), " (was heart rate still rising at the end?). Compare variations adds whether people agree on the hardest variation and when the difference between muscles appears.")),
    navset_card_underline(id = "tasks_tab",
      nav_panel("One bout",
        card(fill = FALSE, card_header("Bout summary"), uiOutput("task_rows")),
        card(fill = FALSE, card_header("Heart rate and muscle oxygenation during the bout"), plotlyOutput("p_task", height = "440px"),
          howto("Heart rate (top) usually rises through the whole bout; SmO2 (bottom) falls when the muscle uses more oxygen than is delivered. With the systems view on, a diamond marks when each signal reached half of its own response: diamonds close together mean heart and muscles responded together, diamonds far apart mean one led the other."))),
      nav_panel("Compare variations",
        selectInput("tmeas", "Measure", choices = NULL, width = "460px", selectize = FALSE),
        card(fill = FALSE, card_header("The same family, different variations"), plotlyOutput("p_task_fam", height = "380px"),
          howto("Each grey line is one person across the variations of the family, ordered by the median (magenta). Parallel lines mean people respond alike and differ only in level; crossing lines mean the variation that is hardest for one person is not the hardest for another. Changing the variation changes the constraints of the task, and the response can move between the heart and the muscles and between muscles.")),
        conditionalPanel("input.systems_k",
        card(fill = FALSE, card_header("Is the hardest variation the same for everyone?", info_i("tasks ranks")), uiOutput("task_w"), plotlyOutput("p_task_rank", height = "360px"),
          howto("Each row is a person and each column a variation; the darkest cell is the variation with the largest value for that person (rank 1). A column that is dark in every row is a shared first choice. Kendall's W summarises the whole table: 1 when everyone ranks all variations in the same order, 0 when the orders are unrelated.")),
        card(fill = FALSE, card_header("Does the difference between muscle sites emerge early or build during the bout?", info_i("tasks course")),
          uiOutput("task_course_txt"), plotlyOutput("p_task_course", height = "360px"),
          howto("Left: desaturation of each muscle (mean of left and right) from the first 5 s, median of the people, with an early window (20\u201329 s) and a late window (the 10 s that end 10 s before the usual end of the bout). Right: the difference between the two muscles in each window, one line per person. Flat lines mean the contrast was set early; sloping lines mean it kept changing. The group medians can stay put while most individuals change. Bouts enter only with valid values at all four sites in at least 80% of the seconds that the first 5 s and each window should contain."))),
        card(fill = FALSE, card_header("Medians by variation"), tableOutput("t_task_fam"))))),
  nav_panel("Sessions",
    layout_columns(col_widths = c(6, 6), selectInput("ses", "Session", choices = names(SES_DATA), width = "100%", selectize = FALSE),
      tags$div(class = "es-ctrl", input_switch("systems_s", SYS_LABEL, value = FALSE), uiOutput("lock_s"))),
    about("About this page: exercise sessions",
      tags$p("Three sessions recorded from start to finish: a resistance circuit and a concurrent circuit, each performed by a female athlete, and a concurrent session performed by a male athlete (the concurrent sessions end with a run). The conventional summary reports duration, heart rate, heart-rate variability, muscle oxygenation, the training impulse (TRIMP) and the cardiac cost of each set."),
      tags$p(HTML("TRIMP says how much load; it does not say how the load was delivered. The systems view describes the organisation of the load in time (<b>burstiness</b>, <b>spread</b> and <b>evenness</b>), whether nominally repeated sets kept the same cost, and how the fluctuations of heart rate changed between comparable five-minute windows."))),
    navset_card_underline(id = "ses_tab",
      nav_panel("One session",
        uiOutput("ses_note"),
        card(fill = FALSE, card_header("Session summary"), uiOutput("ses_rows")),
        card(fill = FALSE, card_header("Continuous data (shaded: exercise; dotted: fixed windows)"), plotlyOutput("p_ses", height = "460px")),
        card(fill = FALSE, card_header("Internal load of the session (TRIMP)"), plotlyOutput("p_load", height = "300px"),
          howto("TRIMP (Banister) adds up the minutes of exercise, each weighted by the fraction of heart-rate reserve used (weighting by the athlete's sex). The curve is the TRIMP accumulated from the end of the baseline; steep stretches are the costly parts of the session. Ticks mark the load pulses used by the systems view.")),
        conditionalPanel("input.systems_s",
          card(fill = FALSE, card_header("How was the load organised in time?", info_i("sessions organisation")), uiOutput("org_values"),
            layout_columns(col_widths = c(6, 6),
              tags$div(tags$div(class = "es-h", "1 \u00b7 Load pulses"), plotlyOutput("p_org_pulses", height = "230px"),
                tags$p(class = "es-note", "A load pulse is a rise of at least 15 bpm in heart rate (5 s mean) that falls back by at least 10 bpm: usually one per set or effort. Pulses per 10 min say how intermittent the session was.")),
              tags$div(tags$div(class = "es-h", "2 \u00b7 Burstiness: the gaps between pulses"), plotlyOutput("p_org_gaps", height = "230px"),
                tags$p(class = "es-note", "B = (SD \u2212 mean) / (SD + mean) of the gaps. Equal bars give \u22121 (a metronome: regular alternation of effort and rest); gaps as variable as random arrivals give about 0; a few long gaps between clusters of short ones push B towards +1.")),
              tags$div(tags$div(class = "es-h", "3 \u00b7 Spread: where the pulses fall"), plotlyOutput("p_org_parts", height = "230px"),
                tags$p(class = "es-note", "Pulses counted in five equal parts of the session. Spread = normalised entropy of the counts: 1 when every part has the same number of pulses, lower when the pulses crowd into part of the session.")),
              tags$div(tags$div(class = "es-h", "4 \u00b7 Evenness: how the TRIMP accumulated"), plotlyOutput("p_org_even", height = "230px"),
                tags$p(class = "es-note", "Share of the TRIMP against share of the time. On the dotted diagonal every minute adds the same load; a curve that bends away means the load came in a part of the session. Evenness = normalised entropy of the TRIMP of each minute (1 = perfectly even)."))),
            howto("TRIMP and these three readings answer different questions. Two sessions with the same TRIMP can be a regular circuit (B near \u22121, spread and evenness high) or a block of sets followed by a continuous run (pulses irregular and the load concentrated in the run). The readings describe; they do not say which organisation is better."))),
        card(fill = FALSE, card_header("Load, response and recovery of each set: did nominally repeated sets cost more?", info_i("sessions Load, response, recovery")),
          tags$p("Each set is a perturbation. Cardiac cost: mean HR above the baseline from the start of the set to 60 s after it. Return level: HR above baseline at the end of the following rest. The cost index compares each repetition with the first repetition of the same exercise. The magenta line marks, retrospectively, the first repetition that reaches +0.20 (20% of a typical first-round set) and from which the median of the remaining repetitions also stays at or above +0.20; single later sets may fall below it. These readings use HR only and assume each repetition had the same external load (mass, repetitions, tempo), which the file does not record."),
          plotlyOutput("p_reps", height = "420px"),
          conditionalPanel("input.systems_s", uiOutput("rep_table"),
            tags$p(class = "es-note", "Repeatability of the recorded response: cross-sample entropy of the response to a repetition against the response to the first repetition of the same exercise (each segment from the start of the set to 60 s after it, relative to its own start; one tolerance in units per signal). Lower values mean that more short patterns of the first response continue in the later one; compare with the entropy of the first response with itself. Shared short patterns do not guarantee the same overall shape or peak timing."))),
        conditionalPanel("input.systems_s",
          card(fill = FALSE, card_header("How did fluctuations change across five-minute periods?", info_i("sessions windows")), tags$p("Read the spread first, then the percentage of short patterns that continue. Compare like phases and check the tolerance before interpreting a difference."), uiOutput("ses_windows"),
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
    tags$div(class = "es-hero", tags$h3("ExerciseSignal: read an exercise record twice"),
      tags$p("Every record of exercise can be read in two ways. The ", tags$b("conventional summary"), " says how much: means, peaks, rises, recovery and training impulse (TRIMP). The ",
             tags$b("systems view"), " says how: how the response was distributed, timed and coordinated across the heart and the muscles, how it changed while the exercise went on, how the load was organised in time and how people differed. Both describe the same data; the second asks what the first averages away."),
      tags$p("This is a demonstration with the project database: 18 incremental cycling tests, 461 bouts of 36 exercise variations (34 people) and 3 exercise sessions. Each page starts with a short explanation; the switch at the top of each page adds the systems view.")),
    card(fill = FALSE, card_header("What the systems view looks at"),
      tags$div(class = "es-props",
        tags$div(class = "es-prop", tags$b("Distributed"), tags$span("Where was the response? Shared across muscle sites and sides, or concentrated?"), tags$em("Tasks: spread, asymmetry")),
        tags$div(class = "es-prop", tags$b("Timed"), tags$span("When did each part respond? Together, or one after another?"), tags$em("Tasks: timing; when the difference between muscles appears")),
        tags$div(class = "es-prop", tags$b("Coordinated"), tags$span("Did one dominant pattern describe how the parts varied, or did they vary independently?"), tags$em("Tests: heart\u2013muscle coupling. Tasks: coordination")),
        tags$div(class = "es-prop", tags$b("Changing"), tags$span("Was there a steady state, or did the response keep moving? What does the load leave unexplained?"), tags$em("Tests: residual, entropy, DFA. Tasks: stability. Sessions: windows, cost of repeated sets")),
        tags$div(class = "es-prop", tags$b("Organised"), tags$span("How was the effort delivered in time: regular, random or in clusters? Spread over the session or concentrated?"), tags$em("Sessions: burstiness, spread, evenness")),
        tags$div(class = "es-prop", tags$b("Individual"), tags$span("Is the hardest option the same for everyone?"), tags$em("Tasks: first choice and agreement between people (Kendall's W)")))),
    card(fill = FALSE, card_header("Worked cases: a question, where to look, what to notice"),
      tags$div(class = "es-cases",
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Tests"), tags$b("Does removing the response to power make heart rate look more irregular?"),
          tags$p("Sample entropy depends on its tolerance. If each series uses its own tolerance (0.2 SD), a smaller residual makes the same fluctuations look less predictable. Read the entropy at a stated tolerance in bpm, and the heart\u2013muscle coupling before and after power is accounted for."),
          actionButton("case_test", "Open a test with the systems view", class = "btn-sm btn-outline-primary")),
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Tasks"), tags$b("Which squat is hardest, and for whom?"),
          tags$p("Look at soleus desaturation across the six squat variations, one line per person. Notice how often the jump squat comes first, and then how much people agree on the order of all six (Kendall's W)."),
          actionButton("case_squat", "Compare the squat variations", class = "btn-sm btn-outline-primary")),
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Tasks"), tags$b("Do heart and muscles respond together?"),
          tags$p("In one bout of treadmill running (person P14), the diamonds mark when each signal reached half of its response. The calf (gastrocnemius) gets there first, heart rate and thigh (vastus lateralis) about 15 s later. Change the person to see how much this order varies."),
          actionButton("case_run", "Open a running bout", class = "btn-sm btn-outline-primary")),
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Tasks"), tags$b("Is the difference between muscles set early, or does it build?"),
          tags$p("For treadmill running, compare the group curve with the lines of each person between an early and a late window. The medians hardly change; most individuals do."),
          actionButton("case_course", "See the time course", class = "btn-sm btn-outline-primary")),
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Sessions"), tags$b("Same TRIMP, same session?"),
          tags$p("Cases 1 and 2 reach a similar TRIMP. Open the organisation of the load: the pulses, the gaps between them, their spread over the session and how evenly the TRIMP accumulated."),
          actionButton("case_trimp", "Compare how the load was organised", class = "btn-sm btn-outline-primary")),
        tags$div(class = "es-case", tags$div(class = "es-case-n", "Sessions"), tags$b("When did repeated exercises start to cost more?"),
          tags$p("In the resistance circuit each exercise is repeated three times. The cost index compares each repetition with the first; the magenta line marks the set from which later repetitions kept costing more."),
          actionButton("case_sets", "Open the repeated sets", class = "btn-sm btn-outline-primary")))),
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
  # Worked cases of the Tutorial: open the page, the sub-tab and the selection, with the systems view on
  pend <- reactiveValues(tvar = NULL, tper = NULL, tmeas = NULL)
  observeEvent(input$go_tutorial, nav_select("view", "Tutorial", session = session))
  observeEvent(input$case_test, { updateSelectInput(session, "test", selected = "Test 10"); update_switch("systems_t", value = TRUE)
    nav_select("view", "Tests", session = session); nav_select("tests_tab", "One test", session = session) })
  observeEvent(input$case_squat, { pend$tmeas <- "desat_soleus"; updateSelectInput(session, "tfam", selected = "Squat"); update_switch("systems_k", value = TRUE)
    nav_select("view", "Tasks", session = session); nav_select("tasks_tab", "Compare variations", session = session) })
  observeEvent(input$case_run, { pend$tvar <- "Treadmill"; pend$tper <- "P14"; updateSelectInput(session, "tfam", selected = "Running"); update_switch("systems_k", value = TRUE)
    nav_select("view", "Tasks", session = session); nav_select("tasks_tab", "One bout", session = session) })
  observeEvent(input$case_course, { pend$tvar <- "Treadmill"; updateSelectInput(session, "tfam", selected = "Running"); update_switch("systems_k", value = TRUE)
    nav_select("view", "Tasks", session = session); nav_select("tasks_tab", "Compare variations", session = session) })
  observeEvent(input$case_trimp, { updateSelectInput(session, "ses", selected = names(store$sdata)[startsWith(names(store$sdata), "Case 2")][1]); update_switch("systems_s", value = TRUE)
    nav_select("view", "Sessions", session = session); nav_select("ses_tab", "One session", session = session) })
  observeEvent(input$case_sets, { updateSelectInput(session, "ses", selected = names(store$sdata)[startsWith(names(store$sdata), "Case 1")][1])
    nav_select("view", "Sessions", session = session); nav_select("ses_tab", "One session", session = session) })
  cxc <- new.env(parent = emptyenv())
  observe(updateSelectInput(session, "test", choices = names(store$tdata), selected = if (isTRUE(isolate(input$test) %in% names(store$tdata))) isolate(input$test) else names(store$tdata)[1]))
  observe(updateSelectInput(session, "ses", choices = names(store$sdata), selected = if (isTRUE(isolate(input$ses) %in% names(store$sdata))) isolate(input$ses) else names(store$sdata)[1]))

  # Tests
  TT <- reactive({ validate(need(length(store$tdata) > 0, NO_DB), need(input$test %in% names(store$tdata), "Choose a test")); input$test })
  SYS <- reactive(isTRUE(input$systems_t %||% TRUE))
  D <- reactive(store$tdata[[TT()]]); A <- reactive(store$tres[[TT()]]); CX <- reactive(cx_for(TT()))
  cx_for <- function(l) { if (!is.null(cxc[[l]])) return(cxc[[l]]); r <- withProgress(message = "Computing dynamics", analyse_complexity(store$tdata[[l]], store$tres[[l]], nsurr = 0)); cxc[[l]] <- r; r }
  output$quality <- renderUI(quality_strip(D(), A()))
  output$readings <- renderUI(rows_html(two_readings(A(), if (SYS()) CX() else NULL), SYS(), "tests"))
  output$takeaways <- renderUI({ k <- session_takeaways(D(), A(), if (SYS()) CX() else NULL)
    box <- function(t, href, body) tags$a(class = "es-take", href = href, tags$div(class = "es-take-t", t), body); off <- tags$p(class = "es-note", "Switch on the systems view to answer it.")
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
  output$test_trimp <- renderUI({ L <- test_load(D(), test_sex(D())); f <- function(x, d = 0) if (is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
    if (is.null(L)) return(tags$p("Heart rate is needed.")); tags$p(sprintf("TRIMP %s units over %s min of exercise (%s per minute), from %s bpm at rest to %s bpm at the peak of the test (weighting for %s). In an exhaustive test the peak approximates maximal HR, so this value can anchor the TRIMP of the person's sessions.",
      f(L$trimp), f(L$duration_min, 1), f(L$trimp_min, 2), f(L$hr_rest), f(L$hr_max), L$sex)) })
  # Compare tests
  CT <- reactive({ s <- intersect(input$cmp_tests, names(store$tdata)); validate(need(length(s) >= 2, "Choose at least two tests.")); s })
  hr_stretch <- function(l) cx_series(store$tdata[[l]], store$tres[[l]])$HR
  common_tol <- function(ls) { v <- vapply(ls, function(l) { x <- hr_stretch(l); if (length(x) >= ES_CX_RULES$min_n) sd(x) else NA_real_ }, numeric(1)); if (any(is.finite(v))) 0.2 * median(v, na.rm = TRUE) else NA_real_ }
  cont_at <- function(l, tol) { x <- hr_stretch(l); if (!is.finite(tol) || length(x) < ES_CX_RULES$min_n) return(sampen_report(numeric(0), 1)); sampen_report(x, tol) }
  output$cmp_test_body <- renderUI({ s <- CT()
    if (length(s) == 2) return(tagList(card(fill = FALSE, card_header("Conventional summary and systems view, side by side"), tableOutput("t_cmp"))))
    card(fill = FALSE, card_header("Indicators by test"), tableOutput("t_long"), uiOutput("t_long_note")) })
  output$t_cmp <- renderTable({ s <- CT(); req(length(s) == 2); a <- store$tres[[s[1]]]; b <- store$tres[[s[2]]]; tab <- compare_table(a, b, "First", "Second")
    tab$View[tab$View == "Response to load"] <- "Systems view: response to power"
    if (SYS()) { ca <- complexity_summary(cx_for(s[1])); cb <- complexity_summary(cx_for(s[2])); ks <- c("hr_dfa_a1", "smo2_dfa_a1", "rho_res_32")
      tol <- common_tol(s); qa <- cont_at(s[1], tol); qb <- cont_at(s[2], tol)
      pc <- function(q) if (is.finite(q$continuation)) sprintf("%.0f%% (%s of %s)", 100 * q$continuation, q$A, q$B) else "n/a"
      tab <- rbind(tab, data.frame(View = "Systems view: beyond the load", Measure = sprintf("HR residual, similar continuation at ±%.2f bpm", tol), First = pc(qa), Second = pc(qb),
        `Second minus first` = if (is.finite(qa$continuation) && is.finite(qb$continuation)) sprintf("%+.0f points", 100 * (qb$continuation - qa$continuation)) else "n/a", check.names = FALSE),
        data.frame(View = "Systems view: beyond the load", Measure = long_ind(load_lab(a))$label[match(ks, LONG_IND$key)], First = fmt(unlist(ca[ks]), 2), Second = fmt(unlist(cb[ks]), 2),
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
  SD_ <- reactive(store$sdata[[SS()]]); SEX_S <- reactive(SES_SEX[[SS()]] %||% "men")
  output$lock_s <- renderUI(lock_chip(sprintf("TRIMP weighting: %s \u00b7 HRmax: session peak", SEX_S()), "Fixed in this demonstration: the athlete's sex is recorded with each session, and maximal heart rate is the highest 5 s mean of the session."))
  output$lock_t <- renderUI(lock_chip(sprintf("TRIMP weighting: %s", test_sex(D())), "Fixed in this demonstration: the protocol set the warm-up at 75 W for men and 50 W for women, and the warm-up power identifies the weighting. Maximal heart rate is the peak of the test."))
  SA <- reactive({ a <- analyse_phase_session(SD_()); a$load <- session_load(SD_(), NA_real_, SEX_S()); a$rep <- phase_repetitions(SD_()); a$point <- cost_point(a$rep); a$point_ctx <- cost_context(SD_(), a$rep, a$point); a })
  output$p_reps <- renderPlotly(plot_repetitions(SA()$rep, SA()$point))
  output$p_load <- renderPlotly(plot_load(SD_(), SA()$load))
  output$p_org_pulses <- renderPlotly(plot_org_pulses(SD_(), SA()$load))
  output$p_org_gaps <- renderPlotly(plot_org_intervals(SA()$load))
  output$p_org_parts <- renderPlotly(plot_org_parts(SA()$load))
  output$p_org_even <- renderPlotly(plot_org_even(SA()$load))
  output$org_values <- renderUI({ L <- SA()$load; if (is.null(L)) return(tags$p("No heart rate in this session.")); f <- function(x, d) if (is.finite(x)) formatC(x, format = "f", digits = d) else "n/a"
    tags$div(class = "es-org", tags$div(info_i("sessions pulses"), tags$b(f(L$pulses_10min, 1)), sprintf("load pulses per 10 min (%d pulses)", L$n_pulses)),
      tags$div(info_i("sessions burstiness"), tags$b(f(L$burstiness, 2)), paste("burstiness:", comment_burst(L$burstiness))),
      tags$div(info_i("sessions spread"), tags$b(f(L$spread, 2)), paste("spread:", if (nzchar(comment_spread(L$spread))) comment_spread(L$spread) else "too few pulses")),
      tags$div(info_i("sessions evenness"), tags$b(f(L$evenness, 2)), paste("evenness:", comment_even(L$evenness)))) })
  output$rep_table <- renderUI(rep_table_html(SA()$rep))
  output$ses_note <- renderUI(tags$p(class = "es-note", SES_NOTE[SS()] %|na|% "Uploaded session.", if (isTRUE(attr(SD_(), "auto_periods"))) " Periods (baseline, bouts, rests, recovery) were found from heart rate because the file has no phase column; check them in the plot." else "", " Signals at 1 Hz. RR is given once per second in these files, so RR-based readings are approximations of beat-to-beat analysis.",
    if (has_sig(SD_()$rr_ms)) sprintf(" %.1f%% of RR samples were more than 20%% from the running median and were interpolated.", 100 * (attr(SD_(), "rr_corrected") %||% 0))))
  output$ses_rows <- renderUI(rows_html(session_rows(SD_(), SA()), SYSS(), "sessions"))
  output$p_ses <- renderPlotly(plot_phase(SD_(), if (SYSS()) SA()$windows else NULL))
  output$ses_windows <- renderUI(window_table_html(SA()$sys))
  CS <- reactive({ s <- intersect(input$cmp_ses, names(store$sdata)); validate(need(length(s) >= 2, "Choose at least two sessions.")); s })
  CSYS <- reactive({ s <- CS(); dfs <- store$sdata[s]; tol <- list(HR = phase_tol(dfs, "hr_bpm"), RR = phase_tol(dfs, "rr_ms"))
    R <- do.call(rbind, lapply(s, function(l) { x <- phase_systems(store$sdata[[l]], tol); if (is.null(x)) NULL else cbind(case = sub(" ·.*$", "", l), x) })); attr(R, "tol") <- tol; R })
  output$cmp_ses_note <- renderUI(tags$div(class = "es-why mb-2", tags$b("Comparability: "), "each session is a different person and the content differs (resistance circuit against concurrent sessions). Compare windows of the same kind (baseline, end of the resistance part, end of the run, recovery); the tolerance is the same for every session."))
  output$t_cmp_ses_conv <- renderTable({ s <- CS(); f <- function(x, d = 0) if (length(x) && is.finite(x)) formatC(x, format = "f", digits = d) else NA_character_
    C <- lapply(s, function(l) { c0 <- phase_conventional(store$sdata[[l]]); L <- session_load(store$sdata[[l]], NA_real_, SES_SEX[[l]] %||% "men"); c(c0, if (!is.null(L)) L[c("trimp", "pulses_10min", "burstiness", "spread", "evenness")]) })
    m <- list("Duration (min)" = function(c) f(c$duration_min, 1), "Exercise time (min)" = function(c) f(c$ex_min, 1), "HR at baseline (bpm)" = function(c) f(c$hr_base),
              "HR in exercise, mean (bpm)" = function(c) f(c$hr_ex), "HR peak (bpm)" = function(c) f(c$hr_peak), "HR drop 60 s after the last exercise (bpm)" = function(c) f(c$hrr60),
              "RMSSD baseline / recovery (ms, 1 Hz RR)" = function(c) if (is.finite(c$rmssd_base %||% NA)) paste(f(c$rmssd_base), "/", f(c$rmssd_rec)) else NA_character_,
              "TRIMP (session peak as HRmax; athlete's sex)" = function(c) f(c$trimp, 0),
              "Load pulses per 10 min" = function(c) f(c$pulses_10min, 1),
              "Burstiness of the gaps between pulses (\u22121 regular, 0 random, +1 clustered)" = function(c) f(c$burstiness, 2),
              "Spread of the pulses over five parts (0\u20131)" = function(c) f(c$spread, 2),
              "Evenness of the TRIMP over the minutes (0\u20131)" = function(c) f(c$evenness, 2),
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
  # TRIMP of every bout: weighting for men (sex not recorded in the task files); the HR reserve comes from each person's own bouts (task_trimp)
  KT <- reactive({ validate(need(!is.null(store$kT), "No task files found.")); cbind(store$kT, task_trimp(store$kG, store$kT, "men")) })
  TF <- reactive({ req(input$tfam); KT()[KT()$family == input$tfam, ] })
  pick <- function(pref, ch, cur) if (!is.null(pref) && pref %in% ch) pref else if (isTRUE(cur %in% ch)) cur else ch[1]
  observe({ T <- TF(); v <- sort(unique(T$variation)); updateSelectInput(session, "tvar", choices = setNames(v, gsub("_", " ", v)), selected = pick(isolate(pend$tvar), v, isolate(input$tvar)))
    p <- sort(unique(T$person)); updateSelectInput(session, "tper", choices = p, selected = pick(isolate(pend$tper), p, isolate(input$tper)))
    m <- task_measures(T, SYSK()); updateSelectInput(session, "tmeas", choices = m, selected = pick(isolate(pend$tmeas), m, isolate(input$tmeas)))
    if (isTRUE(isolate(pend$tvar) %in% v)) pend$tvar <- NULL; if (isTRUE(isolate(pend$tper) %in% p)) pend$tper <- NULL; if (isTRUE(isolate(pend$tmeas) %in% m)) pend$tmeas <- NULL })
  TK <- reactive({ req(input$tvar, input$tper); i <- which(vapply(store$kR, function(r) identical(r$family, input$tfam) && identical(r$variation, input$tvar) && identical(r$person, input$tper), TRUE))
    validate(need(length(i) == 1, "This person has no file for this variation.")); i })
  output$task_rows <- renderUI({ i <- TK(); k <- KT()[i, c("trimp", "hrr_rest", "hrr_max", "hrr_peak_pct")]; rows_html(task_rows_ui(store$kR[[i]], as.list(k), "men"), SYSK(), "tasks") })
  output$p_task <- renderPlotly(plot_task_bout(store$kG[[TK()]], store$kR[[TK()]], half = SYSK()))
  MEAS <- reactive({ m <- task_measures(TF(), SYSK()); req(input$tmeas %in% m); list(key = input$tmeas, lab = names(m)[m == input$tmeas]) })
  output$p_task_fam <- renderPlotly({ M <- MEAS(); plot_task_family(TF(), M$key, M$lab) })
  CON <- reactive(task_concordance(TF(), MEAS()$key))
  output$task_w <- renderUI({ k <- CON(); tags$div(
    tags$div(class = "es-org", tags$div(info_i("tasks first"), tags$b(gsub("_", " ", names(k$top)[which.max(k$top)])), "first choice"), tags$div(tags$b(sprintf("%d of %d", max(k$top), sum(k$top))), "people for whom it was largest"),
      tags$div(info_i("tasks W"), tags$b(if (is.finite(k$W)) sprintf("%.2f", k$W) else "n/a"), sprintf("Kendall's W, %d people with every variation", k$n)), tags$div(tags$b(comment_w(k$W)), "agreement on the whole order")),
    tags$p(class = "es-note", sprintf("Measure: %s. All first choices: %s. People can agree on the first choice and disagree on the rest. W describes agreement between these people in one bout per variation; it is not a statistical test.", MEAS()$lab,
      paste(sprintf("%s %d", gsub("_", " ", names(k$top)), as.integer(k$top))[k$top > 0], collapse = ", ")))) })
  output$p_task_rank <- renderPlotly(plot_task_ranks(CON(), MEAS()$lab))
  KC <- reactive({ req(input$tvar); i <- which(vapply(store$kR, function(r) identical(r$family, input$tfam) && identical(r$variation, input$tvar), TRUE)); task_site_course(store$kG[i]) })
  output$task_course_txt <- renderUI({ k <- KC(); if (is.null(k)) return(tags$p("Not available for this variation: two muscle pairs and bouts long enough for two separate windows are needed (choose another variation above)."))
    f <- function(x) if (is.finite(x)) sprintf("%.1f", x) else "n/a"
    tags$div(class = "es-org", tags$div(info_i("tasks course"), tags$b(paste(gsub("_", " ", input$tvar))), sprintf("%d of %d people with valid data", k$n_valid, k$n)),
      tags$div(tags$b(paste(f(k$med_early), "\u2192", f(k$med_late), "pp")), sprintf("%s minus %s, median of the people, early \u2192 late", k$site_a, k$site_b)),
      tags$div(tags$b(paste(f(k$med_change), "pp")), "median change within people"),
      tags$div(tags$b(sprintf("%d of %d", k$n_up, k$n_valid)), "people in whom the difference rose (first muscle relatively more desaturated late)")) })
  output$p_task_course <- renderPlotly(plot_task_course(KC()))
  output$t_task_fam <- renderTable({ T <- TF(); m <- task_measures(T, SYSK()); v <- sort(unique(T$variation))
    d <- data.frame(Variation = gsub("_", " ", v), Bouts = vapply(v, function(x) sum(T$variation == x), 0L), check.names = FALSE)
    dig <- c(local_spread = 2, coord_pr = 1, trimp = 1)
    for (k in seq_along(m)) d[[names(m)[k]]] <- vapply(v, function(x) { y <- T[[m[k]]][T$variation == x]; if (any(is.finite(y))) formatC(stats::median(y, na.rm = TRUE), format = "f", digits = if (m[k] %in% names(dig)) dig[[m[k]]] else 0) else "\u2013" }, "")
    d }, striped = TRUE, hover = TRUE, spacing = "xs", width = "100%")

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
