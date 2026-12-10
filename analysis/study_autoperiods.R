# Check of the automatic periods (ExerciseSignal 1.0.0): each session is read again without its phase column, and the
# baseline end, the windows and the recovery start found from heart rate are compared with the marked ones.
suppressMessages({ source("R/es_paths.R"); source("R/es_core.R"); source("R/es_load.R"); source("R/es_phase.R") })
out <- do.call(rbind, lapply(sort(list.files("inst/extdata/project/sessions", pattern = "^S[0-9]", full.names = TRUE)), function(f) {
  d <- read.csv(f); m <- read_phase_session(d); a <- read_phase_session(d[, setdiff(names(d), c("phase", "segment_id"))])
  bm <- attr(m, "blocks"); ba <- attr(a, "blocks"); wm <- phase_windows(m); wa <- phase_windows(a); wa$window <- sub("^Long bout", "Run", wa$window)
  w <- merge(wm[, c("window", "i0")], wa[, c("window", "i0")], by = "window", all = TRUE, suffixes = c("_marked", "_auto"))
  data.frame(case = as.integer(sub("^S([0-9]+)_.*", "\\1", basename(f))), n_ex_marked = sum(bm$kind == "exercise"), n_ex_auto = sum(ba$kind == "exercise"),
             base_end_marked = max(bm$t1[bm$kind == "baseline"]), base_end_auto = max(ba$t1[ba$kind == "baseline"]),
             rec_start_marked = min(bm$t0[bm$kind == "recovery"]), rec_start_auto = min(ba$t0[ba$kind == "recovery"]),
             window = w$window, w_marked = w$i0_marked, w_auto = w$i0_auto) }))
write.csv(out, "results/studyS_autoperiods.csv", row.names = FALSE); print(out)
