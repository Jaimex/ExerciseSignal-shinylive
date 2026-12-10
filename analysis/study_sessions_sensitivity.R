# Sensitivity of the session load readings (ExerciseSignal 1.0.0). (1) TRIMP under the weighting for men or women (recorded =
# the athlete's own sex, sessions.csv) and with
# maximal HR set at the session peak or 5 or 10 bpm above it; (2) load pulses, burstiness and spread with rise thresholds of
# 12, 15 and 18 bpm and fall thresholds of 8, 10 and 12 bpm. Writes results/studyS_sens_trimp.csv and studyS_sens_pulses.csv.
suppressMessages({ source("R/es_paths.R"); source("R/es_core.R"); source("R/es_phase.R"); source("R/es_load.R") })
fs <- sort(list.files("inst/extdata/project/sessions", pattern = "^S[0-9]", full.names = TRUE))
D <- setNames(lapply(fs, function(f) read_phase_session(read.csv(f), basename(f))), sub("^S([0-9]+)_.*", "\\1", basename(fs)))
base <- lapply(D, function(d) list(rest = mean(d$hr_bpm[tail(which(d$kind == "baseline"), 120)], na.rm = TRUE), pk = max(mean5(d$hr_bpm), na.rm = TRUE), from = min(d$time_s[d$kind != "baseline"])))
TR <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; b <- base[[k]]
  do.call(rbind, lapply(c("men", "women"), function(sx) do.call(rbind, lapply(c(0, 5, 10), function(add) { L <- load_organisation(d$hr_bpm, d$time_s, b$rest, b$pk + add, from = b$from, sex = sx)
    data.frame(case = as.integer(k), sex = sx, recorded = sx == session_sex(fs[as.integer(k)]), hrmax = paste0("peak", if (add) paste0(" + ", add) else ""), hr_max = b$pk + add, trimp = L$trimp, evenness = L$evenness) })))) }))
write.csv(TR, "results/studyS_sens_trimp.csv", row.names = FALSE)
PU <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; b <- base[[k]]
  do.call(rbind, lapply(c(12, 15, 18), function(ri) do.call(rbind, lapply(c(8, 10, 12), function(fa) { r <- ES_LOAD_RULES; r$rise <- ri; r$fall <- fa
    L <- load_organisation(d$hr_bpm, d$time_s, b$rest, b$pk, from = b$from, rules = r, sex = session_sex(fs[as.integer(k)]))
    data.frame(case = as.integer(k), rise = ri, fall = fa, n_pulses = L$n_pulses, pulses_10min = L$pulses_10min, burstiness = L$burstiness, spread = L$spread) })))) }))
write.csv(PU, "results/studyS_sens_pulses.csv", row.names = FALSE)
print(TR, digits = 3, row.names = FALSE); print(PU, digits = 2, row.names = FALSE)
