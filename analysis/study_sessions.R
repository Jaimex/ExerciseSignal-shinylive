# Study S (v8.0): three real exercise sessions read by phase (de-identified data in inst/extdata/project/sessions).
# Conventional readings of what each file contains; fixed 300 s windows (end of baseline, end of the resistance part,
# end of the run, start of recovery) with detrended SD, similar continuation (SampEn, m = 2) at one tolerance for the three
# sessions, DFA alpha1 (4-16 s) and Higuchi FD (kmax 8), for HR and for RR sampled at 1 Hz; 180 s moving windows of HR.
source("R/es_paths.R"); source("R/es_core.R"); source("R/es_phase.R")
fs <- sort(Sys.glob("inst/extdata/project/sessions/S*_*.csv")); if (!length(fs)) stop("inst/extdata/project/sessions not found")
D <- setNames(lapply(fs, function(f) read_phase_session(read.csv(f), basename(f))), sub("^S([0-9]+)_.*", "\\1", basename(fs)))
tol <- list(HR = phase_tol(D, "hr_bpm"), RR = phase_tol(D, "rr_ms"))
W <- do.call(rbind, lapply(names(D), function(k) cbind(case = as.integer(k), phase_systems(D[[k]], tol))))
own <- do.call(rbind, lapply(names(D), function(k) cbind(case = as.integer(k), phase_systems(D[[k]]))))   # each session's own tolerance (sensitivity)
W$cont_own <- own$Continuation[match(paste(W$case, W$signal, W$window), paste(own$case, own$signal, own$window))]
W$tol_own <- own$tol[match(paste(W$case, W$signal, W$window), paste(own$case, own$signal, own$window))]
# sensitivity: RR without the artefact filter (same tolerance)
D0 <- setNames(lapply(fs, function(f) read_phase_session(read.csv(f), basename(f), rr_filter = FALSE)), names(D))
U <- do.call(rbind, lapply(names(D0), function(k) cbind(case = as.integer(k), phase_systems(D0[[k]], tol)))); key <- function(d) paste(d$case, d$signal, d$window)
W$a1_nofilter <- U$DFA_a1[match(key(W), key(U))]; W$cr_nofilter <- U$ContRel[match(key(W), key(U))]; W$fd_nofilter <- U$FD[match(key(W), key(U))]; W$sd_nofilter <- U$SD[match(key(W), key(U))]
C <- do.call(rbind, lapply(names(D), function(k) { c0 <- phase_conventional(D[[k]]); sm <- c0$smo2
  data.frame(case = as.integer(k), file = basename(fs[as.integer(k)]), duration_min = c0$duration_min, n_ex = c0$n_ex, ex_min = c0$ex_min, exercises = paste(c0$exercises, collapse = "; "),
    hr_base = c0$hr_base, hr_ex = c0$hr_ex, hr_ex_sd = c0$hr_ex_sd, hr_rest = c0$hr_rest, hr_peak = c0$hr_peak, hrr60 = c0$hrr60 %||% NA, drop_first = c0$drop_first %||% NA, drop_last = c0$drop_last %||% NA, n_drop = c0$n_drop %||% NA,
    rr_base = c0$rr_base, rmssd_base = c0$rmssd_base, rmssd_rec = c0$rmssd_rec,
    s1_lab = sensor_label(names(sm)[1]), s1_base = sm[[1]]$base, s1_ex = sm[[1]]$ex, s1_min = sm[[1]]$min, s1_rest = sm[[1]]$rest, s1_rec = sm[[1]]$rec,
    s2_lab = sensor_label(names(sm)[2]), s2_base = sm[[2]]$base, s2_ex = sm[[2]]$ex, s2_min = sm[[2]]$min, s2_rest = sm[[2]]$rest, s2_rec = sm[[2]]$rec, rr_corrected = 100 * attr(D[[k]], "rr_corrected"), rr_missing = sum(!is.finite(D[[k]]$rr_ms)), hr_missing = sum(!is.finite(D[[k]]$hr_bpm))) }))
B <- do.call(rbind, lapply(names(D), function(k) { b <- phase_blocks_table(D[[k]]); i <- grep("^SmO2", names(b)); names(b)[i] <- paste0("SmO2 sensor ", seq_along(i), " mean (%)"); cbind(case = as.integer(k), b) }))
write.csv(W, "results/studyS_windows.csv", row.names = FALSE); write.csv(C, "results/studyS_conv.csv", row.names = FALSE)
write.csv(B, "results/studyS_blocks.csv", row.names = FALSE)
writeLines(sprintf("tolerance HR %.3f bpm, RR %.3f ms", tol$HR, tol$RR), "results/studyS_log.txt")
print(W[, c("case", "signal", "window", "Continuation", "ContRel", "cont_own", "DFA_a1", "FD", "SD")], digits = 3)
# v8.2: load, response and recovery of each repeated set; cost index, perturbation point (thresholds 0.10, 0.20, 0.30) and
# the readings of the fluctuations in the 300 s before and after it
REP <- do.call(rbind, lapply(names(D), function(k) { R <- phase_repetitions(D[[k]]); j <- cost_point(R); i <- grep("_desat$", names(R)); names(R)[i] <- paste0("sm", seq_along(i), "_desat"); cbind(case = as.integer(k), R, point = seq_len(nrow(R)) == j,
  base = attr(R, "base"), typical = attr(R, "typical"), hr_tol = attr(R, "HR_tol"), sm_tol = attr(R, "SmO2_tol") %||% NA) }))
CP <- do.call(rbind, lapply(names(D), function(k) { R <- phase_repetitions(D[[k]])
  do.call(rbind, lapply(c(0.10, 0.20, 0.30), function(th) { j <- cost_point(R, th); cx <- cost_context(D[[k]], R, j, tol$RR); cr <- cost_context(D[[k]], R, j)
    data.frame(case = as.integer(k), thr = th, block = if (is.na(j)) NA else R$block[j], t_min = if (is.na(j)) NA else R$t_min[j], exercise = if (is.na(j)) NA else R$exercise[j], rep = if (is.na(j)) NA else R$rep[j],
      cost_pre = cx$cost_pre %||% NA, cost_post = cx$cost_post %||% NA, return_pre = cx$return_pre %||% NA, return_post = cx$return_post %||% NA,
      ar1_pre = cx$ar1_pre %||% NA, ar1_post = cx$ar1_post %||% NA, sd_pre = cx$sd_pre %||% NA, sd_post = cx$sd_post %||% NA, se_pre = cx$se_pre %||% NA, se_post = cx$se_post %||% NA, se_pre_rel = cr$se_pre %||% NA, se_post_rel = cr$se_post %||% NA) })) }))
write.csv(REP, "results/studyS_repetitions.csv", row.names = FALSE); write.csv(CP, "results/studyS_costpoint.csv", row.names = FALSE)
print(CP, digits = 3)
# v1.0: internal load (Banister TRIMP; HR reserve from the baseline HR to the session's highest 5 s HR, because HRmax was not
# measured in these sessions; weighting by the athlete's sex declared in sessions.csv) and its organisation in time (load
# pulses, burstiness, spread, evenness of TRIMP)
source("R/es_load.R"); SX <- setNames(vapply(fs, session_sex, ""), names(D))
LD <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; rest <- mean(d$hr_bpm[tail(which(d$kind == "baseline"), 120)], na.rm = TRUE)
  mx <- max(mean5(d$hr_bpm), na.rm = TRUE); L <- load_organisation(d$hr_bpm, d$time_s, rest, mx, from = min(d$time_s[d$kind != "baseline"]), sex = SX[[k]])
  b <- attr(d, "blocks"); st <- b[b$kind == "exercise" & b$dur_s < 300, ]; L2 <- load_organisation(d$hr_bpm, d$time_s, rest, mx, from = min(st$t0), to = max(st$t1) + 60, sex = SX[[k]])
  data.frame(case = as.integer(k), sex = SX[[k]], hr_rest = rest, hr_max = mx, duration_min = L$duration_min, trimp = L$trimp, trimp_min = L$trimp_min, n_pulses = L$n_pulses, pulses_10min = L$pulses_10min,
             burstiness = L$burstiness, spread = L$spread, evenness = L$evenness, res_trimp = L2$trimp, res_pulses = L2$n_pulses, res_burstiness = L2$burstiness) }))
CUM <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; rest <- LD$hr_rest[LD$case == as.integer(k)]; mx <- LD$hr_max[LD$case == as.integer(k)]
  L <- load_organisation(d$hr_bpm, d$time_s, rest, mx, from = min(d$time_s[d$kind != "baseline"]), sex = SX[[k]])
  rbind(data.frame(case = as.integer(k), t_min = L$t / 60, cum = L$cum, pulse = FALSE), if (length(L$pulse_t)) data.frame(case = as.integer(k), t_min = L$pulse_t / 60, cum = approx(L$t, L$cum, L$pulse_t)$y, pulse = TRUE)) }))
write.csv(LD, "results/studyS_load.csv", row.names = FALSE); write.csv(CUM, "results/studyS_load_cum.csv", row.names = FALSE); print(LD, digits = 3)
