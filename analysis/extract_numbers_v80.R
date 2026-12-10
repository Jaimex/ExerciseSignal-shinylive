# Numbers of manuscript v16.0 (ExerciseSignal 1.0.0): reads the result files of study_hu2.R, study_hu2_tol.R and
# study_sessions.R and the test logs, and writes results/numbers.json, from which every number in the paper and the
# supplement is inserted. Run from the repository root with a UTF-8 locale.
suppressPackageStartupMessages(library(jsonlite))
f <- function(x, d = 1) sub("^-", "−", formatC(x, format = "f", digits = d)); md <- function(x, d = 2) f(median(x, na.rm = TRUE), d)
rg <- function(x, d = 0) paste0(f(min(x, na.rm = TRUE), d), "–", f(max(x, na.rm = TRUE), d))
# paired change: Hodges-Lehmann estimate, Wilcoxon 95% CI, and how many participants changed in each direction
hl <- function(d, dig = 2, dir = "lower") { d <- d[is.finite(d)]; w <- suppressWarnings(wilcox.test(d, conf.int = TRUE, exact = FALSE))
  sprintf("%s [95%% CI %s to %s; %s in %d of %d]", f(w$estimate, dig), f(w$conf.int[1], dig), f(w$conf.int[2], dig), dir, if (dir == "lower") sum(d < 0) else sum(d > 0), length(d)) }
J <- list(version = "1.0.0")
# descriptive paired change (no inference): median of the differences and how many participants changed in each direction
chg <- function(d, dig = 2, dir = "lower") { d <- d[is.finite(d)]; sprintf("median change %s; %s in %d of %d", sub("^([0-9])", "+\\1", f(median(d), dig)), dir, if (dir == "lower") sum(d < 0) else sum(d > 0), length(d)) }
# ---------------- laboratory tests
R <- read.csv("results/studyR_hu2.csv"); TL <- read.csv("results/studyR_tol.csv"); RS <- read.csv("results/studyR_rr_summary.csv"); MT <- read.csv("results/studyR_meta.csv")
SR <- R[R$has_smo2, ]; th <- TL[TL$signal == "HR", ]; ts <- TL[TL$signal == "SmO2", ]
k8 <- SR$case[which.min(abs(SR$raw32 - median(SR$raw32)) + abs(SR$res32 - median(SR$res32)))]; r8 <- R[R$case == k8, ]
J$sR <- list(n = nrow(R), n_smo2 = nrow(SR), peak_rg = rg(R$peak_power), n_smo2_out = MT$n_smo2_no_sensor + MT$n_smo2_low_amplitude, ramp_rg = paste0(MT$ramp_s_min, "–", MT$ramp_s_max),
  hr_r2 = md(100 * R$hr_r2, 1), hr_r2_rg = rg(100 * R$hr_r2, 1), sm_r2 = md(100 * SR$sm_r2, 1), sm_r2_rg = rg(100 * SR$sm_r2, 1), sm_delay = md(SR$sm_model_delay, 0), sm_delay_rg = rg(SR$sm_model_delay),
  hr_a1_raw = md(R$hr_raw_a1), hr_a1_adj = md(R$hr_adj_a1), hr_adj_ci = hl(R$hr_adj_a1 - R$hr_raw_a1), hr_shift_ci = hl(R$hr_shift_a1 - R$hr_raw_a1),
  sm_a1_raw = md(SR$sm_raw_a1), sm_a1_adj = md(SR$sm_adj_a1), sm_adj_ci = hl(SR$sm_adj_a1 - SR$sm_raw_a1), sm_shift_ci = hl(SR$sm_shift_a1 - SR$sm_raw_a1),
  tol_raw = md(th$tol_raw), tol_res = md(th$tol_res), c_raw_own = md(th$c_raw_own, 0), c_raw_common = md(th$c_raw_common, 0), c_res = md(th$c_res, 0),
  se_raw_own = md(th$se_raw_own), se_raw_common = md(th$se_raw_common), se_res = md(th$se_res),
  se_own_ci = hl(th$se_res - th$se_raw_own, dir = "higher"), se_common_ci = hl(th$se_res - th$se_raw_common, dir = "higher"),
  sm_se_own_ci = hl(ts$se_res - ts$se_raw_own, dir = "higher"), sm_se_common_ci = hl(ts$se_res - ts$se_raw_common, dir = "higher"),
  fd_raw = md(th$fd_raw), fd_res = md(th$fd_res), fd_ci = hl(th$fd_res - th$fd_raw, dir = "higher"), sm_fd_raw = md(ts$fd_raw), sm_fd_res = md(ts$fd_res),
  fd_a1_rho = f(cor(th$fd_res, th$a1_res, method = "spearman"), 2), fd_a1_rho_sm = f(cor(ts$fd_res, ts$a1_res, method = "spearman"), 2),
  raw16 = md(SR$raw16), raw32 = md(SR$raw32), raw64 = md(SR$raw64), res16 = md(SR$res16), res32 = md(SR$res32), res64 = md(SR$res64),
  cp_ci = hl(SR$res32 - SR$raw32, dir = "higher"), n_raw_neg = sum(SR$raw32 < 0),
  hr70_rg = paste0(f(100 * min(R$hr70_frac, na.rm = TRUE), 0), "–", f(100 * max(R$hr70_frac, na.rm = TRUE), 0), "%"),
  sm70_rg = paste0(f(100 * min(SR$smo2_70_frac, na.rm = TRUE), 0), "–", f(100 * max(SR$smo2_70_frac, na.rm = TRUE), 0), "%"),
  hr_a1_adj_rg = rg(R$hr_adj_a1, 2), n_hr_adj_gt1 = sum(R$hr_adj_a1 > 1), sm_a1_adj_rg = rg(SR$sm_adj_a1, 2), n_sm_adj_gt1 = sum(SR$sm_adj_a1 > 1),
  hr_adj_chg = chg(R$hr_adj_a1 - R$hr_raw_a1), sm_adj_chg = chg(SR$sm_adj_a1 - SR$sm_raw_a1), hr_shift_chg = chg(R$hr_shift_a1 - R$hr_raw_a1, dir = "lower"),
  se_own_chg = chg(th$se_res - th$se_raw_own, dir = "higher"), se_common_chg = chg(th$se_res - th$se_raw_common, dir = "higher"),
  se_own_med = sub("-", "\u2212", sprintf("%+.2f", median(th$se_res - th$se_raw_own)), fixed = TRUE), se_common_med = sub("-", "\u2212", sprintf("%+.2f", median(th$se_res - th$se_raw_common)), fixed = TRUE),
  sm_se_own_chg = chg(ts$se_res - ts$se_raw_own, dir = "higher"), sm_se_common_chg = chg(ts$se_res - ts$se_raw_common, dir = "higher"),
  fd_chg = chg(th$fd_res - th$fd_raw, dir = "higher"), cp_chg = chg(SR$res32 - SR$raw32, dir = "higher"), n_res_near0 = sum(abs(SR$res32) < 0.2),
  c8_case = k8, c8_peak = f(r8$peak_power, 0), c8_hrpk = f(r8$hr_peak, 0), c8_smfall = f(r8$smo2_wu - r8$smo2_min, 0), c8_hr_r2 = f(100 * r8$hr_r2, 1), c8_sm_r2 = f(100 * r8$sm_r2, 1),
  c8_delay = f(r8$sm_model_delay, 0), c8_raw32 = f(r8$raw32, 2), c8_res32 = f(r8$res32, 2),
  rr_n_fall = sum(RS$rho_rr_int < 0, na.rm = TRUE), rr_rho = md(RS$rho_rr_int), hz_n_rise = sum(RS$rho_hz_int > 0, na.rm = TRUE), hz_rho = md(RS$rho_hz_int),
  rrsec_rise = sum(RS$rho_rrsec_int > 0, na.rm = TRUE), rrsec_rho = md(RS$rho_rrsec_int), sd_fall = sum(RS$rho_sd_int < 0, na.rm = TRUE), sd_rho = md(RS$rho_sd_int), rr_corr_max = f(100 * max(RS$corrected), 1))
# ---------------- sessions
W <- read.csv("results/studyS_windows.csv"); C <- read.csv("results/studyS_conv.csv"); tl <- as.numeric(regmatches(readLines("results/studyS_log.txt"), gregexpr("[0-9.]+", readLines("results/studyS_log.txt")))[[1]])
wk <- function(w) c(Baseline = "base", "Resistance (end)" = "res", "Run (end)" = "run", Recovery = "rec")[[w]]
tl <- c(W$tol[W$signal == "HR"][1], W$tol[W$signal == "RR"][1]); J$sS <- list(n = nrow(C), tol_hr = f(tl[1], 2), tol_rr = f(tl[2], 1))
for (i in seq_len(nrow(C))) { c0 <- C[i, ]; k <- paste0("c", c0$case)
  v <- list(dur = f(c0$duration_min, 0), n_ex = c0$n_ex, ex_min = f(c0$ex_min, 1), hr_base = f(c0$hr_base, 0), hr_ex = f(c0$hr_ex, 0), hr_peak = f(c0$hr_peak, 0), hrr60 = f(c0$hrr60, 0),
    drop_first = f(c0$drop_first, 0), drop_last = f(c0$drop_last, 0), rmssd_base = f(c0$rmssd_base, 0), rmssd_rec = f(c0$rmssd_rec, 0), rr_base = f(c0$rr_base, 0),
    s1 = c0$s1_lab, s2 = c0$s2_lab, s1_min = f(c0$s1_min, 0), s2_min = f(c0$s2_min, 0), s1_base = f(c0$s1_base, 0), s2_base = f(c0$s2_base, 0), s1_rec = f(c0$s1_rec, 0), s2_rec = f(c0$s2_rec, 0))
  w <- W[W$case == c0$case, ]
  for (j in seq_len(nrow(w))) { p <- paste0(tolower(w$signal[j]), "_", wk(w$window[j]))
    v[[paste0(p, "_c")]] <- f(w$Continuation[j], 0); v[[paste0(p, "_cr")]] <- f(w$ContRel[j], 0); v[[paste0(p, "_a1")]] <- f(w$DFA_a1[j], 2); v[[paste0(p, "_fd")]] <- f(w$FD[j], 2); v[[paste0(p, "_sd")]] <- f(w$SD[j], if (w$signal[j] == "HR") 1 else 0)
    v[[paste0(p, "_se")]] <- f(w$SampEn[j], 2); v[[paste0(p, "_ser")]] <- f(-log(w$ContRel[j] / 100), 2); v[[paste0(p, "_a1nf")]] <- f(w$a1_nofilter[j], 2); v[[paste0(p, "_crnf")]] <- f(w$cr_nofilter[j], 0); v[[paste0(p, "_sdnf")]] <- f(w$sd_nofilter[j], 0) }
  J$sS[[k]] <- v }
hrw <- W[W$signal == "HR", ]; J$sS$hr_a1_rg <- rg(hrw$DFA_a1[hrw$window != "Run (end)"], 2)
rrw <- W[W$signal == "RR", ]; J$sS$rr_corr_rg <- rg(C$rr_corrected, 1); J$sS$a1_filter_max <- f(max(abs(rrw$DFA_a1 - rrw$a1_nofilter)), 2)
J$sS$rr_base_a1_rg <- rg(rrw$DFA_a1[rrw$window == "Baseline"], 2); J$sS$rr_base_a1nf_rg <- rg(rrw$a1_nofilter[rrw$window == "Baseline"], 2)
# ---------------- load, response and recovery of repeated sets; perturbation point
RP <- read.csv("results/studyS_repetitions.csv"); CP <- read.csv("results/studyS_costpoint.csv")
for (i in sort(unique(RP$case))) { r <- RP[RP$case == i, ]; c2 <- CP[CP$case == i & CP$thr == 0.2, ]; k <- paste0("c", i)
  v <- list(n_sets = nrow(r), n_rep = sum(r$rep >= 2), cost1 = f(mean(r$cost[r$rep == 1]), 0), cost2 = f(mean(r$cost[r$rep >= 2]), 0),
    ret1 = f(mean(r$return_level[r$rep == 1]), 0), ret2 = f(mean(r$return_level[r$rep >= 2]), 0), ci_rg = rg(r$cost_index[r$rep >= 2], 2),
    hr_se1 = md(r$HR_se1), hr_xse = md(r$HR_xse), sm_se1 = md(r$SmO2_se1), sm_xse = md(r$SmO2_xse), hr_tol = f(r$hr_tol[1], 2), sm_tol = f(r$sm_tol[1], 2),
    has_point = !is.na(c2$t_min))
  if (!is.na(c2$t_min)) v <- c(v, list(pt_t = f(c2$t_min, 1), pt_ex = gsub("_", " ", c2$exercise), pt_rep = c2$rep, pt_block = sum(r$block <= c2$block),
    pt_cost_pre = f(c2$cost_pre, 0), pt_cost_post = f(c2$cost_post, 0), pt_cost_pct = f(100 * (c2$cost_post / c2$cost_pre - 1), 0),
    pt_ret_pre = f(c2$return_pre, 0), pt_ret_post = f(c2$return_post, 0), pt_se_pre = f(c2$se_pre, 2), pt_se_post = f(c2$se_post, 2),
    pt_ser_pre = f(c2$se_pre_rel, 2), pt_ser_post = f(c2$se_post_rel, 2), pt_ar1_pre = f(c2$ar1_pre, 2), pt_ar1_post = f(c2$ar1_post, 2), pt_sd_pre = f(c2$sd_pre, 0), pt_sd_post = f(c2$sd_post, 0)))
  v$pt10 <- if (is.na(CP$t_min[CP$case == i & CP$thr == 0.1])) "none" else paste0(f(CP$t_min[CP$case == i & CP$thr == 0.1], 1), " min")
  v$pt30 <- if (is.na(CP$t_min[CP$case == i & CP$thr == 0.3])) "none" else paste0(f(CP$t_min[CP$case == i & CP$thr == 0.3], 1), " min")
  J$sP[[k]] <- v }
J$sP$thr <- "0.20"
# ---------------- internal load of the sessions and its organisation
LD <- read.csv("results/studyS_load.csv")
for (i in seq_len(nrow(LD))) { l <- LD[i, ]; J$sL[[paste0("c", l$case)]] <- list(trimp = f(l$trimp, 0), trimp_min = f(l$trimp_min, 2), dur = f(l$duration_min, 0), rest = f(l$hr_rest, 0), max = f(l$hr_max, 0),
  pulses = l$n_pulses, p10 = f(l$pulses_10min, 1), B = f(l$burstiness, 2), spread = f(l$spread, 2), even = f(l$evenness, 2), res_trimp = f(l$res_trimp, 0), res_B = f(l$res_burstiness, 2)) }
J$tabLoad <- c(list(c("Case", "Duration after baseline (min)", "HR reserve used (bpm)", "TRIMP (per min)", "Load pulses (per 10 min)", "Burstiness", "Spread of pulses", "Evenness of TRIMP")),
  lapply(seq_len(nrow(LD)), function(i) { l <- LD[i, ]; c(as.character(l$case), f(l$duration_min, 0), paste0(f(l$hr_rest, 0), "–", f(l$hr_max, 0)), sprintf("%s (%s)", f(l$trimp, 0), f(l$trimp_min, 2)),
    sprintf("%d (%s)", l$n_pulses, f(l$pulses_10min, 1)), f(l$burstiness, 2), f(l$spread, 2), f(l$evenness, 2)) }))

# ---------------- exercise tasks
TB <- read.csv("results/studyT_bouts.csv"); TV <- read.csv("results/studyT_variations.csv"); TW <- read.csv("results/studyT_concordance.csv")
lab <- function(v) gsub("_", " ", v); fam_lab <- c(Jump = "jumps", Lunges = "lunges", PushUp = "push-ups", Running = "running", Squat = "squats", Throws = "throws")
J$sT <- list(n = nrow(TB), people = length(unique(TB$person)), fam = length(unique(TB$family)), var = nrow(TV), ppl_rg = rg(as.numeric(table(unique(TB[, c("family", "person")])$family))),
  dur_rg = rg(TB$dur_s), rise_rg = rg(TV$hr_rise), still = sum(TB$hr_end_change >= 3, na.rm = TRUE), still_n = sum(is.finite(TB$hr_end_change)),
  still_pct = f(100 * mean(TB$hr_end_change >= 3, na.rm = TRUE), 0), hr0 = f(median(TB$hr_start, na.rm = TRUE), 0), hr0_rg = paste0(f(quantile(TB$hr_start, 0.25, na.rm = TRUE), 0), "–", f(quantile(TB$hr_start, 0.75, na.rm = TRUE), 0)), spread_rg = rg(TV$spread, 2))
gv <- function(fa, va, k, d = 0) f(TV[TV$family == fa & TV$variation == va, k], d)
# systems view for short series (TRIMP of the bout, timing, coordination, sensor check) and sensitivity without flagged bouts
SF <- read.csv("results/studyT_sens_flag.csv")
J$sT$trimp_rg <- rg(TV$trimp, 1); J$sT$timing_rg <- rg(TV$timing, 0); J$sT$coord_rg <- rg(TV$coord, 1); J$sT$coord_med <- md(TB$coord_pr, 1)
J$sT$timing_med <- md(TB$timing_spread, 0); J$sT$flag_n <- SF$n_flag
J$sT$tread <- list(hr = gv("Running", "Treadmill", "thalf_hr"), thigh = gv("Running", "Treadmill", "thalf_a"), calf = gv("Running", "Treadmill", "thalf_b"),
                   timing = gv("Running", "Treadmill", "timing"), coord = gv("Running", "Treadmill", "coord", 1))
J$sF <- list(n = SF$n_flag, W = f(SF$squat_soleus_W, 2), course_small = SF$course_small, course_n = SF$course_n, course_abs = f(SF$course_abs_med, 1),
             still_pct = f(100 * SF$still / SF$still_n, 0), top_n = SF$squat_soleus_topn, top_var = lab(SF$squat_soleus_top))
ot <- TV[order(-TV$timing), ]; otr <- TV[order(-TV$trimp), ]
vt <- function(r) list(fam = r$family, var = lab(r$variation), timing = f(r$timing, 0), coord = f(r$coord, 1), trimp = f(r$trimp, 1))
J$sT$tim_hi <- lapply(1:3, function(i) vt(ot[i, ]))
J$sT$trimp_hi <- lapply(1:2, function(i) vt(otr[i, ])); J$sT$trimp_lo <- vt(otr[nrow(otr), ])
J$sT$hurdles <- vt(TV[TV$family == "Jump" & TV$variation == "Hurdles", ]); J$sT$high_knees <- vt(TV[TV$family == "Running" & TV$variation == "High_Knees", ])
for (fa in unique(TV$family)) { d <- TV[TV$family == fa, ]; J$sT[[fa]] <- list(
  rise_min = f(min(d$hr_rise), 0), rise_max = f(max(d$hr_rise), 0), var_min = lab(d$variation[which.min(d$hr_rise)]), var_max = lab(d$variation[which.max(d$hr_rise)]),
  a_min = f(min(d$desat_a), 0), a_max = f(max(d$desat_a), 0), avar_min = lab(d$variation[which.min(d$desat_a)]), avar_max = lab(d$variation[which.max(d$desat_a)]),
  b_min = f(min(d$desat_b), 0), b_max = f(max(d$desat_b), 0), bvar_min = lab(d$variation[which.min(d$desat_b)]), bvar_max = lab(d$variation[which.max(d$desat_b)]),
  site_a = d$site_a[1], site_b = d$site_b[1], still = sum(d$n_still), still_n = sum(d$n_end))
  for (m in c("hr_rise", paste0("desat_", d$site_a[1]), paste0("desat_", d$site_b[1]))) { w <- TW[TW$family == fa & TW$measure == m, ]; key <- if (m == "hr_rise") "w_hr" else if (m == paste0("desat_", d$site_a[1])) "w_a" else "w_b"
    J$sT[[fa]][[key]] <- f(w$W, 2); J$sT[[fa]][[paste0(key, "_n")]] <- w$n_people; J$sT[[fa]][[paste0(key, "_top")]] <- lab(w$top); J$sT[[fa]][[paste0(key, "_topn")]] <- w$top_n; J$sT[[fa]][[paste0(key, "_nr")]] <- w$n_rank } }
for (k in list(c("oh", "Throws", "One_Hand_Throw"), c("chest", "Throws", "Chest_Throw"), c("lat", "Lunges", "Lateral"), c("walk", "Lunges", "Walking"))) { v <- TV[TV$family == k[2] & TV$variation == k[3], ]
  J$sT[[paste0("asym_", k[1])]] <- list(abs = f(v$absasym_a, 2), signed = f(v$asym_a, 2), right = v$n_right_a, left = v$n_left_a, n = v$n_asym_a) }
J$sT$w_rg <- rg(TW$W[TW$measure == "hr_rise"], 2)
J$tabTask <- c(list(c("Family", "Variation", "Bouts", "Duration (s)", "HR start → peak (bpm)", "HR rise (bpm)", "Desaturation, main site (pp)", "Desaturation, second site (pp)", "Spread of peak desaturation", "Bouts with HR still rising at the end")),
  lapply(seq_len(nrow(TV)), function(i) { v <- TV[i, ]; c(fam_lab[[v$family]], lab(v$variation), v$n, f(v$dur, 0), paste(f(v$hr_start, 0), "→", f(v$hr_peak, 0)), f(v$hr_rise, 0),
    paste0(f(v$desat_a, 0), " (", v$site_a, ")"), paste0(f(v$desat_b, 0), " (", v$site_b, ")"), f(v$spread, 2), sprintf("%d of %d", v$n_still, v$n_end)) }))
J$tabW <- c(list(c("Family", "People with every variation", "HR rise", "Main site desaturation", "Second site desaturation", "Variation with the largest HR rise (people)")),
  lapply(unique(TV$family), function(fa) { w <- TW[TW$family == fa, ]; c(fam_lab[[fa]], w$n_people[1], f(w$W[1], 2), paste0(f(w$W[2], 2), " (", sub("desat_", "", w$measure[2]), ")"), paste0(f(w$W[3], 2), " (", sub("desat_", "", w$measure[3]), ")"),
    sprintf("%s (%d of %d)", lab(w$top[1]), w$top_n[1], w$n_rank[1])) }))
# time course of the difference between the two muscles
KC <- read.csv("results/studyT_course.csv"); KW <- read.csv("results/studyT_course_windows.csv"); ki <- KC[KC$family == "Running" & KC$variation == "Treadmill", ]
kl <- KC[KC$family == "Lunges", ]; ks <- KC[KC$family == "Squat", ]; kr <- KC[KC$family == "Running", ]
J$sT$course_abs_med <- f(median(abs(KC$change)), 1); J$sT$course_early_med <- f(median(abs(KC$diff_early)), 1); J$sT$course_small <- sum(abs(KC$change) < 10)
J$sK <- list(run_up = sum(kr$n_up), run_nv = sum(kr$n_valid), run_late_rg = rg(kr$diff_late, 0), lunge_late_rg = rg(kl$diff_late, 0), lunge_up = sum(kl$n_up), lunge_nv = sum(kl$n_valid), ex = list(n = ki$n, nv = ki$n_valid, early = f(ki$diff_early, 1), late = f(ki$diff_late, 1), chg = f(ki$change, 1), up = ki$n_up, late_w = ki$late),
  lunge_chg_rg = rg(kl$change, 0), lunge_early_rg = rg(kl$diff_early, 0), squat_early_rg = rg(ks$diff_early, 0), squat_chg_rg = rg(ks$change, 0),
  run_early_rg = rg(kr$diff_early, 0), run_chg_rg = rg(kr$change, 0), win_chg_rg = rg(KW$change, 1), win_nv_rg = rg(KW$n_valid, 0), win_up = paste(KW$n_up, KW$n_valid, sep = "/", collapse = ", "),
  win_all_up = all(KW$n_up == KW$n_valid))
lab2 <- function(v) gsub("_", " ", v)
J$tabCourse <- c(list(c("Family", "Variation", "Muscles (first minus second)", "Late window (s)", "People valid / all", "Difference early, 20–29 s (pp)", "Difference late (pp)", "Median change within people (pp)", "First minus second higher late")),
  lapply(seq_len(nrow(KC)), function(i) { k <- KC[i, ]; c(fam_lab[[k$family]], lab2(k$variation), paste(tolower(k$site_a), "−", tolower(k$site_b)), k$late, paste(k$n_valid, "/", k$n), f(k$diff_early, 1), f(k$diff_late, 1), f(k$change, 1), sprintf("%d of %d", k$n_up, k$n_valid)) }))
J$tabCourseWin <- c(list(c("Early window (s)", "Late window (s)", "People valid", "Difference early (pp)", "Difference late (pp)", "Median change (pp)", "First minus second higher late")),
  lapply(seq_len(nrow(KW)), function(i) { k <- KW[i, ]; c(k$early, k$late, k$n_valid, f(k$diff_early, 1), f(k$diff_late, 1), f(k$change, 1), sprintf("%d of %d", k$n_up, k$n_valid)) }))
# sessions: sensitivity of TRIMP and of the pulse readings
ST <- read.csv("results/studyS_sens_trimp.csv"); SP <- read.csv("results/studyS_sens_pulses.csv")
REC <- ST[ST$recorded, ]   # each athlete's own weighting (sessions.csv)
d12 <- vapply(split(REC, REC$hrmax), function(x) x$trimp[x$case == 1] - x$trimp[x$case == 2], 0)
swap <- vapply(1:3, function(k) { r <- ST[ST$case == k & ST$hrmax == "peak", ]; r$trimp[!r$recorded] - r$trimp[r$recorded] }, 0)
J$sSens <- list(trimp_rg = rg(REC$trimp[REC$case %in% 1:2], 0), d12_rg = rg(d12, 1), swap_max = f(max(abs(swap)), 0), c1_B_rg = rg(SP$burstiness[SP$case == 1], 2), c23_B_rg = rg(SP$burstiness[SP$case %in% 2:3], 2),
  c1_pul_rg = rg(SP$n_pulses[SP$case == 1], 0), c2_pul_rg = rg(SP$n_pulses[SP$case == 2], 0), c3_pul_rg = rg(SP$n_pulses[SP$case == 3], 0), c1_sp_rg = rg(SP$spread[SP$case == 1], 2), c23_sp_rg = rg(SP$spread[SP$case %in% 2:3], 2))
sens_row <- function(x, lab) { x <- x[order(x$case), ]; c(lab, x$hrmax[1], f(x$trimp[1], 0), f(x$trimp[2], 0), f(x$trimp[3], 0), paste(f(x$evenness, 2), collapse = " / ")) }
HM <- c("peak", "peak + 5", "peak + 10")
J$tabSensTrimp <- unname(c(list(c("Weighting", "Maximal HR", "Case 1 TRIMP", "Case 2 TRIMP", "Case 3 TRIMP", "Evenness (Cases 1 / 2 / 3)")),
  lapply(HM, function(h) sens_row(REC[REC$hrmax == h, ], "athlete's sex (women, men, women)")),
  lapply(HM, function(h) sens_row(ST[ST$sex == "men" & ST$hrmax == h, ], "men for all")),
  lapply(HM, function(h) sens_row(ST[ST$sex == "women" & ST$hrmax == h, ], "women for all"))))
J$tabSensPulses <- unname(c(list(c("Rise (bpm)", "Fall (bpm)", "Case 1 pulses · burstiness · spread", "Case 2 pulses · burstiness · spread", "Case 3 pulses · burstiness · spread")),
  lapply(split(SP, paste(SP$rise, SP$fall))[unique(paste(SP$rise, SP$fall))], function(x) { x <- x[order(x$case), ]
    c(x$rise[1], x$fall[1], vapply(1:3, function(i) sprintf("%d · %s · %s", x$n_pulses[i], f(x$burstiness[i], 2), f(x$spread[i], 2)), "")) })))
# ---------------- worked example (Figure 1): the same 181 values in a gradual and in a shuffled order
suppressMessages({ source("R/es_paths.R"); source("R/es_core.R"); source("R/es_signal.R"); source("R/es_teach.R") }); OO <- order_series(7); otol <- 0.2 * sd(OO$A); qB <- sampen_report(OO$B, otol); qD <- sampen_report(OO$D, otol)
J$sO <- list(n = length(OO$B), mean = f(mean(OO$B), 0), sd = f(sd(OO$B), 0), tol = f(otol, 1), B_A = format(qB$A, big.mark = ","), B_B = format(qB$B, big.mark = ","), D_A = qD$A, D_B = qD$B,
  B_cont = f(100 * qB$continuation, 0), D_cont = f(100 * qD$continuation, 0), B_se = f(qB$value, 2), D_se = f(qD$value, 2))
# ---------------- software checks
gn <- function(p, x) as.integer(sub(".*?([0-9]+).*", "\\1", regmatches(x, regexpr(p, x))))
ul <- paste(readLines("results/unit_test_log.txt"), collapse = " "); al <- paste(readLines("results/app_test_log.txt"), collapse = " ")
J$tests <- list(n_unit = gn("PASS [0-9]+", ul), n_unit_fail = gn("FAIL [0-9]+", ul), app_outputs = gn("test: [0-9]+ outputs", al), app_errors = gn("errors = [0-9]+", al))
# ---------------- supplementary tables
J$tabHU2 <- c(list(c("Test", "Peak power (W)", "HR R² (%)", "SmO₂ R² (%)", "SmO₂ delay (s)", "HR α1 raw / residual", "HR continuation: raw own / raw common / residual (%)", "ρDCCA 32 s raw / residual")),
  lapply(seq_len(nrow(R)), function(i) { r <- R[i, ]; t <- th[th$case == r$case, ]
    c(as.character(r$case), f(r$peak_power, 0), f(100 * r$hr_r2, 1), if (r$has_smo2) f(100 * r$sm_r2, 1) else "–", if (r$has_smo2) f(r$sm_model_delay, 0) else "–",
      paste(f(r$hr_raw_a1, 2), "/", f(r$hr_adj_a1, 2)), if (nrow(t)) paste(f(t$c_raw_own, 0), "/", f(t$c_raw_common, 0), "/", f(t$c_res, 0)) else "–",
      if (is.finite(r$raw32)) paste(f(r$raw32, 2), "/", f(r$res32, 2)) else "–") }))
J$tabWin <- c(list(c("Case", "Signal", "Window", "Detrended SD", "SampEn (A of B)", "Continuation at the common tolerance (%)", "Continuation at 0.2 SD of the window (%)", "DFA α1", "RR without artefact filter: SD / α1")),
  lapply(seq_len(nrow(W)), function(i) { w <- W[i, ]; c(as.character(w$case), w$signal, w$window, f(w$SD, if (w$signal == "HR") 1 else 0), sprintf("%s (%d of %d)", f(w$SampEn, 2), w$A, w$B), f(w$Continuation, 0), f(w$ContRel, 0), f(w$DFA_a1, 2), if (w$signal == "RR") paste(f(w$sd_nofilter, 0), "/", f(w$a1_nofilter, 2)) else "–") }))
J$tabRep <- c(list(c("Case", "Set (repetition)", "Time (min)", "Cardiac cost (bpm)", "Return level (bpm)", "SmO₂ desaturation, sensor 1 / 2 (pp)", "Cost index", "Cross-SampEn HR / SmO₂ (first repetition: own SampEn)")),
  lapply(seq_len(nrow(RP)), function(i) { r <- RP[i, ]; c(as.character(r$case), sprintf("%s (%d)%s", gsub("_", " ", r$exercise), r$rep, if (isTRUE(r$point)) " ◆" else ""), f(r$t_min, 1), f(r$cost, 0), f(r$return_level, 0),
    paste(f(r$sm1_desat, 0), "/", f(r$sm2_desat, 0)), if (r$rep == 1) "reference" else f(r$cost_index, 2),
    if (r$rep == 1) paste0("(", f(r$HR_se1, 2), " / ", f(r$SmO2_se1, 2), ")") else paste(f(r$HR_xse, 2), "/", f(r$SmO2_xse, 2))) }))
J$tabConv <- c(list(c("Measure", paste("Case", C$case))), {
  row <- function(lab, v) c(lab, v); list(
  row("Content", c("Resistance circuit, 3 rounds × 5 exercises", "Concurrent: 2 sets × 5 exercises, 10 min run", "Concurrent: 2 rounds × 5 exercises, 10 min run")),
  row("Duration / exercise time (min)", paste(f(C$duration_min, 1), "/", f(C$ex_min, 1))), row("HR baseline / exercise mean / peak (bpm)", paste(f(C$hr_base, 0), "/", f(C$hr_ex, 0), "/", f(C$hr_peak, 0))),
  row("HR drop 60 s after the last exercise (bpm)", f(C$hrr60, 0)), row("HR drop 60 s into the first / last rest (bpm)", paste(f(C$drop_first, 0), "/", f(C$drop_last, 0))),
  row("Mean RR at baseline (ms)", f(C$rr_base, 0)), row("RR samples interpolated (%)", f(C$rr_corrected, 1)), row("RMSSD baseline / recovery (ms, 1 Hz RR)", paste(f(C$rmssd_base, 0), "/", f(C$rmssd_rec, 0))),
  row("SmO₂ sites", paste(C$s1_lab, "/", C$s2_lab)), row("SmO₂ baseline (%)", paste(f(C$s1_base, 0), "/", f(C$s2_base, 0))), row("SmO₂ minimum in exercise (%)", paste(f(C$s1_min, 0), "/", f(C$s2_min, 0))),
  row("SmO₂ end of recovery (%)", paste(f(C$s1_rec, 0), "/", f(C$s2_rec, 0)))) })
# sex of the tested athletes for the TRIMP weighting, from the warm-up power fixed by the protocol (test_sex)
suppressMessages(source("R/es_load.R")); hs <- vapply(Sys.glob("inst/extdata/project/hu2/HU2_test*.csv"), function(f) test_sex(read.csv(f)), "")
J$sR$n_men <- sum(hs == "men"); J$sR$n_women <- sum(hs == "women")
writeLines(toJSON(J, auto_unbox = TRUE, pretty = TRUE), "results/numbers.json"); message("results/numbers.json written")
