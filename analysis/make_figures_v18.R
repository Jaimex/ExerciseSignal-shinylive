# Figures of manuscript v18 (ExerciseSignal 1.0.0, submission version). Run from the repository root with a UTF-8 locale, after
# study_hu2.R, study_hu2_tol.R, study_sessions.R and study_tasks.R. Figures 3A and 7B need the recordings (inst/extdata/project).
#   Figure 5: exercise tasks: where each variation of a family puts the load (heart and two muscle sites).
#   Figure 6: exercise tasks: agreement between people (squats), left-right asymmetry (throws) and time course. Figure S7: lunges.
#   Figure 7: exercise sessions: internal load (TRIMP) and how it was delivered, with invented examples.
#   Figure 8: repeated sets (cost index). Figure S9: comparable 300 s windows. Figure S8: the three sessions, HR and RR.
#   Figure 1: worked example: the same 181 values in a gradual and in a shuffled order (sample entropy).
#   Figure 7: load, response and recovery of each repeated set; cost index and perturbation point.
#   Figure 2: laboratory tests: removing the load, and what counts as similar (group).
#   Figure 3: laboratory tests: heart and muscle beyond the load (one test and the group).
#   Figure 4: laboratory tests: DFA alpha1 and residual SD along the ramp.
#   Figure 5: three exercise sessions: HR and RR with exercise blocks and fixed windows.
#   Figure 6: three exercise sessions: entropy, DFA and fractal dimension by window.
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })
FF <- "DejaVu Sans"; MAG <- "#9b1150"; BLUE <- "#2f5d8a"; GREY <- "#6b7280"; RED <- "#b91c1c"; INK <- "#1f2937"; AMB <- "#b45309"
TH <- theme_minimal(base_size = 8, base_family = FF) + theme(panel.grid.minor = element_blank(), legend.position = "bottom",
  plot.title = element_text(size = 8, hjust = 0, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30"), plot.tag = element_text(face = "bold", size = 9),
  axis.text = element_text(size = 7), legend.text = element_text(size = 7), legend.title = element_blank(), strip.text = element_text(size = 7.5, hjust = 0))
save_fig <- function(p, f, w, h) ggsave(file.path("figures", f), p, width = w, height = h, dpi = 300, bg = "white", device = ragg::agg_png)
CASE <- c("1" = MAG, "2" = BLUE, "3" = AMB)

# ---------------- Figure 1: worked example (same values, two orders)
suppressMessages({ source("R/es_paths.R"); source("R/es_core.R"); source("R/es_signal.R"); source("R/es_teach.R") })
OO <- order_series(7); otol <- 0.2 * sd(OO$A)
lab1 <- function(k, nm) { q <- sampen_report(OO[[k]], otol); sprintf("%s: SampEn %.2f · %s of %s pairs continued (%.0f%%)", nm, q$value, format(q$A, big.mark = ","), format(q$B, big.mark = ","), 100 * q$continuation) }
O1 <- rbind(data.frame(t = seq_along(OO$B) - 1, v = OO$B, k = lab1("B", "Gradual")), data.frame(t = seq_along(OO$D) - 1, v = OO$D, k = lab1("D", "Shuffled")))
O1$k <- factor(O1$k, unique(O1$k))
p1a <- ggplot(O1, aes(t, v)) + geom_line(colour = INK, linewidth = 0.35) + geom_point(size = 0.4, colour = INK) + facet_wrap(~k, ncol = 1) +
  labs(x = "Sample", y = "Value", title = "Same values, different order", subtitle = sprintf("both series: mean %.0f, SD %.0f; tolerance ±%.1f", mean(OO$B), sd(OO$B), otol)) + TH
p1b <- ggplot(data.frame(v = OO$B), aes(v)) + geom_histogram(bins = 18, fill = "grey70", colour = "white") + labs(x = "Value", y = "Count", title = "One histogram for both") + TH
save_fig((p1a | p1b) + plot_layout(widths = c(2.4, 1)) + plot_annotation(tag_levels = "A"), "Figure1_v12_order.png", 7.4, 3.4); message("Figure 1 written")

# ---------------- Figure 2: laboratory tests, removing the load and what counts as similar
R <- read.csv("results/studyR_hu2.csv"); TL <- read.csv("results/studyR_tol.csv")
A1 <- rbind(data.frame(case = R$case, s = "HR", k = "Recorded", v = R$hr_raw_a1), data.frame(case = R$case, s = "HR", k = "Residual", v = R$hr_adj_a1),
            data.frame(case = R$case, s = "SmO₂", k = "Recorded", v = R$sm_raw_a1), data.frame(case = R$case, s = "SmO₂", k = "Residual", v = R$sm_adj_a1))
A1$k <- factor(ifelse(A1$k == "Recorded", "Rec.", "Res."), c("Rec.", "Res.")); A1 <- A1[is.finite(A1$v) & !(A1$s == "SmO₂" & !A1$case %in% R$case[R$has_smo2]), ]
paired <- function(d, cols, yl, tt, sub = NULL) ggplot(d, aes(k, v)) + geom_line(aes(group = case), colour = "grey80", linewidth = 0.3) + geom_point(aes(colour = k), size = 0.9) +
  stat_summary(fun = median, geom = "crossbar", width = 0.45, linewidth = 0.3) + scale_colour_manual(values = cols, guide = "none") + labs(x = NULL, y = yl, title = tt, subtitle = sub) + TH + theme(axis.text.x = element_text(size = 6.5))
pA <- paired(A1, c(GREY, MAG), "DFA α1 (4–16 s)", "Removing the load", "recorded signal and residual") + facet_wrap(~s)
th <- TL[TL$signal == "HR", ]
CT <- rbind(data.frame(case = th$case, k = "Recorded,\nown tol.", v = th$c_raw_own), data.frame(case = th$case, k = "Recorded,\nresidual's tol.", v = th$c_raw_common),
            data.frame(case = th$case, k = "Residual", v = th$c_res)); CT$k <- factor(CT$k, unique(CT$k))
pB <- paired(CT, c(GREY, AMB, MAG), "Similar continuation (%)", "What counts as similar (HR)", sprintf("tolerance: own 0.2 SD of recorded HR (median ±%.1f bpm)\nor of the residual (±%.2f bpm)", median(th$tol_raw), median(th$tol_res)))
FD <- rbind(data.frame(case = TL$case, s = ifelse(TL$signal == "HR", "HR", "SmO₂"), k = "Rec.", v = TL$fd_raw), data.frame(case = TL$case, s = ifelse(TL$signal == "HR", "HR", "SmO₂"), k = "Res.", v = TL$fd_res))
pC <- paired(FD, c(GREY, MAG), "Higuchi FD (kmax 8)", "Fractal dimension") + facet_wrap(~s)
save_fig((pA | pB) + plot_layout(widths = c(1.2, 1)) + plot_annotation(tag_levels = "A"), "Figure2_v16_load_tolerance.png", 7.4, 3.2); message("Figure 2 written")

# ---------------- Figure 3: heart and muscle beyond the load
SR <- R[R$has_smo2, ]; k8 <- SR$case[which.min(abs(SR$raw32 - median(SR$raw32)) + abs(SR$res32 - median(SR$res32)))]
Dg <- do.call(rbind, lapply(c(16, 32, 64), function(s) rbind(data.frame(case = R$case, scale = s, k = "Recorded signals", rho = R[[paste0("raw", s)]]),
                                                             data.frame(case = R$case, scale = s, k = "After removing the load", rho = R[[paste0("res", s)]]))))
Dg <- Dg[is.finite(Dg$rho), ]; Dg$k <- factor(Dg$k, levels = c("Recorded signals", "After removing the load"))
pG <- ggplot(Dg, aes(k, rho)) + geom_hline(yintercept = 0, colour = "grey60") + geom_line(aes(group = case), colour = "grey80", linewidth = 0.3) +
  geom_point(aes(colour = k), size = 0.9) + geom_line(data = Dg[Dg$case == k8, ], aes(group = case), colour = INK, linewidth = 0.7) +
  stat_summary(fun = median, geom = "crossbar", width = 0.45, linewidth = 0.3) + facet_wrap(~sprintf("%d s", scale)) +
  scale_colour_manual(values = c(GREY, MAG), guide = "none") + scale_x_discrete(labels = c("Rec.", "Res.")) +
  labs(x = NULL, y = expression(rho[DCCA]~"HR–SmO"[2]), title = sprintf("%d tests: HR–SmO₂ coupling", nrow(SR)), subtitle = sprintf("recorded and after removing the load; dark line: test %d", k8)) + TH
B70 <- rbind(data.frame(case = R$case, s = "HR", v = R$hr70_frac), data.frame(case = R$case, s = "SmO2", v = R$smo2_70_frac)); B70 <- B70[is.finite(B70$v), ]
pP <- ggplot(B70, aes(s, v)) + geom_line(aes(group = case), colour = "grey80", linewidth = 0.3) + geom_point(aes(colour = s), size = 1.1) +
  stat_summary(fun = median, geom = "crossbar", width = 0.4, linewidth = 0.3) + geom_hline(yintercept = 1, linetype = 3, colour = "grey50") +
  scale_colour_manual(values = c(HR = RED, SmO2 = BLUE), guide = "none") + scale_x_discrete(labels = c("HR", expression(SmO[2]))) +
  labs(x = NULL, y = "Predicted change at 70% of peak\n(fraction of the ramp change)", title = "Same relative power, different response") + TH
suppressMessages({ source("R/es_core.R"); source("R/es_signal.R"); source("R/es_phase.R") })
if (file.exists(sprintf("inst/extdata/project/hu2/HU2_test%d.csv", k8))) {
  df <- read_session(read.csv(sprintf("inst/extdata/project/hu2/HU2_test%d.csv", k8))); a <- analyse_session(df, test = FALSE); t <- df$time_s / 60
  L <- rbind(data.frame(t = t, v = df$power_w, k = "Power (W)"), data.frame(t = t, v = df$hr_bpm, k = "HR (bpm)"), data.frame(t = t, v = df$smo2_pct, k = "SmO₂ (%)"))
  P <- rbind(data.frame(t = t[a$model_hr$used], v = a$model_hr$fitted[a$model_hr$used], k = "HR (bpm)"), data.frame(t = t[a$model_smo2$used], v = a$model_smo2$fitted[a$model_smo2$used], k = "SmO₂ (%)"))
  lv <- c("Power (W)", "HR (bpm)", "SmO₂ (%)"); L$k <- factor(L$k, lv); P$k <- factor(P$k, lv)
  pT <- ggplot(L, aes(t, v)) + geom_line(aes(colour = k), linewidth = 0.35, na.rm = TRUE) + geom_line(data = P, colour = "black", linetype = 2, linewidth = 0.4) +
    facet_grid(k ~ ., scales = "free_y", switch = "y") + scale_colour_manual(values = c("Power (W)" = GREY, "HR (bpm)" = RED, "SmO₂ (%)" = BLUE), guide = "none") +
    labs(x = "Time (min)", y = NULL, title = sprintf("Laboratory test %d", k8),
         subtitle = sprintf("dashed: predicted from power · HR–SmO₂ coupling at 32 s:\n%+.2f recorded, %+.2f residual", R$raw32[R$case == k8], R$res32[R$case == k8])) + TH +
    theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90, hjust = 0.5, size = 7))
  save_fig((pT | pG) + plot_layout(widths = c(1.15, 1)) + plot_annotation(tag_levels = "A"), "Figure3_v13_heart_muscle.png", 7.4, 4.2); message("Figure 3 written")
}

# ---------------- Figure 4: along the ramp (laboratory tests only)
MEAS <- c(rr_a1 = "α1 of RR intervals, in beats\n(4–16 beats)", rr_a1_sec = "α1 of the same intervals, in seconds\n(boxes of 4–16 s)", res_sd = "Spread of what power does not explain\n(SD of the HR residual, bpm)")
B <- read.csv("results/studyR_film_bins.csv"); B <- B[is.finite(B$value) & B$bin >= 25 & B$measure %in% names(MEAS), ]; B$measure <- factor(MEAS[B$measure], levels = MEAS)
M <- aggregate(value ~ measure + bin, B, median); ref <- data.frame(measure = factor(MEAS[1], levels = MEAS), y = 0.75)
p4 <- ggplot(B, aes(bin, value)) + geom_hline(data = ref, aes(yintercept = y), linetype = 3, colour = "grey55", linewidth = 0.3) +
  geom_line(aes(group = case), colour = "grey78", linewidth = 0.3) + geom_line(data = M, colour = MAG, linewidth = 0.9) + geom_point(data = M, colour = MAG, size = 1) +
  facet_wrap(~measure, ncol = 3, scales = "free_y") + scale_x_continuous(breaks = seq(25, 95, 20), labels = paste0(seq(20, 90, 20), "–", seq(30, 100, 20))) +
  labs(x = "Power (% of peak); each test summarised by the median of its 120 s windows in each bin", y = NULL) + TH + theme(axis.text.x = element_text(size = 6, angle = 30, hjust = 1))
save_fig(p4, "Figure4_v16_course.png", 7.4, 2.7); message("Figure 4 written")

# ---------------- Figures 5 and 6: three exercise sessions
fs <- sort(Sys.glob("inst/extdata/project/sessions/S*_*.csv"))
LAB <- c("1" = "Case 1 · resistance circuit", "2" = "Case 2 · concurrent", "3" = "Case 3 · concurrent circuit")
if (length(fs)) {
  D <- lapply(fs, function(f) read_phase_session(read.csv(f))); names(D) <- sub("^S([0-9]+)_.*", "\\1", basename(fs))
  Tr <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; rbind(data.frame(case = k, t = d$time_s / 60, v = d$hr_bpm, s = "HR (bpm)"), data.frame(case = k, t = d$time_s / 60, v = d$rr_ms, s = "RR (ms, 1 Hz)")) }))
  Ex <- do.call(rbind, lapply(names(D), function(k) { b <- attr(D[[k]], "blocks"); b <- b[b$kind == "exercise", ]; data.frame(case = k, x0 = b$t0 / 60, x1 = b$t1 / 60) }))
  Wn <- do.call(rbind, lapply(names(D), function(k) { w <- phase_windows(D[[k]]); data.frame(case = k, x0 = D[[k]]$time_s[w$i0] / 60, x1 = D[[k]]$time_s[w$i1] / 60, lab = c(Baseline = "B", "Resistance (end)" = "R", "Run (end)" = "Run", Recovery = "Rec")[w$window]) }))
  for (o in c("Tr", "Ex", "Wn")) { z <- get(o); z$case <- factor(LAB[z$case], LAB); assign(o, z) }
  p5 <- ggplot() + geom_rect(data = Ex, aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf), fill = MAG, alpha = 0.10) +
    geom_rect(data = Wn, aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf), fill = NA, colour = "grey35", linetype = 3, linewidth = 0.3) +
    geom_line(data = Tr, aes(t, v, colour = s), linewidth = 0.25, na.rm = TRUE) +
    geom_text(data = transform(Wn, s = "HR (bpm)"), aes(x = (x0 + x1) / 2, y = Inf, label = lab), vjust = 1.2, size = 1.9, family = FF, colour = "grey25") +
    facet_grid(s ~ case, scales = "free", switch = "y") + scale_colour_manual(values = c("HR (bpm)" = RED, "RR (ms, 1 Hz)" = "#7f1d1d"), guide = "none") +
    labs(x = "Time (min)", y = NULL) + TH + theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90, hjust = 0.5))
  invisible(p5)   # HR and RR of the three sessions: no longer a supplementary figure (Figure 7B shows HR)
}
W <- read.csv("results/studyS_windows.csv"); W$window <- factor(sub(" \\(end\\)", "", W$window), c("Baseline", "Resistance", "Run", "Recovery")); W$case <- factor(W$case)
W$SampEnRel <- -log(W$ContRel / 100)
V <- rbind(data.frame(W[, c("case", "signal", "window")], m = "Sample entropy,\ncommon tolerance", v = W$SampEn),
           data.frame(W[, c("case", "signal", "window")], m = "Sample entropy,\n0.2 SD of window", v = W$SampEnRel),
           data.frame(W[, c("case", "signal", "window")], m = "DFA α1\n(4–16 s)", v = W$DFA_a1),
           data.frame(W[, c("case", "signal", "window")], m = "Detrended SD", v = W$SD))
V$m <- factor(V$m, unique(V$m)); V$signal <- factor(ifelse(V$signal == "HR", "HR, 1 Hz", "RR, 1 Hz"), c("RR, 1 Hz", "HR, 1 Hz"))
ref <- data.frame(m = factor("DFA α1\n(4–16 s)", levels(V$m)), signal = factor("RR, 1 Hz", levels(V$signal)), y = 0.75)
p6 <- ggplot(V, aes(window, v, colour = case, group = case)) +
  geom_line(linewidth = 0.5) + geom_point(size = 1.3) + facet_wrap(~ signal + m, ncol = 4, scales = "free_y", labeller = function(l) list(paste0(l$signal, "\n", l$m))) +
  scale_colour_manual(values = CASE, labels = LAB, name = NULL) + labs(x = NULL, y = NULL) + TH +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90, hjust = 0.5), axis.text.x = element_text(size = 6, angle = 35, hjust = 1))
save_fig(p6, "FigureS5_v19_windows.png", 7.4, 4.3); message("Figure S5 (session windows) written")

# ---------------- Figure 7: load, response and recovery of each repeated set
RP <- read.csv("results/studyS_repetitions.csv"); CP <- read.csv("results/studyS_costpoint.csv"); CP <- CP[CP$thr == 0.2, ]
RP$case <- factor(LAB[as.character(RP$case)], LAB); CP$case <- factor(LAB[as.character(CP$case)], LAB); RP$Repetition <- factor(pmin(RP$rep, 3), 1:3, c("1st", "2nd", "3rd"))
pk <- CP[!is.na(CP$t_min), ]
# (A) one group per exercise, in the order of the session: did the second (and third) set of the same exercise cost more
# than the first? Case 1 repeats each exercise in rounds; Cases 2 and 3 do two sets of each exercise.
RP$ex <- gsub("_", "\n", sub("^stiff$", "stiff-leg_deadlift", RP$exercise))
RP$exo <- ave(RP$t_min, RP$case, RP$exercise, FUN = min); RP$exf <- factor(paste(RP$case, RP$ex)); RP$xpos <- ave(RP$exo, RP$case, FUN = function(x) as.integer(factor(x)))
RP$xd <- RP$xpos + (RP$rep - 1 - (ave(RP$rep, RP$case, FUN = max) - 1) / 2) * 0.22
pkr <- merge(pk[, c("case", "t_min")], RP, by = c("case", "t_min"))
XL <- unique(RP[, c("case", "xpos", "ex")])
p7a <- ggplot(RP, aes(xd, cost)) + geom_line(aes(group = exf), colour = "grey65", linewidth = 0.4) +
  geom_point(data = pkr, colour = MAG, size = 4.2, shape = 21, stroke = 0.9) +
  geom_point(aes(fill = Repetition), shape = 21, size = 2.3, colour = "white", stroke = 0.3) + facet_wrap(~case, nrow = 1, scales = "free_x") +
  geom_text(data = XL, aes(x = xpos, y = -2, label = ex), vjust = 1, lineheight = 0.85, size = 2.1, family = FF, colour = "grey35", inherit.aes = FALSE) +
  scale_x_continuous(breaks = NULL) + scale_y_continuous(limits = c(-12, NA), breaks = seq(0, 80, 20)) +
  scale_fill_manual(values = c("1st" = "grey60", "2nd" = MAG, "3rd" = INK), name = "Set of the exercise") +
  labs(x = NULL, y = "Cardiac cost (bpm above baseline)", title = "Did a repeated exercise cost more than its first set?", subtitle = "Sets of the same exercise joined by a line, exercises in the order of the session; ring, perturbation point") + TH + theme(legend.title = element_text(size = 7))
save_fig(p7a, "Figure8_v19_cost.png", 7.4, 3.3); message("Figure 8 written")

# ---------------- Figure 7: internal load and how it was delivered (didactic)
source("R/es_load.R")
LD <- read.csv("results/studyS_load.csv"); CU <- read.csv("results/studyS_load_cum.csv")
# (A) what the three organisation readings mean, on invented pulse trains of 30 min
toy <- list("Regular alternation" = seq(1.5, 28.5, length.out = 12),
            "Random arrivals" = { set.seed(4); sort(c(1.5, 28.5, cumsum(rexp(14, 1 / 2.1)) + 1.5))[1:12] },
            "Clustered in bursts" = c(2, 2.6, 3.2, 3.8, 14, 14.6, 15.2, 15.8, 26, 26.6, 27.2, 27.8),
            "Concentrated in one part" = seq(1, 11, length.out = 12))
TY <- do.call(rbind, lapply(names(toy), function(k) { x <- toy[[k]]; cnt <- tabulate(pmin(5, 1 + floor(5 * x / 30)), 5); q <- cnt / sum(cnt); q <- q[q > 0]
  data.frame(k = k, t = x, B = burstiness(diff(x)), S = -sum(q * log(q)) / log(5)) }))
TY$k <- factor(TY$k, names(toy)); TL <- unique(TY[, c("k", "B", "S")])
pa <- ggplot(TY, aes(t, k)) + geom_vline(xintercept = seq(6, 24, 6), colour = "grey85", linewidth = 0.3) + geom_point(shape = 124, size = 4, colour = INK) +
  geom_text(data = TL, aes(x = 31, y = k, label = gsub("-", "\u2212", sprintf("burstiness %+.2f · spread %.2f", B, S), fixed = TRUE)), hjust = 0, size = 2.3, family = FF, colour = MAG) +
  scale_x_continuous(limits = c(0, 46), breaks = seq(0, 30, 6), labels = c(seq(0, 24, 6), "30 min")) + scale_y_discrete(limits = rev(levels(TY$k))) +
  labs(x = "Each tick is one load pulse; grey lines divide the session into five equal parts", y = NULL, title = "What the readings mean (invented examples)",
       subtitle = "Burstiness: −1 when every gap between pulses is the same, about 0 when the gaps vary as in random arrivals,\ntowards +1 when pulses come in clusters. Spread: 1 when each fifth of the session holds the same number of pulses.") + TH + theme(panel.grid = element_blank())
# (B) the three sessions: HR with load pulses and the five parts used for the spread
if (length(fs)) {
  HRt <- do.call(rbind, lapply(names(D), function(k) { d <- D[[k]]; i <- d$kind != "baseline" | cumsum(d$kind != "baseline") > 0; t0 <- min(d$time_s[d$kind != "baseline"])
    data.frame(case = factor(LAB[k], LAB), t = (d$time_s - t0) / 60, hr = d$hr_bpm)[d$time_s >= t0, ] }))
  PU <- CU[CU$pulse, ]; PU$case <- factor(LAB[as.character(PU$case)], LAB); PU$t <- PU$t_min - ave(CU$t_min, CU$case, FUN = min)[CU$pulse]
  PT <- do.call(rbind, lapply(seq_len(nrow(LD)), function(i) data.frame(case = factor(LAB[as.character(LD$case[i])], LAB), x = LD$duration_min[i] * (1:4) / 5)))
  LB2 <- setNames(gsub(" -", " \u2212", sprintf("%s · %s\nTRIMP %.0f · %.1f pulses/10 min\nburstiness %+.2f · spread %.2f\nevenness %.2f", LAB[as.character(LD$case)], ifelse(LD$sex == "women", "woman", "man"), LD$trimp, LD$pulses_10min, LD$burstiness, LD$spread, LD$evenness), fixed = TRUE), LAB[as.character(LD$case)])
  pb <- ggplot(HRt, aes(t, hr)) + geom_vline(data = PT, aes(xintercept = x), colour = "grey80", linewidth = 0.3) + geom_line(aes(colour = case), linewidth = 0.3, na.rm = TRUE) +
    geom_point(data = PU, aes(x = t, y = Inf), shape = 25, size = 1.4, fill = INK, colour = INK, vjust = 1) +
    facet_wrap(~case, nrow = 1, scales = "free_x", labeller = as_labeller(LB2)) + scale_colour_manual(values = setNames(CASE, LAB), guide = "none") + coord_cartesian(clip = "off") +
    labs(x = "Time after baseline (min)", y = "HR (bpm)", title = "Three exercise sessions: load pulses (triangles) and the five parts of each session") + TH + theme(panel.grid.major.x = element_blank(), strip.text = element_text(margin = margin(b = 9)))
}
# (C) evenness: share of the session's TRIMP accumulated against the share of time
CU$case <- factor(LAB[as.character(CU$case)], LAB); CU$tt <- ave(CU$t_min, CU$case, FUN = function(x) (x - min(x)) / (max(x) - min(x))); CU$cc <- ave(CU$cum, CU$case, FUN = function(x) x / max(x))
pc <- ggplot(CU[!CU$pulse, ], aes(100 * tt, 100 * cc, colour = case)) + geom_abline(slope = 1, intercept = 0, linetype = 3, colour = "grey55") + geom_line(linewidth = 0.7) +
  scale_colour_manual(values = setNames(CASE, LAB), name = NULL, labels = function(x) sub(" ·.*", "", x)) + coord_equal() + labs(x = "Share of the session (%)", y = "Share of the session's TRIMP (%)", title = "Evenness",
  subtitle = "On the diagonal, TRIMP accumulates at the same rate\nthroughout; below it, a late block supplies most of the load") + TH +
  theme(legend.position = c(0.03, 0.97), legend.justification = c(0, 1), legend.key.size = unit(0.35, "cm"), legend.background = element_rect(fill = "white", colour = NA))
# key to panel C: what each line ends at
pk7 <- ggplot() + annotate("text", x = 0, y = 0.62, hjust = 0, vjust = 0.5, size = 2.6, family = FF, lineheight = 1.05, colour = "grey20",
  label = "How to read C\n\nCase 1 stays close to the diagonal. Every part of the\nsession added a similar share of its TRIMP.\n\nIn Cases 2 and 3 the curves stay low and then rise\nsteeply. The final run supplied most of the TRIMP,\nso the load came in one late block.") +
  xlim(0, 1) + ylim(0, 1) + theme_void()
pd <- ggplot(LD, aes(burstiness, trimp, colour = factor(LAB[as.character(case)], LAB))) + geom_vline(xintercept = c(-0.3, 0.1), linetype = 3, colour = "grey60") + geom_point(aes(size = spread)) +
  geom_text(aes(label = LAB[as.character(case)]), vjust = -1.4, size = 2.2, family = FF, show.legend = FALSE) + scale_size(range = c(2.5, 5), name = "Spread") +
  scale_colour_manual(values = setNames(CASE, LAB), guide = "none") + scale_x_continuous(limits = c(-1, 0.4), breaks = c(-1, -0.5, 0)) + scale_y_continuous(limits = c(35, 66)) +
  annotate("text", x = c(-0.97, -0.27, 0.13), y = 36, label = c("regular", "irregular", "clustered"), hjust = 0, size = 2.2, family = FF, colour = "grey40") +
  labs(x = "Burstiness of load pulses", y = "TRIMP", title = "Similar internal load, different organisation") + TH + theme(legend.position = "right", legend.title = element_text(size = 7))
save_fig(pa / pb / (pc | pk7) + plot_layout(heights = c(1, 1.1, 1.15)) + plot_annotation(tag_levels = list(c("A", "B", "C", ""))), "Figure7_v19_load.png", 7.4, 8.2); message("Figure 7 written")

# ---------------- Figures 5 and 6: exercise tasks
TV <- read.csv("results/studyT_variations.csv"); TB <- read.csv("results/studyT_bouts.csv"); TW <- read.csv("results/studyT_concordance.csv")
FAM <- c(Jump = "Jumps", Lunges = "Lunges", PushUp = "Push-ups", Running = "Running", Squat = "Squats", Throws = "Throws")
TV$fam <- factor(FAM[TV$family], FAM); TV$var <- gsub("_", " ", TV$variation)
TL5 <- rbind(data.frame(TV[, c("fam", "var", "hr_rise")], site = paste("Main site:", TV$site_a), d = TV$desat_a, k = "Main site"),
             data.frame(TV[, c("fam", "var", "hr_rise")], site = paste("Second site:", TV$site_b), d = TV$desat_b, k = "Second site"))
sl <- aggregate(cbind(a = site_a, b = site_b) ~ fam, TV, function(x) x[1]); sl$lab <- sprintf("main site %s (●), second site %s (○)", sl$a, sl$b)
p5 <- ggplot(TV, aes(hr_rise)) + geom_segment(aes(xend = hr_rise, y = desat_a, yend = desat_b), colour = "grey80", linewidth = 0.4) +
  geom_point(aes(y = desat_b), shape = 21, fill = "white", colour = BLUE, size = 1.6) + geom_point(aes(y = desat_a), colour = MAG, size = 1.8) +
  ggrepel::geom_text_repel(aes(y = desat_a, label = var), size = 2.1, family = FF, colour = "grey15", min.segment.length = 0.2, seed = 2, box.padding = 0.25) +
  geom_text(data = sl, aes(x = -Inf, y = Inf, label = lab), hjust = -0.03, vjust = 1.3, size = 2, family = FF, colour = "grey35", inherit.aes = FALSE) +
  facet_wrap(~fam, ncol = 3) + scale_y_continuous(limits = c(0, 80)) +
  labs(x = "Heart-rate rise during the bout (bpm; median of the people)", y = "Desaturation (percentage points; median)", title = "Heart-rate rise and local desaturation in each variation of a family",
       subtitle = "Moving right, a larger heart-rate rise; moving up, a larger desaturation at that muscle site.\nThe grey line joins the two muscle sites of the same variation.") + TH
save_fig(p5, "Figure5_v18_tasks.png", 7.4, 5.4); message("Figure 5 written")
sq <- TB[TB$family == "Squat", ]; sq$var <- gsub("_", " ", sq$variation)
lv <- names(sort(tapply(sq$desat_soleus, sq$var, median, na.rm = TRUE)))
SQ <- rbind(data.frame(person = sq$person, var = sq$var, v = sq$desat_soleus, m = sprintf("Soleus, W = %.2f", TW$W[TW$family == "Squat" & TW$measure == "desat_soleus"])),
            data.frame(person = sq$person, var = sq$var, v = sq$desat_vastus, m = sprintf("Vastus lateralis, W = %.2f", TW$W[TW$family == "Squat" & TW$measure == "desat_vastus"])))
SQ$var <- factor(SQ$var, lv); SQm <- aggregate(v ~ var + m, SQ, median)
p6a <- ggplot(SQ, aes(var, v, group = person)) + geom_line(colour = "grey75", linewidth = 0.3, na.rm = TRUE) + geom_point(colour = "grey55", size = 0.8, na.rm = TRUE) +
  geom_point(data = SQm, aes(var, v), inherit.aes = FALSE, shape = 95, size = 7, colour = MAG) + facet_wrap(~m, ncol = 2) +
  labs(x = NULL, y = "Desaturation (pp)", title = "Squats: is the hardest variation the same for everyone?", subtitle = "One line per person; magenta, median; W, Kendall's W") +
  TH + theme(axis.text.x = element_text(angle = 30, hjust = 1))
th <- TB[TB$family == "Throws" & TB$variation %in% c("Chest_Throw", "One_Hand_Throw"), ]; th$var <- factor(gsub("_", " ", th$variation), c("Chest Throw", "One Hand Throw"))
p6b <- ggplot(th, aes(desat_left_triceps, desat_right_triceps)) + geom_abline(slope = 1, intercept = 0, linetype = 3, colour = "grey55") + geom_point(aes(colour = var), size = 1.6, na.rm = TRUE) +
  scale_colour_manual(values = c("Chest Throw" = BLUE, "One Hand Throw" = MAG), name = NULL) + coord_equal(xlim = c(0, 70), ylim = c(0, 70)) +
  labs(x = "Left triceps desaturation (pp)", y = "Right triceps desaturation (pp)", title = "Throws: left and right", subtitle = "Above the dotted line,\nmore desaturation on the right") + TH + theme(legend.position = "bottom")
le <- TB[TB$family == "Lunges" & TB$variation %in% c("Walking", "Lateral"), ]; le$var <- factor(le$variation, c("Walking", "Lateral"))
p6c <- ggplot(le, aes(desat_left_vastus, desat_right_vastus)) + geom_abline(slope = 1, intercept = 0, linetype = 3, colour = "grey55") + geom_point(aes(colour = var), size = 1.6, na.rm = TRUE) +
  scale_colour_manual(values = c("Walking" = BLUE, "Lateral" = MAG), name = NULL) + coord_equal(xlim = c(0, 90), ylim = c(0, 90)) +
  labs(x = "Left vastus desaturation (pp)", y = "Right vastus desaturation (pp)", title = "Lunges: left and right", subtitle = "Lateral lunges desaturated one thigh more, on either side") + TH + theme(legend.position = "bottom")
IT <- read.csv("results/studyT_course_example_traj.csv"); IP <- read.csv("results/studyT_course_example.csv"); IP <- IP[IP$valid, ]
IM <- do.call(rbind, lapply(c("a", "b"), function(k) { m <- aggregate(IT[[k]], list(t = IT$t), function(x) c(md = median(x, na.rm = TRUE), lo = quantile(x, 0.25, na.rm = TRUE), hi = quantile(x, 0.75, na.rm = TRUE)))
  data.frame(t = m$t, md = m$x[, 1], lo = m$x[, 2], hi = m$x[, 3], site = c(a = "Vastus lateralis", b = "Gastrocnemius")[[k]]) }))
p6d <- ggplot(IM, aes(t, -md, colour = site, fill = site)) + annotate("rect", xmin = c(20, 70), xmax = c(30, 80), ymin = -Inf, ymax = Inf, fill = MAG, alpha = 0.08) +
  geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) + geom_ribbon(aes(ymin = -hi, ymax = -lo), alpha = 0.15, colour = NA) + geom_line(linewidth = 0.7) + scale_colour_manual(values = c("Vastus lateralis" = MAG, "Gastrocnemius" = BLUE), name = NULL) +
  scale_fill_manual(values = c("Vastus lateralis" = MAG, "Gastrocnemius" = BLUE), name = NULL) +
  annotate("text", x = c(25, 75), y = Inf, label = c("early", "late"), vjust = 1.4, size = 2.2, family = FF, colour = "grey30") +
  labs(x = "Time from the start of the bout (s)", y = "SmO₂ change from the first 5 s (pp)", title = "Treadmill running: when does the difference appear?",
       subtitle = sprintf("Median and IQR of %d people with valid data at all four sites.\nWithin people, vastus minus gastrocnemius rose late in %d of %d\n(median change %+.1f pp)", nrow(IP), sum(IP$change > 0), nrow(IP), median(IP$change))) + TH + theme(legend.position = "bottom")
KC <- read.csv("results/studyT_course.csv"); KC$fam <- factor(FAM[KC$family], FAM)
FC <- setNames(c(MAG, BLUE, "#b45309", "#15803d", "#6b21a8", "#525252"), FAM)
p6e <- ggplot(KC, aes(diff_early, diff_late, colour = fam)) + geom_abline(slope = 1, intercept = 0, linetype = 3, colour = "grey55") + geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(size = 1.8) + scale_colour_manual(values = FC, name = NULL) + coord_equal(xlim = c(-40, 60), ylim = c(-40, 60)) +
  labs(x = "Desaturation difference at 20–29 s (pp)", y = "Desaturation difference, late window (pp)", title = "All 35 variations", subtitle = "Desaturation of the first minus the second muscle,\nmedian of the people; on the dotted line it did not change") + TH + theme(legend.position = "right", legend.key.size = unit(0.3, "cm"))
save_fig(((p6a | p6b) + plot_layout(widths = c(2, 1))) / (p6d | p6e) + plot_layout(heights = c(1, 1.05)) + plot_annotation(tag_levels = "A"), "Figure6_v18_tasks.png", 7.4, 7.6)
message("Figure 6 written")
# Figure S7: left and right in walking and lateral lunges (moved from Figure 6 in v18)
save_fig(p6c + labs(title = NULL), "FigureS4_v19_lunges.png", 3.8, 3.9); message("Figure S4 (lunges) written")
