# Study T (ExerciseSignal 1.0.0): exercise tasks. 461 bouts of six exercise families (six variations each) from
# inst/extdata/project/tasks; readings of each bout (R/es_task.R), medians by variation, and agreement between people in how they
# rank the variations of a family (Kendall's W). Writes results/studyT_*.csv. Run from the repository root.
source("R/es_paths.R"); source("R/es_load.R"); source("R/es_task.R")
fs <- task_files()
G <- task_trim(lapply(fs, function(f) task_grid(task_read(f)))); R <- lapply(G, task_readings); T <- task_table(R)
T <- cbind(T, task_trimp(G, T, "men"))                                   # TRIMP of each bout, HR reserve from each person's bouts
T$flag <- is.finite(T$max_jump) & T$max_jump >= ES_TASK_RULES$jump_pp     # a site changed by >= 20 pp in one second
cat(sprintf("%d of %d bouts with a flagged site\n", sum(T$flag), nrow(T)))
cat(sprintf("%d bouts cut to the median length of their family\n", sum(vapply(G, function(g) !is.null(attr(g, "trimmed_from")), TRUE))))
write.csv(T, "results/studyT_bouts.csv", row.names = FALSE)
# main site of each family: the pair named first in the files (vastus for lower-limb families, triceps for upper-limb ones)
site_main <- c(Jump = "vastus", Lunges = "vastus", Running = "vastus", Squat = "vastus", PushUp = "triceps", Throws = "triceps")
site_second <- c(Jump = "gastro", Lunges = "gastro", Running = "gastro", Squat = "soleus", PushUp = "delt", Throws = "delt")
md <- function(x) if (any(is.finite(x))) stats::median(x, na.rm = TRUE) else NA_real_
V <- do.call(rbind, lapply(split(T, paste(T$family, T$variation)), function(d) { fa <- d$family[1]; a <- paste0("desat_", site_main[[fa]]); b <- paste0("desat_", site_second[[fa]])
  data.frame(family = fa, variation = d$variation[1], n = nrow(d), dur = md(d$dur_s), hr_start = md(d$hr_start), hr_peak = md(d$hr_peak), hr_rise = md(d$hr_rise), hr_t50 = md(d$hr_t50),
             hr_end = md(d$hr_end_change), site_a = site_main[[fa]], desat_a = md(d[[a]]), site_b = site_second[[fa]], desat_b = md(d[[b]]), spread = md(d$local_spread),
             asym_a = md(d[[paste0("asym_", site_main[[fa]])]]), asym_b = md(d[[paste0("asym_", site_second[[fa]])]]),
             absasym_a = md(abs(d[[paste0("asym_", site_main[[fa]])]])), n_right_a = sum(d[[paste0("asym_", site_main[[fa]])]] >= 0.2, na.rm = TRUE),
             n_left_a = sum(d[[paste0("asym_", site_main[[fa]])]] <= -0.2, na.rm = TRUE), n_asym_a = sum(is.finite(d[[paste0("asym_", site_main[[fa]])]])),
             n_still = sum(d$hr_end_change >= 3, na.rm = TRUE), n_end = sum(is.finite(d$hr_end_change)),
             trimp = md(d$trimp), timing = md(d$timing_spread), coord = md(d$coord_pr), n_flag = sum(d$flag),
             thalf_hr = md(d$hr_t50), thalf_a = md(rowMeans(d[, paste0("thalf_", c("left_", "right_"), site_main[[fa]])], na.rm = TRUE)),
             thalf_b = md(rowMeans(d[, paste0("thalf_", c("left_", "right_"), site_second[[fa]])], na.rm = TRUE))) }))
write.csv(V, "results/studyT_variations.csv", row.names = FALSE)
W <- do.call(rbind, lapply(unique(T$family), function(fa) { d <- T[T$family == fa, ]
  do.call(rbind, lapply(c("hr_rise", paste0("desat_", site_main[[fa]]), paste0("desat_", site_second[[fa]])), function(v) { k <- task_concordance(d, v)
    data.frame(family = fa, measure = v, W = k$W, n_people = k$n, top = names(k$top)[which.max(k$top)], top_n = max(k$top), n_rank = sum(k$top)) })) }))
write.csv(W, "results/studyT_concordance.csv", row.names = FALSE)
cat(sprintf("Tasks: %d bouts, %d people, %d families, %d variations\n", nrow(T), length(unique(T$person)), length(unique(T$family)), nrow(V)))
print(V[, c("family", "variation", "n", "hr_rise", "desat_a", "desat_b", "spread", "asym_a", "n_still", "n_end")], digits = 2, row.names = FALSE)
print(W, digits = 2, row.names = FALSE)

# When does the difference between the two muscles appear? Early (20-29 s) against late window (10 s ending 10 s before the
# rounded median duration), every variation; window-shift sensitivity for treadmill running (the example of the paper).
K <- do.call(rbind, lapply(split(seq_along(G), paste(T$family, T$variation)), function(i) { k <- task_site_course(G[i]); if (is.null(k)) return(NULL)
  data.frame(family = T$family[i[1]], variation = T$variation[i[1]], site_a = k$site_a, site_b = k$site_b, late = paste(k$late, collapse = "-"), n = k$n, n_valid = k$n_valid,
             diff_early = k$med_early, diff_late = k$med_late, change = k$med_change, n_up = k$n_up) }))
write.csv(K, "results/studyT_course.csv", row.names = FALSE)
il <- which(T$family == "Running" & T$variation == "Treadmill"); k0 <- task_site_course(G[il])
write.csv(k0$per, "results/studyT_course_example.csv", row.names = FALSE); write.csv(k0$traj, "results/studyT_course_example_traj.csv", row.names = FALSE)
SW <- do.call(rbind, lapply(list(c(10, 19), c(20, 29), c(30, 39)), function(e) do.call(rbind, lapply(list(c(60, 69), c(70, 79), c(80, 89)), function(l) { k <- task_site_course(G[il], early = e, late = l)
  data.frame(early = paste(e, collapse = "-"), late = paste(l, collapse = "-"), n_valid = k$n_valid, diff_early = k$med_early, diff_late = k$med_late, change = k$med_change, n_up = k$n_up) }))))
write.csv(SW, "results/studyT_course_windows.csv", row.names = FALSE)
print(K, digits = 2, row.names = FALSE); print(SW, digits = 3, row.names = FALSE)

# Sensitivity: the main task results without the bouts in which a site changed by 20 pp or more in one second
Tc <- T[!T$flag, ]; Gc <- G[!T$flag]
ks <- task_concordance(Tc[Tc$family == "Squat", ], "desat_soleus")
Kc <- do.call(rbind, lapply(split(seq_along(Gc), paste(Tc$family, Tc$variation)), function(i) { k <- task_site_course(Gc[i]); if (is.null(k)) return(NULL)
  data.frame(change = k$med_change, early = k$med_early) }))
SF <- data.frame(n_flag = sum(T$flag), n = nrow(T), squat_soleus_W = ks$W, squat_soleus_top = names(ks$top)[which.max(ks$top)], squat_soleus_topn = max(ks$top), squat_soleus_nr = sum(ks$top),
                 course_n = nrow(Kc), course_small = sum(abs(Kc$change) < 10), course_abs_med = median(abs(Kc$change)),
                 still = sum(Tc$hr_end_change >= 3, na.rm = TRUE), still_n = sum(is.finite(Tc$hr_end_change)))
write.csv(SF, "results/studyT_sens_flag.csv", row.names = FALSE); print(SF)
