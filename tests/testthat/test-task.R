# Tasks (1.0.0): reading a bout file, readings of one bout, concordance between people; TRIMP weighting for women
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().
mk_task <- function(dir, desat = c(30, 30, 30, 30), name = "Jump_P99_Test.csv") {
  t <- seq(0, 90, by = 0.3); hr <- 100 + 50 * (1 - exp(-t / 20)); f <- function(d) 70 - d * pmin(t / 30, 1)
  tm <- sprintf("10:%02d:%02d %03d", 50 + (t %/% 60), floor(t %% 60), round(1000 * (t %% 1)) %% 1000)
  q <- function(x) paste0('"', sub(".", ",", sprintf("%.2f", x), fixed = TRUE), '"')
  L <- c("TIME,HeartRate(bpm),Left Vastus SmO2(%) 1,Right Vastus SmO2(%) 2,Left Gastro SmO2(%) 3,Right Gastro SmO2(%) 4",
         paste(tm, q(hr), q(f(desat[1])), q(f(desat[2])), q(f(desat[3])), q(f(desat[4])), sep = ","))
  p <- file.path(dir, name); writeLines(L, p); p }
test_that("a task file with decimal commas is read and placed on a 1 s grid", {
  g <- task_grid(task_read(mk_task(tempdir()))); expect_equal(attr(g, "family"), "Jump"); expect_equal(attr(g, "person"), "P99"); expect_equal(attr(g, "variation"), "Test")
  expect_equal(nrow(g), 91); expect_equal(attr(g, "muscles"), c("Left Vastus", "Right Vastus", "Left Gastro", "Right Gastro")); expect_true(all(is.finite(g$hr)))
})
test_that("bout readings recover the simulated rise, desaturation, spread and asymmetry", {
  r <- task_readings(task_grid(task_read(mk_task(tempdir())))); expect_equal(r$hr_rise, 50 * (1 - exp(-87 / 20)) - 50 * (1 - exp(-2 / 20)), tolerance = 2)
  expect_equal(r$hr_t50, 15, tolerance = 3); expect_equal(r$site$desat, rep(30, 4), tolerance = 1.5); expect_equal(r$spread, 1, tolerance = 0.01)
  expect_true(all(abs(r$asym) < 0.05)); expect_true(abs(r$site$end_change[1]) < 1)
  r2 <- task_readings(task_grid(task_read(mk_task(tempdir(), c(10, 40, 2, 2), "Jump_P98_Test.csv"))))
  expect_gt(r2$asym[["Vastus"]], 1); expect_true(is.na(r2$asym[["Gastro"]])); expect_lt(r2$spread, 0.75)
})
test_that("Kendall's W is 1 when everyone ranks variations alike and near 0 when ranks are opposed", {
  M <- matrix(c(1:4, 1:4, 1:4), nrow = 3, byrow = TRUE); expect_equal(kendall_w(M)$W, 1)
  M2 <- rbind(1:4, 4:1, c(1, 4, 2, 3), c(4, 1, 3, 2)); expect_lt(kendall_w(M2)$W, 0.2); expect_true(is.na(kendall_w(M[1:2, ])$W))
})
test_that("TRIMP uses the weighting for women when asked", {
  hr <- rep(150, 600); m <- trimp_banister(hr, 60, 190)$total; w <- trimp_banister(hr, 60, 190, sex = "women")$total
  x <- 90 / 130; expect_equal(m, 10 * x * 0.64 * exp(1.92 * x)); expect_equal(w, 10 * x * 0.86 * exp(1.67 * x))
})
test_that("the early and late difference between muscles follows a simulated build-up", {
  mk2 <- function(i) { t <- seq(0, 120, by = 0.5); a <- 70 - 40 * t / 120; b <- 70 - 5 * pmin(t / 20, 1)
    tm <- sprintf("10:%02d:%02d %03d", 50 + (t %/% 60), floor(t %% 60), round(1000 * (t %% 1)) %% 1000); q <- function(x) paste0('"', sub(".", ",", sprintf("%.2f", x), fixed = TRUE), '"')
    L <- c("TIME,HeartRate(bpm),Left Vastus SmO2(%),Right Vastus SmO2(%),Left Gastro SmO2(%),Right Gastro SmO2(%)", paste(tm, q(100 + 0 * t), q(a), q(a), q(b), q(b), sep = ","))
    p <- file.path(tempdir(), sprintf("Lunges_Q%02d_Iso.csv", i)); writeLines(L, p); task_grid(task_read(p)) }
  G <- lapply(1:4, mk2); k <- task_site_course(G)
  expect_equal(k$late, c(100, 109)); expect_equal(k$n_valid, 4); expect_equal(k$med_early, 40 * 24.5 / 120 - 5, tolerance = 0.5)
  expect_equal(k$med_late, 40 * 104.5 / 120 - 5, tolerance = 0.5); expect_equal(k$n_up, 4)
  G[[1]][["Left Vastus"]][100:110] <- NA; expect_equal(task_site_course(G)$n_valid, 3)
  # a file that ends in the middle of the late window covers only part of the seconds the window should hold
  H <- lapply(1:4, mk2); a2 <- attributes(H[[2]]); H[[2]] <- H[[2]][H[[2]]$t <= 104, ]; for (nm in setdiff(names(a2), c("names", "row.names", "class"))) attr(H[[2]], nm) <- a2[[nm]]
  k2 <- task_site_course(H); expect_equal(k2$late, c(100, 109)); expect_equal(k2$n_valid, 3); expect_false(k2$per$valid[2])
})
test_that("systems view of a bout: coordination, timing, sensor check and TRIMP from each person's own bouts", {
  # four sites on the same course: one dominant temporal pattern (participation ratio 1)
  r <- task_readings(task_grid(task_read(mk_task(tempdir()))))
  expect_equal(r$coord_pr, 1, tolerance = 0.01); expect_equal(r$n_part, 4L)
  # half-response times: the sites reach half of a linear 30 s fall at 15-17 s (5 s smoothing); HR reaches half of its rise near 15 s
  expect_true(all(abs(r$t_half[-1] - 15) <= 3)); expect_equal(r$timing_spread, diff(range(r$t_half)))
  # two pairs that stop varying together after 30 s: more than one temporal pattern
  g <- task_grid(task_read(mk_task(tempdir(), name = "Jump_P97_Test.csv"))); tt <- g$t
  g[["Left Gastro"]] <- g[["Right Gastro"]] <- 70 - 30 * pmax(0, (tt - 45) / 45) + sin(tt / 3)
  r2 <- task_readings(g); expect_gt(r2$coord_pr, 1.5); expect_gt(r2$timing_spread, 15)
  # a site that loses contact for two seconds is flagged
  g3 <- task_grid(task_read(mk_task(tempdir(), name = "Jump_P96_Test.csv"))); g3[["Left Vastus"]][50:51] <- 100
  expect_gte(task_readings(g3)$site$max_jump[1], ES_TASK_RULES$jump_pp); expect_lt(r$site$max_jump[1], ES_TASK_RULES$jump_pp)
  # TRIMP: HR reserve from the lowest start to the highest peak of the person's bouts
  G <- list(task_grid(task_read(mk_task(tempdir()))), g); T <- task_table(lapply(G, task_readings)); T$person <- "PX"
  k <- task_trimp(G, T); expect_equal(k$hrr_rest, rep(min(T$hr_start), 2)); expect_equal(k$hrr_max, rep(max(T$hr_peak), 2))
  expect_true(all(k$trimp > 0)); expect_gt(task_trimp(G, T, "women")$trimp[1], 0)
  expect_true(all(c("trimp", "coord_pr", "timing_spread", "hr_end_change") %in% task_measures(cbind(T, k))))
  expect_false(any(c("coord_pr", "timing_spread") %in% task_measures(cbind(T, k), systems = FALSE)))
})
test_that("organisation of the load: evenness 1 for a constant HR, burstiness -1 for regular pulses", {
  t <- 0:1799; hr <- 120 + 40 * ((t %% 180) < 60)
  L <- load_organisation(hr, t, 60, 190); expect_lt(L$burstiness, -0.9); expect_gt(L$spread, 0.95)
  L2 <- load_organisation(rep(140, 1800), t, 60, 190); expect_equal(L2$evenness, 1, tolerance = 1e-6)
})

test_that("the TRIMP weighting follows the recorded sex of sessions and the warm-up power of tests", {
  expect_equal(session_sex("S1_resistance.csv"), "women"); expect_equal(session_sex("S2_concurrent.csv"), "men"); expect_equal(session_sex("S3_concurrent.csv"), "women")
  expect_equal(session_sex("unknown.csv"), "men")
  mk <- function(w) data.frame(time_s = 0:599, power_w = c(rep(0, 180), rep(w, 180), seq(w, w + 200, length.out = 240)), phase = c(rep("rest", 180), rep("warm-up", 180), rep("ramp", 240)))
  expect_equal(test_sex(mk(50)), "women"); expect_equal(test_sex(mk(75)), "men")
  d <- mk(50); d$phase <- NULL; expect_equal(test_sex(d), "women")
})

test_that("the coordination comment describes dominant temporal patterns, not shared courses", {
  expect_match(comment_coord(1.2, 4), "one dominant temporal pattern"); expect_match(comment_coord(2, 4), "about two temporal patterns")
  expect_match(comment_coord(3, 4), "largely independently"); expect_match(comment_coord(NA, 0), "not computed")
})
