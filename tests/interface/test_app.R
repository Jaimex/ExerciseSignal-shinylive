# Headless Shiny test for ExerciseSignal 1.0.0: renders every server output for every test, every task family (all
# measures, with and without the systems readings) and every session (inst/extdata/project/sessions, when present), with and without the complexity layer; comparisons of two and of three or
# more tests and sessions; uploads of a test (power) and of a session with and without phases; fails on any real error.
# Run from the source folder: Rscript tests/interface/test_app.R
suppressPackageStartupMessages({ library(shiny); pkgload::load_all(".", quiet = TRUE) })
src  <- readLines("inst/app/app.R", warn = FALSE)
outs <- unique(sub("^\\s*output\\$([A-Za-z0-9_]+).*", "\\1", grep("^\\s*output\\$[A-Za-z0-9_]+\\s*<-", src, value = TRUE)))
outs <- setdiff(outs, c("template", "xlsx"))
app <- run_app(); res <- list(); t0 <- Sys.time()
testServer(app, {
  render_all <- function(tag) for (o in outs) res[[paste(tag, o)]] <<- tryCatch({ output[[o]]; "ok" }, error = function(e)
      if (inherits(e, "shiny.silent.error")) "waits for input" else paste("ERROR:", conditionMessage(e)))
  for (k in c("Tests", "Tasks", "Sessions")) for (src in c("db", "csv")) { session$setInputs(kind = k, source = src); render_all(paste("start", k, src)) }
  tn <- names(store$tdata); sn <- names(store$sdata)
  for (i in seq_along(tn)) { session$setInputs(kind = "Tests", pick = tn[i], test = tn[i], systems_t = TRUE, cmp_tests = unique(c(tn[1], tn[i]))); render_all(tn[i]) }
  for (s in sn) { session$setInputs(kind = "Sessions", pick = s, ses = s, systems_s = TRUE, cmp_ses = sn); render_all(s) }
  if (length(tn)) { session$setInputs(systems_t = FALSE, cmp_tests = head(tn, 5)); render_all("tests conventional, five compared") }
  if (length(sn)) { session$setInputs(systems_s = FALSE, cmp_ses = head(sn, 2)); render_all("sessions conventional, two compared") }
  session$setInputs(ord_a = "A", ord_b = "E", ord_i = 30, ord_show = TRUE); render_all("order demo")
  stopifnot(!grepl("FD", as.character(output$ord_table$html)))
  # tasks: every family, two variations and two people, every measure; sex weighting for TRIMP
  for (fa in sort(unique(store$kT$family))) { T <- store$kT[store$kT$family == fa, ]; v <- sort(unique(T$variation)); p <- sort(unique(T$person))
    for (m in task_measures(T)) { session$setInputs(kind = "Tasks", pick = fa, tfam = fa, tvar = v[1], tper = p[1], systems_k = TRUE, tmeas = m); render_all(paste("task", fa, m)) }
    session$setInputs(tvar = v[length(v)], tper = p[length(p)], systems_k = FALSE, tmeas = task_measures(T, FALSE)[1]); render_all(paste("task", fa, "last, conventional"))
    stopifnot(!grepl("Spread of peak", as.character(output$task_rows$html))) }
  session$setInputs(sex_t = "women", sex_s = "women"); render_all("women")
  # uploads: a test with power; a session with phases; a session without phases or SmO2
  d <- sim_session(list(drift_g = 0.1, hr_H = 0.8), 77); f1 <- file.path(tempdir(), "t1.csv"); write.csv(d, f1, row.names = FALSE, na = "")
  session$setInputs(kind = "Tests", source = "csv", up_name = "Up", systems_t = TRUE, csv = data.frame(name = "t1.csv", datapath = f1, stringsAsFactors = FALSE), analyse = 1)
  stopifnot(any(grepl("^Up", names(store$tdata)))); session$setInputs(test = grep("^Up", names(store$tdata), value = TRUE)[1], cmp_tests = grep("^Up", names(store$tdata), value = TRUE)[c(1, 1)]); render_all("upload test")
  t <- 1:900; ph <- c(rep("pre_baseline", 300), rep(c(rep("squat", 30), rep("rest", 90)), 3), rep("recovery", 240)); set.seed(3)
  s1 <- data.frame(time_s = t, phase = ph, hr_bpm = round(70 + 50 * (ph == "squat") + rnorm(900, 0, 2)), smo2_a_pct = 60 - 20 * (ph == "squat") + rnorm(900)); s1$rr_ms <- 60000 / s1$hr_bpm
  s2 <- s1[, c("time_s", "hr_bpm")]; f2 <- file.path(tempdir(), "s1.csv"); f3 <- file.path(tempdir(), "s2.csv"); write.csv(s1, f2, row.names = FALSE); write.csv(s2, f3, row.names = FALSE)
  session$setInputs(kind = "Sessions", up_name = "UpS", systems_s = TRUE, csv = data.frame(name = c("s1.csv", "s2.csv"), datapath = c(f2, f3), stringsAsFactors = FALSE), analyse = 2)
  us <- grep("^UpS", names(store$sdata), value = TRUE); stopifnot(length(us) == 2)
  for (s in us) { session$setInputs(ses = s, cmp_ses = us); render_all(paste("upload", s)) }
  # upload of a task file
  ft <- file.path(tempdir(), "upload_0.csv"); file.copy(task_files()[1], ft, overwrite = TRUE); n0 <- length(store$kR)
  session$setInputs(tcsv = data.frame(name = "Jump_PX_Test.csv", datapath = ft, stringsAsFactors = FALSE)); stopifnot(length(store$kR) == n0 + 1)
  session$setInputs(tfam = "Jump", tvar = "Test", tper = "PX"); render_all("upload task")
})
st <- unlist(res); err <- st[startsWith(st, "ERROR")]
cat(sprintf("ExerciseSignal headless test: %d outputs (%d ids x %d states), errors = %d, waiting for input = %d, %.0f s\n",
            length(st), length(outs), length(st) / length(outs), length(err), sum(st == "waits for input"),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
if (length(err)) print(head(err, 20)); w <- names(st)[st == "waits for input"]; if (length(w)) print(table(sub("^.* ", "", w)))
stopifnot(length(err) == 0); cat("APP TEST PASSED\n")
