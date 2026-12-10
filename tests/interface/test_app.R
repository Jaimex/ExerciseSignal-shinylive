# Headless Shiny test for ExerciseSignal 1.0.0 (demonstration with the project database): renders every server output for
# every test, every task family (every measure, with and without the systems view), every session with and without the
# systems view, comparisons of tests and sessions, the order demonstration and every worked case of the Tutorial; fails on
# any real error.
# Run from the source folder: Rscript tests/interface/test_app.R
suppressPackageStartupMessages({ library(shiny); pkgload::load_all(".", quiet = TRUE) })
src  <- readLines("inst/app/app.R", warn = FALSE)
outs <- unique(sub("^\\s*output\\$([A-Za-z0-9_]+).*", "\\1", grep("^\\s*output\\$[A-Za-z0-9_]+\\s*<-", src, value = TRUE)))
app <- run_app(); res <- list(); t0 <- Sys.time()
testServer(app, {
  render_all <- function(tag) for (o in outs) res[[paste(tag, o)]] <<- tryCatch({ output[[o]]; "ok" }, error = function(e)
      if (inherits(e, "shiny.silent.error")) "waits for input" else paste("ERROR:", conditionMessage(e)))
  render_all("start")
  tn <- names(store$tdata); sn <- names(store$sdata)
  for (i in seq_along(tn)) { session$setInputs(test = tn[i], systems_t = TRUE, cmp_tests = unique(c(tn[1], tn[i]))); render_all(tn[i]) }
  for (s in sn) { session$setInputs(ses = s, systems_s = TRUE, cmp_ses = sn); render_all(s)
    stopifnot(grepl("burstiness", as.character(output$org_values$html))) }
  if (length(tn)) { session$setInputs(systems_t = FALSE, cmp_tests = head(tn, 5)); render_all("tests conventional, five compared") }
  if (length(sn)) { session$setInputs(systems_s = FALSE, cmp_ses = head(sn, 2)); render_all("sessions conventional, two compared") }
  session$setInputs(ord_a = "A", ord_b = "E", ord_i = 30, ord_show = TRUE); render_all("order demo")
  # tasks: every family, first and last variation and person, every measure, with and without the systems view
  for (fa in sort(unique(store$kT$family))) { T <- store$kT[store$kT$family == fa, ]; v <- sort(unique(T$variation)); p <- sort(unique(T$person))
    session$setInputs(tfam = fa, tvar = v[1], tper = p[1], systems_k = TRUE)
    for (m in task_measures(KT()[KT()$family == fa, ])) { session$setInputs(tmeas = m); render_all(paste("task", fa, m)) }
    stopifnot(grepl("Coordination", as.character(output$task_rows$html)), grepl("TRIMP", as.character(output$task_rows$html)))
    session$setInputs(tvar = v[length(v)], tper = p[length(p)], systems_k = FALSE, tmeas = "hr_rise"); render_all(paste("task", fa, "last, conventional"))
    stopifnot(!grepl("Coordination", as.character(output$task_rows$html))) }
  session$setInputs(sex_t = "women", sex_s = "women", sex_k = "women"); render_all("women")
  # worked cases of the Tutorial
  for (b in c("case_test", "case_squat", "case_run", "case_course", "case_trimp", "case_sets")) { do.call(session$setInputs, setNames(list(1), b)); render_all(b) }
})
st <- unlist(res); err <- st[startsWith(st, "ERROR")]
cat(sprintf("ExerciseSignal headless test: %d outputs (%d ids x %d states), errors = %d, waiting for input = %d, %.0f s\n",
            length(st), length(outs), length(st) / length(outs), length(err), sum(st == "waits for input"),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
if (length(err)) print(head(err, 20)); w <- names(st)[st == "waits for input"]; if (length(w)) print(table(sub("^.* ", "", w)))
stopifnot(length(err) == 0); cat("APP TEST PASSED\n")
