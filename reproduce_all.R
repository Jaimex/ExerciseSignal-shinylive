# Reproduces the analyses, figures and numbers of the manuscript (ExerciseSignal 1.0.0), in order, and stops at the
# first failing step. The recordings are in inst/extdata/project (incremental tests, task bouts, exercise sessions). Run from the root
# of the source folder: Rscript reproduce_all.R. The analysis scripts source the functions in R/; the tests load the package with
# pkgload::load_all(). Analyses of earlier development versions are kept in archive/ and are not run.
Sys.setenv(LANG = "C.UTF-8")
run <- function(args, label, log = NULL) {
  message(format(Sys.time(), "%H:%M:%S"), "  ", label)
  st <- if (is.null(log)) system2("Rscript", args) else system2("Rscript", args, stdout = log, stderr = log)
  if (!identical(as.integer(st), 0L)) stop("step failed: ", label); invisible(TRUE)
}
if (!all(dir.exists(c("inst/extdata/project/hu2", "inst/extdata/project/sessions", "inst/extdata/project/tasks")))) stop("inst/extdata/project/hu2, inst/extdata/project/sessions and inst/extdata/project/tasks are needed")
run("analysis/study_hu2.R", "Study R (laboratory incremental tests)", "results/studyR_log.txt")
run("analysis/study_hu2_tol.R", "Study R, tolerance")
run("analysis/study_sessions.R", "Study S (three exercise sessions)", "results/studyS_log.txt")
run("analysis/study_sessions_sensitivity.R", "Study S, sensitivity of TRIMP and of the load pulses")
run("analysis/study_autoperiods.R", "Study S, periods found from heart rate")
run("analysis/study_tasks.R", "Study T (461 task bouts)", "results/studyT_log.txt")
run(c("-e", shQuote("pkgload::load_all('.', quiet = TRUE); r <- as.data.frame(testthat::test_dir('tests/testthat', reporter = 'summary', stop_on_failure = FALSE, load_package = 'none')); cat(sprintf('\\nPASS %d FAIL %d\\n', sum(r$nb) - sum(r$failed), sum(r$failed))); if (sum(r$failed)) quit(status = 1)")),
    "unit tests", "results/unit_test_log.txt")
run("tests/interface/test_app.R", "headless app test", "results/app_test_log.txt")
run("analysis/extract_numbers_v80.R", "numbers")
run("analysis/make_figures_v18.R", "Figures 1-8, S7, S8 and S9")
writeLines(capture.output(sessionInfo()), "results/sessionInfo.txt")
message("done. Figures S1-S6: start the app with Rscript -e 'shiny::runApp(\".\", port = 8765)' in a UTF-8 locale and run python3 tools/capture_v18.py figures.\nGuide: after editing GUIDE.md, run pandoc GUIDE.md -t html5 --wrap=none -o inst/app/www/guide.html")
