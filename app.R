# Launcher for running ExerciseSignal from its source folder without installing it, and for deployment to a Shiny
# server (shiny::runApp(".") or Posit Connect). Installed users start the platform with ExerciseSignal::run_app().
pkgload::load_all(".", export_all = FALSE, helpers = FALSE, attach_testthat = FALSE, quiet = TRUE)
ExerciseSignal::run_app()
