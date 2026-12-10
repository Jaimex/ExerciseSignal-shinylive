#' Start the ExerciseSignal platform
#'
#' Opens the Shiny interface (Learn, Data, Tests, Tasks, Sessions, Tutorial) with the project database that ships
#' with the package (18 incremental cycling tests, 461 task bouts, 3 exercise sessions).
#'
#' @param data_dir Folder of the project database. By default the copy installed with the package.
#' @param ... Options passed to [shiny::shinyAppDir()], for example `list(port = 8765, launch.browser = FALSE)`
#'   through `options`.
#' @return A Shiny app object; it starts when printed at the console or when returned to [shiny::runApp()].
#' @examples
#' if (interactive()) run_app()
#' @export
run_app <- function(data_dir = NULL, ...) {
  if (!is.null(data_dir)) options(exercisesignal.data = normalizePath(data_dir)) else
    if (is.null(getOption("exercisesignal.data"))) options(exercisesignal.data = es_data_dir())
  d <- es_pkg_file("app")
  if (!nzchar(d)) stop("The app folder (inst/app) was not found. Install the package or call pkgload::load_all() from its source folder.")
  shiny::shinyAppDir(d, ...)
}
