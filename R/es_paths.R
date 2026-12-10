# Where the platform finds its files, whether it runs from the installed package, from pkgload::load_all() or from the
# analysis scripts, which source the files in R/ from the root of the source folder.
#   es_data_dir():  the project database (inst/extdata/project): incremental tests, task bouts, exercise sessions.
#   es_cache_file(): cached analyses. Read first from the user's cache folder, then from the copy shipped with the
#                   package; new caches are written only to the user's cache folder.

es_pkg_file <- function(...) {
  p <- system.file(..., package = "ExerciseSignal")
  if (nzchar(p)) p else { q <- file.path("inst", ...); if (file.exists(q)) normalizePath(q) else "" }
}

es_data_dir <- function(...) {
  d <- getOption("exercisesignal.data")
  if (is.null(d) || !nzchar(d)) d <- es_pkg_file("extdata", "project")
  if (length(list(...))) file.path(d, ...) else d
}

es_cache_file <- function(name, write = FALSE) {
  user <- tryCatch(tools::R_user_dir("ExerciseSignal", which = "cache"), error = function(e) file.path(tempdir(), "ExerciseSignal"))
  fu <- file.path(user, name)
  if (write) { dir.create(user, recursive = TRUE, showWarnings = FALSE); return(fu) }
  if (file.exists(fu)) return(fu)
  fs <- es_pkg_file("extdata", "cache", name)
  if (nzchar(fs)) fs else fu
}
