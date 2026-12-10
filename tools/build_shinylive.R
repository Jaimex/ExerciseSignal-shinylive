# Builds the browser version of ExerciseSignal with Shinylive (R compiled to WebAssembly by webR): the platform runs
# in the visitor's browser, with no R installation and no server, and can be hosted as a static site (GitHub Pages).
#
#   Rscript tools/build_shinylive.R               assemble shinylive_app/ and export the site to _site/
#   Rscript tools/build_shinylive.R --bundle-only assemble shinylive_app/ only (it also runs in ordinary R with
#                                                 shiny::runApp("shinylive_app"), which checks the bundle)
#
# The bundle holds the interface (inst/app), the functions (R/, sourced by app.R because there is no installed package
# in the browser), the project database and the cached analyses, in the same relative layout as the source folder.
# The packages the interface uses (shiny, bslib, plotly, DT) are fetched from the webR
# repository by shinylive::export(). Run from the root of the source folder; GitHub Actions runs it on every push
# (.github/workflows/shinylive.yaml).
args <- commandArgs(trailingOnly = TRUE)
app <- "shinylive_app"; site <- "_site"
unlink(app, recursive = TRUE); dir.create(app)
cp_dir <- function(from, to) { dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE); file.copy(from, dirname(to), recursive = TRUE); if (basename(from) != basename(to)) file.rename(file.path(dirname(to), basename(from)), to) }
src <- readLines("inst/app/app.R", encoding = "UTF-8")
# In the browser the functions always come from the copied R/ folder; dropping library(ExerciseSignal) keeps
# shinylive::export() from looking for a package that is not in the webR repository.
k <- grep("else library(ExerciseSignal)", src, fixed = TRUE); stopifnot(length(k) == 1)
src[k] <- sub("else library(ExerciseSignal)", "else stop(\"The functions of ExerciseSignal (folder R/) are missing from the bundle.\")", src[k], fixed = TRUE)
writeLines(src, file.path(app, "app.R"), useBytes = TRUE)
invisible(cp_dir("inst/app/www", file.path(app, "www")))
dir.create(file.path(app, "R")); invisible(file.copy(list.files("R", pattern = "[.]R$", full.names = TRUE), file.path(app, "R")))
invisible(cp_dir("inst/extdata/project", file.path(app, "inst", "extdata", "project")))
invisible(cp_dir("inst/extdata/cache", file.path(app, "inst", "extdata", "cache")))
n <- length(list.files(app, recursive = TRUE)); mb <- sum(file.size(list.files(app, recursive = TRUE, full.names = TRUE))) / 2^20
message(sprintf("bundle %s/: %d files, %.1f MB", app, n, mb))
if ("--bundle-only" %in% args) quit(save = "no")
if (!requireNamespace("shinylive", quietly = TRUE)) stop("Install the shinylive package: install.packages(\"shinylive\")")
unlink(site, recursive = TRUE)
shinylive::export(app, site, template_params = list(title = "ExerciseSignal 1.0.0"))
invisible(file.create(file.path(site, ".nojekyll")))
# Bookmark and tab icons of the site: the app runs inside the Shinylive page, so the icons are copied to the root of the
# site and linked from its index.html (browsers take the icon of a bookmark from the top-level page)
ic <- c("favicon.ico", "favicon-16.png", "favicon-32.png", "apple-touch-icon.png", "icon-192.png", "icon-512.png", "site.webmanifest")
invisible(file.copy(file.path("inst/app/www", ic), site, overwrite = TRUE))
idx <- file.path(site, "index.html"); h <- readLines(idx, encoding = "UTF-8")
links <- c('    <link rel="icon" href="favicon.ico" sizes="any">', '    <link rel="icon" type="image/png" sizes="32x32" href="favicon-32.png">',
           '    <link rel="icon" type="image/png" sizes="16x16" href="favicon-16.png">', '    <link rel="apple-touch-icon" href="apple-touch-icon.png">',
           '    <link rel="manifest" href="site.webmanifest">', '    <meta name="theme-color" content="#9b1150">')
k <- grep("</head>", h, fixed = TRUE)[1]; stopifnot(!is.na(k)); h <- append(h[!grepl('rel="icon"|rel="shortcut icon"', h)], links, after = k - 1 - sum(grepl('rel="icon"|rel="shortcut icon"', h[seq_len(k)])))
writeLines(h, idx, useBytes = TRUE)
message("site written to ", site, "/. Preview locally with: httpuv::runStaticServer(\"", site, "\")")
