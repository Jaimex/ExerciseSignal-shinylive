# Writes renv.lock with every package used by the app, the analyses and the tests, and their
# full recursive dependency tree, at the versions installed in the environment that produced
# the results. Restore with: renv::restore(lockfile = "renv.lock")
pk <- c("shiny", "bslib", "plotly", "DT", "writexl", "readxl", "ggplot2", "ggrepel", "patchwork", "ragg", "Matrix",
        "jsonlite", "testthat", "pkgload", "rcmdcheck")
pk <- pk[vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
renv::snapshot(project = getwd(), packages = pk, lockfile = "renv.lock", prompt = FALSE, force = TRUE)
L <- jsonlite::fromJSON("renv.lock"); cat(length(L$Packages), "packages in renv.lock\n")
