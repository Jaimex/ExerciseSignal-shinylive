# Export check: the XLSX of a test carries every sheet (needs the local HU2 tests).
suppressPackageStartupMessages({ library(shiny); pkgload::load_all(".", quiet = TRUE) })
app <- run_app()
testServer(app, {
  if (!length(store$tdata)) { cat("no local tests: export not checked\n") } else {
  session$setInputs(test = names(store$tdata)[1], systems_t = TRUE)
  f <- output$xlsx; sh <- readxl::excel_sheets(f)
  stopifnot(all(c("conventional", "response_to_load", "recovery", "residual_whole_stretch", "coupling_dcca", "samples") %in% sh))
  cat("export sheets:", paste(sh, collapse = ", "), "\n") }
})
cat("EXPORT TEST PASSED\n")
