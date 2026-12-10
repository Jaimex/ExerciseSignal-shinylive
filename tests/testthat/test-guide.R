# The Tutorial view renders inst/app/www/guide.html, built from GUIDE.md with pandoc; check that both exist and agree.
# GUIDE.md is part of the source folder, not of the built package, so the comparison runs only from the source folder.
test_that("guide HTML exists and carries every part of GUIDE.md", {
  html_f <- es_pkg_file("app", "www", "guide.html"); expect_true(nzchar(html_f) && file.exists(html_f))
  md_f <- c(file.path(testthat::test_path(), "..", "..", "GUIDE.md"), "GUIDE.md"); md_f <- md_f[file.exists(md_f)]
  skip_if(!length(md_f), "GUIDE.md is not in the built package")
  md <- readLines(md_f[1], warn = FALSE); html <- paste(readLines(html_f, warn = FALSE), collapse = "\n")
  parts <- sub("^### ", "", grep("^### Part [A-C]\\.", md, value = TRUE))
  expect_equal(length(parts), 3)
  for (p in parts) expect_true(grepl(p, html, fixed = TRUE), info = p)
})
