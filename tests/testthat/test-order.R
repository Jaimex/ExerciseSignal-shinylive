# v7.0: the same values in different orders, and SampEn at a stated tolerance
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().

test_that("the five orderings hold the same values", {
  L <- order_series(7); v <- sort(L$A)
  for (k in names(L)) expect_equal(sort(L[[k]]), v)
  expect_equal(mean(v), 145); expect_equal(sd(v), 6)
})
test_that("similar continuation equals exp(-SampEn) and its counts, and is NA (never 0) with too few matches", {
  L <- order_series(7); q <- sampen_report(L$B, 1.2)
  expect_equal(q$continuation, exp(-q$value)); expect_equal(q$continuation, q$A / q$B)
  expect_true(sampen_report(L$B, 1.2)$continuation > sampen_report(L$D, 1.2)$continuation)
  z <- sampen_report(rnorm(200), 1e-6); expect_true(is.na(z$value)); expect_match(z$note, "too few")
})
test_that("the template matches shown in the Guide agree with the SampEn counts", {
  x <- order_series(7)$C; tol <- 1.2; n <- length(x)
  m2 <- sum(sapply(seq_len(n - 2), function(i) length(order_matches(x, i, tol)$m2))) / 2
  m3 <- sum(sapply(seq_len(n - 2), function(i) length(order_matches(x, i, tol)$m3))) / 2
  q <- sampen_report(x, tol); expect_equal(c(m3, m2), c(q$A, q$B))
})
test_that("a common tolerance in signal units is used when given", {
  set.seed(3); x <- cumsum(rnorm(600)); v <- cx_metrics(x, set = "core", tol = 0.5)
  expect_equal(unname(v["Tol"]), 0.5); expect_equal(unname(v["SampEn"]), as.numeric(sampen(x, r_abs = 0.5)))
})
