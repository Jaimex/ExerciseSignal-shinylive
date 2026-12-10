# Internal load (TRIMP) and its organisation in time
# The package is loaded by R CMD check (tests/testthat.R), by testthat::test_local() or by pkgload::load_all().
test_that("TRIMP follows Banister's weighting", {
  tr <- trimp_banister(rep(130, 600), 70, 190)            # 10 min at 50% of HR reserve
  expect_equal(tr$total, 10 * 0.5 * 0.64 * exp(1.92 * 0.5), tolerance = 1e-8)
  expect_true(is.na(trimp_banister(rep(130, 60), 150, 140)$total))
})
test_that("burstiness is -1 for regular intervals and positive for clustered ones", {
  expect_equal(burstiness(rep(120, 10)), -1)
  set.seed(1); expect_gt(burstiness(c(rep(20, 8), 600, rep(20, 8), 900)), 0.3)
})
test_that("one load pulse is found per set and their spread reflects where they fall", {
  t <- 1:1800; set <- (t %% 180) < 30 & t > 60 & t < 1000          # sets every 3 min in the first half only
  hr <- 80 + 50 * set; hr <- as.numeric(stats::filter(hr, rep(1 / 20, 20), sides = 1)); hr[is.na(hr)] <- 80
  L <- load_organisation(hr, t, 70, 190)
  expect_equal(L$n_pulses, sum(diff(c(FALSE, set)) == 1)); expect_lt(L$burstiness, -0.8); expect_lt(L$spread, 0.75)
})
