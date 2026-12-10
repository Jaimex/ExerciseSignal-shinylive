# ExerciseSignal - teaching material: the same values in different orders (v7.0). Used by the Guide page ("Keep the
# values, change the order") and by analysis/study_order.R (Study O), so that the app shows exactly the published series.
ORDER_N <- 181
ORDER_LAB <- c(A = "A \u00b7 persistent order", B = "B \u00b7 gradual rise and fall", C = "C \u00b7 roughly periodic (15 s)", D = "D \u00b7 random permutation",
               E = "E \u00b7 random order of short runs")
# Five orderings of the same 181 values (mean 145, SD 6 exactly)
order_series <- function(seed = 7, N = ORDER_N) { set.seed(seed); t <- 0:(N - 1)
  v <- sort(145 + 6 * as.numeric(scale(fgn_sim(N, 0.9))))
  runs <- split(seq_len(N), ceiling(seq_len(N) / 3))
  list(A = v[rank(fgn_sim(N, 0.95), ties.method = "first")],
       B = v[c(seq(1, N, 2), rev(seq(2, N, 2)))],
       C = v[rank(sin(2 * pi * t / 15) + rnorm(N, 0, .05), ties.method = "first")],
       D = sample(v),
       E = v[unlist(lapply(sample(runs), function(i) if (runif(1) < .5) rev(i) else i))]) }
# For one template starting at sample i: which other starts match it at 2 points, and which also at the third (m = 2)
order_matches <- function(x, i, tol) { n <- length(x); j <- setdiff(seq_len(n - 2), i)
  m2 <- j[abs(x[j] - x[i]) <= tol & abs(x[j + 1] - x[i + 1]) <= tol]
  m3 <- m2[abs(x[m2 + 2] - x[i + 2]) <= tol]
  list(m2 = m2, m3 = m3) }
