# Study R, v8.0 addition: what counts as similar in the laboratory tests (HEALTH-UNORTE II, local data).
# For each test, on the longest stretch where the HR power model is used (first 180 s excluded): SampEn (m = 2) and
# similar continuation of raw HR at its own tolerance (0.2 SD of raw HR), of raw HR at the residual's tolerance, and of
# the residual; DFA alpha1 (4-16 s) and Higuchi FD (kmax 8) of raw HR and of the residual; the same for SmO2.
source("R/es_paths.R"); source("R/es_core.R"); source("R/es_signal.R")
fs <- Sys.glob("inst/extdata/project/hu2/HU2_test*.csv"); if (!length(fs)) stop("inst/extdata/project/hu2 not found: run from the root of the ExerciseSignal source folder.")
runs_of <- function(i) if (!length(i)) list() else split(i, cumsum(c(1, diff(i) != 1)))
longest <- function(ok) { r <- runs_of(which(ok)); if (!length(r)) integer(0) else r[[which.max(lengths(r))]] }
one_sig <- function(df, m, sig) {
  if (is.null(m)) return(NULL); j <- longest(m$used & is.finite(m$residual)); if (length(j) < 200) return(NULL)
  x <- df[[sig]][j]; e <- m$residual[j]; tr <- 0.2 * sd(x); te <- 0.2 * sd(e)
  q1 <- sampen_report(x, tr); q2 <- sampen_report(x, te); q3 <- sampen_report(e, te)
  data.frame(n = length(j), tol_raw = tr, tol_res = te, se_raw_own = q1$value, se_raw_common = q2$value, se_res = q3$value,
             c_raw_own = 100 * q1$continuation, c_raw_common = 100 * q2$continuation, c_res = 100 * q3$continuation,
             a1_raw = as.numeric(dfa(x, smin = 4, smax = 16, k = 8)), a1_res = as.numeric(dfa(e, smin = 4, smax = 16, k = 8)),
             fd_raw = higuchi_fd(x, 8), fd_res = higuchi_fd(e, 8))
}
out <- do.call(rbind, lapply(fs, function(f) { df <- read_session(read.csv(f)); a <- analyse_session(df, test = FALSE)
  case <- as.integer(sub("HU2_test([0-9]+)\\.csv", "\\1", basename(f)))
  rbind(if (!is.null(h <- one_sig(df, a$model_hr, "hr_bpm"))) cbind(case = case, signal = "HR", h),
        if (!is.null(s <- one_sig(df, a$model_smo2, "smo2_pct"))) cbind(case = case, signal = "SmO2", s)) }))
out <- out[order(out$signal, out$case), ]
write.csv(out, "results/studyR_tol.csv", row.names = FALSE); print(aggregate(. ~ signal, out[, -1], median))
