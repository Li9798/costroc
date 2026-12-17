## Benchmark the R and C++ threshold sweep engines.
##
## Requires the bench package (deliberately not a package dependency):
##   install.packages("bench")
## Build and install the package first, then run from the package root:
##   R CMD INSTALL .            # release build (-O2)
##   Rscript data-raw/bench-sweep.R
##
## The benchmark runs against the installed build, not a debug load_all()
## build, so the C++ kernel is compiled with optimisation enabled.

if (!requireNamespace("bench", quietly = TRUE)) {
  stop("Install the 'bench' package to run this benchmark.")
}

suppressPackageStartupMessages(library(costroc))

make_data <- function(n, seed = 20240601L, prevalence = 0.05) {
  set.seed(seed)
  n_pos <- round(n * prevalence)
  truth <- c(rep(1, n_pos), rep(0, n - n_pos))
  score <- c(
    stats::rbeta(n_pos, shape1 = 5, shape2 = 2),
    stats::rbeta(n - n_pos, shape1 = 2, shape2 = 6)
  )
  ord <- sample.int(n)
  list(truth = truth[ord], score = score[ord])
}

bench_one <- function(n) {
  d <- make_data(n)

  res <- bench::mark(
    r = sweep_thresholds(d$truth, d$score, engine = "r"),
    cpp = sweep_thresholds(d$truth, d$score, engine = "cpp"),
    check = TRUE,
    memory = TRUE,
    min_iterations = 5,
    min_time = 0.5,
    time_unit = "ms"
  )

  df <- as.data.frame(res)
  speedup <- as.numeric(df$median[1] / df$median[2])

  cat("\n### n =", format(n, big.mark = ","), "\n")
  print(res)
  cat(sprintf("speedup (median R / median C++) = %.1fx\n", speedup))

  invisible(res)
}

for (n in c(2000L, 200000L, 1000000L)) {
  bench_one(n)
}
