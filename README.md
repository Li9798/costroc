# costroc

[![R-CMD-check](https://github.com/Li9798/costroc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Li9798/costroc/actions/workflows/R-CMD-check.yaml)

Cost-sensitive threshold evaluation and ROC/PR diagnostics for imbalanced
binary classification.

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("Li9798/costroc")
```

## Example

```r
library(costroc)

data(anomaly_scores)

# Overall discrimination
summarize_auc(anomaly_scores$truth, anomaly_scores$score)

# Confusion counts and metrics at every distinct score threshold
head(sweep_thresholds(anomaly_scores$truth, anomaly_scores$score))

# Pick an operating threshold
best_youden <- select_best_threshold(
  anomaly_scores$truth, anomaly_scores$score,
  method = "youden"
)
best_cost <- select_best_threshold(
  anomaly_scores$truth, anomaly_scores$score,
  method = "cost", cost_fp = 1, cost_fn = 10
)
best_youden
best_cost

# ROC and precision-recall curves with the optimal point marked
plot_roc_curve(anomaly_scores$truth, anomaly_scores$score, method = "youden")
plot_pr_curve(anomaly_scores$truth, anomaly_scores$score, method = "youden")

# Reusable evaluator that caches a single threshold sweep
ev <- CostEvaluator$new(
  anomaly_scores$truth, anomaly_scores$score,
  cost_fp = 1, cost_fn = 10
)
ev$auc()
ev$best("cost")
ev$plot("pr", "cost")
```

## Performance

The threshold sweep has two engines: the pure R reference implementation
(`engine = "r"`, the default) and the compiled C++ kernel
(`engine = "cpp"`, `src/sweep_cpp.cpp`). The C++ kernel sorts a `(score, index)`
array with `std::sort`, merges tied scores in a single pass and returns the same
data-frame columns as the R engine (checked column by column in the tests).

Median timings and allocations from `bench::mark()`
(`data-raw/bench-sweep.R`) on Windows 11, R 4.6.2, Rcpp 1.1.2,
GCC 14.3.0 (Rtools45), release build (`-O2`), with `cost_fp = cost_fn = 1`:

| n | R median | C++ median | Speed-up | R mem_alloc | C++ mem_alloc |
|---:|---:|---:|---:|---:|---:|
| 2,000 | 1.03 ms | 0.841 ms | 1.2x | 1.57 MB | 364.7 KB |
| 200,000 | 39.3 ms | 31.1 ms | 1.3x | 85.9 MB | 32.5 MB |
| 1,000,000 | 237 ms | 172 ms | 1.4x | 428 MB | 161 MB |

Each `bench::mark()` call ran at least 5 iterations and 0.5 s per expression
with `check = TRUE`, `memory = TRUE`; the table reports the median wall-clock
time and the total allocation per call. The modest wall-clock speed-up reflects
that the R baseline already delegates `order()`, `rle()` and `cumsum()` to
native code, so most remaining time is sorting plus allocating and writing the
eleven output columns, while the C++ kernel mainly saves intermediate vectors
(hence the much lower memory footprint). Timings were taken from a locally
installed release build compiled with `-O2`.

Run the benchmark yourself after installing the package:

```r
# R CMD INSTALL .   # release build with optimisation enabled
source("data-raw/bench-sweep.R")
```
