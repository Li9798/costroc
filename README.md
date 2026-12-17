# costroc

[![R-CMD-check](https://github.com/Li9798/costroc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Li9798/costroc/actions/workflows/R-CMD-check.yaml)

Cost-sensitive threshold evaluation and ROC/PR diagnostics for imbalanced
binary classification.

面向不平衡二分类的代价敏感阈值评估与 ROC/PR 诊断 R 包。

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

## 中文说明

**costroc** 是一个面向不平衡二分类的代价敏感阈值评估与 ROC/PR 诊断 R 包，
主要提供：

- `sweep_thresholds()`：按得分降序扫描所有不同阈值，并列得分合并为同一阈值，
  返回 `tp/fp/fn/tn` 以及 `tpr/fpr/precision/recall/f1/cost`；支持
  `engine = "r"`（默认，纯 R 实现）和 `engine = "cpp"`（Rcpp 编译内核），
  两者输出逐列一致。
- `summarize_auc()`：计算 ROC-AUC 与梯形口径 PR-AUC（`recall = 0` 时 precision 取 1）。
- `select_best_threshold()`：按 `youden`、`f1` 或不对称代价 `cost`
  （通过 `cost_fp` / `cost_fn` 设置代价权重）选择最优阈值。
- `plot_roc_curve()` / `plot_pr_curve()`：用 ggplot2 绘制 ROC 与 PR 曲线并标出最优点，
  PR 曲线带一条 `mean(truth)` 随机基线水平虚线。
- `CostEvaluator`：R6 评测器，构造时只做一次输入校验，惰性计算并缓存阈值扫描结果，
  `$auc()`、`$best()`、`$plot()` 均复用同一缓存。
- 内置数据 `anomaly_scores`：2,000 条模拟观测，其中正类占 5%，可用于快速体验上述功能。

安装：

```r
# install.packages("remotes")
remotes::install_github("Li9798/costroc")
```

最小示例：

```r
library(costroc)

data(anomaly_scores)
truth <- anomaly_scores$truth
score <- anomaly_scores$score

summarize_auc(truth, score)
select_best_threshold(truth, score, method = "cost", cost_fp = 1, cost_fn = 10)

plot_roc_curve(truth, score, method = "youden")
plot_pr_curve(truth, score, method = "youden")

ev <- CostEvaluator$new(truth, score, cost_fp = 1, cost_fn = 10)
ev$auc()
ev$best("cost")
ev$plot("pr", "cost")
```

更多说明见 vignette：`vignette("getting-started", package = "costroc")`。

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
