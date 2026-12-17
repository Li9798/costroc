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
