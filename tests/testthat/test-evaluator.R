test_that("CostEvaluator validates once and caches the sweep", {
  ev <- CostEvaluator$new(
    anomaly_scores$truth, anomaly_scores$score,
    cost_fp = 1, cost_fn = 10
  )

  expect_s3_class(ev, "CostEvaluator")

  # Lazy: the cache is empty before the first sweep call.
  expect_null(ev$.__enclos_env__$private$sweep_cache_)

  sw1 <- ev$sweep()
  expect_identical(ev$.__enclos_env__$private$sweep_cache_, sw1)
  expect_identical(ev$sweep(), sw1)

  expect_equal(
    sw1,
    sweep_thresholds(
      anomaly_scores$truth, anomaly_scores$score,
      cost_fp = 1, cost_fn = 10
    )
  )
  expect_equal(
    ev$auc(),
    summarize_auc(anomaly_scores$truth, anomaly_scores$score)
  )
  expect_equal(
    ev$best("cost"),
    select_best_threshold(
      anomaly_scores$truth, anomaly_scores$score,
      method = "cost", cost_fp = 1, cost_fn = 10
    )
  )
})

test_that("CostEvaluator validates inputs at construction", {
  expect_error(
    CostEvaluator$new(c(0, 0, 0), c(0.1, 0.2, 0.3)),
    "both classes"
  )
  expect_error(CostEvaluator$new(c(0, 1), c(0.2, 0.8), cost_fp = -1))
  expect_error(
    CostEvaluator$new(c(0, NA, 1), c(0.1, 0.5, 0.9), na_rm = FALSE),
    "Missing values"
  )
})

test_that("set_costs invalidates the cache and updates the cost column", {
  ev <- CostEvaluator$new(anomaly_scores$truth, anomaly_scores$score)

  sw1 <- ev$sweep()
  ev$set_costs(cost_fn = 10)

  expect_null(ev$.__enclos_env__$private$sweep_cache_)
  sw2 <- ev$sweep()
  expect_false(identical(sw1, sw2))
  expect_equal(sw2$cost, sw2$fp + 10 * sw2$fn)
  expect_equal(
    ev$best("cost")$threshold,
    select_best_threshold(
      anomaly_scores$truth, anomaly_scores$score,
      method = "cost", cost_fp = 1, cost_fn = 10
    )$threshold
  )
})

test_that("CostEvaluator plots from cache and prints a summary", {
  ev <- CostEvaluator$new(
    anomaly_scores$truth, anomaly_scores$score,
    cost_fp = 1, cost_fn = 10
  )

  p_roc <- ev$plot(type = "roc", method = "youden")
  p_pr <- ev$plot(type = "pr", method = "cost")

  expect_s3_class(p_roc, "ggplot")
  expect_s3_class(p_pr, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p_roc))
  expect_no_error(ggplot2::ggplot_build(p_pr))

  out <- capture.output(ev$print())
  expect_true(any(grepl("n = 2000", out)))
  expect_true(any(grepl("positives = 100 \\(5\\.0%\\)", out)))
  expect_true(any(grepl("ROC-AUC", out)))
  expect_true(any(grepl("PR-AUC", out)))
  expect_true(any(grepl("cost_fp = 1", out)))
  expect_true(any(grepl("cost_fn = 10", out)))
})
