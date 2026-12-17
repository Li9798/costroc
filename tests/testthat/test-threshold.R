test_that("select_best_threshold supports youden, f1 and cost", {
  truth <- c(1, 1, 0, 0)
  score <- c(0.9, 0.4, 0.6, 0.1)

  y <- select_best_threshold(truth, score, method = "youden")
  expect_equal(y$threshold, 0.9)
  expect_equal(y$criterion, 0.5)

  f <- select_best_threshold(truth, score, method = "f1")
  expect_equal(f$threshold, 0.4)
  expect_equal(f$criterion, 0.8)

  k <- select_best_threshold(truth, score, method = "cost",
                             cost_fp = 1, cost_fn = 5)
  expect_equal(k$threshold, 0.4)
  expect_equal(k$criterion, 1)
  expect_equal(k$cost, 1)
})

test_that("the all-negative Inf anchor is never returned", {
  truth <- c(1, 0)
  score <- c(0.5, 0.5)

  r <- select_best_threshold(truth, score, method = "youden")

  expect_true(is.finite(r$threshold))
  expect_equal(r$threshold, 0.5)
})

test_that("select_best_threshold validates method", {
  expect_error(
    select_best_threshold(c(0, 1), c(0.2, 0.8), method = "bogus")
  )
})

test_that("ties for the optimal threshold take the largest threshold", {
  truth <- c(1, 1, 0, 0)
  score <- c(0.9, 0.4, 0.6, 0.1)

  sw <- sweep_thresholds(truth, score)
  real <- is.finite(sw$threshold)
  j <- (sw$tpr - sw$fpr)[real]
  tied <- sw$threshold[real][abs(j - max(j)) < 1e-12]

  expect_gt(length(tied), 1L)
  expect_equal(
    select_best_threshold(truth, score, method = "youden")$threshold,
    max(tied)
  )
})

test_that("a higher cost_fn selects a threshold no higher than equal costs", {
  d <- anomaly_scores

  equal_cost <- select_best_threshold(
    d$truth, d$score, method = "cost", cost_fp = 1, cost_fn = 1
  )
  penalised <- select_best_threshold(
    d$truth, d$score, method = "cost", cost_fp = 1, cost_fn = 10
  )

  expect_lte(penalised$threshold, equal_cost$threshold)
  expect_equal(penalised$method, "cost")
  expect_true(is.finite(penalised$threshold))
})
