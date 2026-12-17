test_that("sweep_thresholds matches hand-computed confusion counts", {
  truth <- c(1, 0, 1, 0)
  score <- c(0.9, 0.8, 0.3, 0.1)

  sw <- sweep_thresholds(truth, score)

  expect_s3_class(sw, "data.frame")
  expect_equal(sw$threshold, c(Inf, 0.9, 0.8, 0.3, 0.1))
  expect_equal(sw$tp, c(0, 1, 1, 2, 2))
  expect_equal(sw$fp, c(0, 0, 1, 1, 2))
  expect_equal(sw$fn, c(2, 1, 1, 0, 0))
  expect_equal(sw$tn, c(2, 2, 1, 1, 0))
  expect_equal(sw$tpr, c(0, 0.5, 0.5, 1, 1))
  expect_equal(sw$fpr, c(0, 0, 0.5, 0.5, 1))
  expect_equal(sw$recall, sw$tpr)
  expect_equal(sw$precision, c(NA, 1, 0.5, 2 / 3, 0.5))
  expect_equal(sw$f1, c(0, 2 / 3, 0.5, 0.8, 2 / 3))
  expect_equal(sw$cost, c(2, 1, 2, 1, 2))
})

test_that("tied scores are merged into one threshold", {
  truth <- c(1, 0, 1, 0)
  score <- c(0.8, 0.8, 0.2, 0.2)

  sw <- sweep_thresholds(truth, score)

  expect_equal(sw$threshold, c(Inf, 0.8, 0.2))
  expect_equal(nrow(sw), 3L)
  expect_equal(sw$tp, c(0, 1, 2))
  expect_equal(sw$fp, c(0, 1, 2))
})

test_that("summarize_auc matches hand-computed ROC-AUC and PR-AUC", {
  truth <- c(1, 0, 1, 0)
  score <- c(0.9, 0.8, 0.3, 0.1)

  auc <- summarize_auc(truth, score)

  expect_s3_class(auc, "data.frame")
  expect_equal(nrow(auc), 1L)
  expect_equal(auc$roc_auc, 0.75)
  expect_equal(auc$pr_auc, 19 / 24)
})

test_that("AUC is 1 for perfectly separated scores", {
  truth <- c(1, 1, 0, 0)
  score <- c(0.9, 0.8, 0.2, 0.1)

  auc <- summarize_auc(truth, score)

  expect_equal(auc$roc_auc, 1)
  expect_equal(auc$pr_auc, 1)
})

test_that("input validation rejects bad inputs", {
  expect_error(sweep_thresholds(c(0, 0, 0), c(0.1, 0.2, 0.3)), "both classes")
  expect_error(sweep_thresholds(c(0, 1, 0), c(-0.1, 0.5, 0.9)), "score")
  expect_error(sweep_thresholds(c(0, 1, 0), c(0.1, 0.5, 1.5)), "score")
  expect_error(sweep_thresholds(c(0, 0.5, 1), c(0.1, 0.5, 0.9)), "truth")
  expect_error(sweep_thresholds(c(0, 1), c(0.1, 0.5, 0.9)), "same length")
  expect_error(
    sweep_thresholds(c(0, NA, 1), c(0.1, 0.5, 0.9), na_rm = FALSE),
    "Missing values"
  )
  expect_error(sweep_thresholds(c(0, 1), list(0.1, 0.9)), "score")
})

test_that("missing values are dropped pairwise when na_rm = TRUE", {
  truth <- c(0, NA, 1, 0)
  score <- c(0.1, 0.5, 0.9, NA)

  sw <- sweep_thresholds(truth, score)

  expect_equal(sw$threshold, c(Inf, 0.9, 0.1))
  expect_equal(sw$tp, c(0, 1, 1))
  expect_equal(sw$fp, c(0, 0, 1))
})

test_that("built-in anomaly_scores has 2000 rows and 5% positives", {
  expect_s3_class(anomaly_scores, "data.frame")
  expect_equal(nrow(anomaly_scores), 2000L)
  expect_equal(names(anomaly_scores), c("truth", "score"))
  expect_equal(mean(anomaly_scores$truth), 0.05)
  expect_true(all(anomaly_scores$score >= 0 & anomaly_scores$score <= 1))
})

test_that("na_rm = TRUE still requires both classes after dropping missing pairs", {
  truth <- c(1, 0, 1, NA)
  score <- c(0.2, NA, 0.9, 0.5)

  expect_error(sweep_thresholds(truth, score, na_rm = TRUE), "both classes")

  truth2 <- c(1, 0, 1, 0)
  score2 <- c(0.9, 0.4, 0.3, NA)
  sw <- sweep_thresholds(truth2, score2, na_rm = TRUE)
  expect_equal(nrow(sw), 4L)
  expect_equal(sw$threshold, c(Inf, 0.9, 0.4, 0.3))
})

test_that("na_rm branches behave on anomaly_scores", {
  d <- anomaly_scores
  d$score[1] <- NA

  expect_error(
    select_best_threshold(d$truth, d$score, method = "youden", na_rm = FALSE),
    "Missing values"
  )
  expect_s3_class(
    select_best_threshold(d$truth, d$score, method = "youden", na_rm = TRUE),
    "data.frame"
  )
})

test_that("R and C++ engines agree column by column", {
  cases <- list(
    hand = list(
      truth = c(1, 0, 1, 0),
      score = c(0.9, 0.8, 0.3, 0.1)
    ),
    ties = list(
      truth = c(1, 0, 1, 0, 0),
      score = c(0.8, 0.8, 0.2, 0.2, 0.2)
    ),
    anomaly = list(
      truth = anomaly_scores$truth,
      score = anomaly_scores$score
    )
  )

  for (case in cases) {
    r <- sweep_thresholds(
      case$truth, case$score,
      cost_fp = 2, cost_fn = 7, engine = "r"
    )
    cpp <- sweep_thresholds(
      case$truth, case$score,
      cost_fp = 2, cost_fn = 7, engine = "cpp"
    )

    expect_equal(names(r), names(cpp))
    expect_equal(nrow(r), nrow(cpp))
    for (nm in names(r)) {
      expect_equal(r[[nm]], cpp[[nm]], tolerance = 0)
    }
  }
})

test_that("C++ engine receives NA-free data after na_rm = TRUE", {
  truth <- c(0, NA, 1, 0)
  score <- c(0.1, 0.5, 0.9, NA)

  sw <- sweep_thresholds(truth, score, na_rm = TRUE, engine = "cpp")
  expect_equal(sw$threshold, c(Inf, 0.9, 0.1))
  expect_equal(sw$tp, c(0, 1, 1))
  expect_equal(sw$fp, c(0, 0, 1))
})

test_that("engine argument is validated", {
  expect_error(
    sweep_thresholds(c(0, 1), c(0.2, 0.8), engine = "python")
  )
})
