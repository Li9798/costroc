test_that("plot_roc_curve returns a ggplot with geom_path and the optimal point", {
  truth <- c(1, 0, 1, 0)
  score <- c(0.9, 0.8, 0.3, 0.1)

  p <- plot_roc_curve(truth, score, method = "youden")

  expect_s3_class(p, "ggplot")
  geom_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPath" %in% geom_classes)
  expect_true("GeomPoint" %in% geom_classes)

  built <- ggplot2::ggplot_build(p)
  expect_true(length(built$data) >= 2L)
})

test_that("plot_roc_curve builds under an extreme cost ratio", {
  p <- plot_roc_curve(
    anomaly_scores$truth, anomaly_scores$score,
    method = "cost", cost_fp = 1, cost_fn = 100
  )

  expect_s3_class(p, "ggplot")
  geom_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPath" %in% geom_classes)
  expect_true("GeomPoint" %in% geom_classes)
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("plot_pr_curve returns a ggplot with baseline, path and optimal point", {
  p <- plot_pr_curve(
    anomaly_scores$truth, anomaly_scores$score,
    method = "youden"
  )

  expect_s3_class(p, "ggplot")
  geom_classes <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPath" %in% geom_classes)
  expect_true("GeomPoint" %in% geom_classes)
  expect_true("GeomHline" %in% geom_classes)

  built <- ggplot2::ggplot_build(p)
  # layer 1: horizontal baseline at the positive class share
  baseline <- built$data[[1]]
  expect_equal(unique(baseline$yintercept), mean(anomaly_scores$truth))
  # layer 2: the PR path starts at recall 0 with precision 1
  path <- built$data[[2]]
  expect_equal(path$x[1], 0)
  expect_equal(path$y[1], 1)
  # layer 3: optimal point
  expect_equal(nrow(built$data[[3]]), 1L)
})

test_that("plot_roc_curve and plot_pr_curve share the same signature", {
  expect_identical(names(formals(plot_roc_curve)), names(formals(plot_pr_curve)))
})

test_that("plot_pr_curve builds under an extreme cost ratio", {
  p <- plot_pr_curve(
    anomaly_scores$truth, anomaly_scores$score,
    method = "cost", cost_fp = 1, cost_fn = 100
  )

  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
})
