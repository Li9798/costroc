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
