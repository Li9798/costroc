#' Plot the ROC curve with the optimal operating point
#'
#' Draw the empirical ROC curve with [ggplot2::geom_path()] and mark the
#' operating point selected by [select_best_threshold()].
#'
#' @inheritParams select_best_threshold
#'
#' @return A `ggplot` object. The curve is drawn with a `GeomPath` layer and
#'   the optimal point with a `GeomPoint` layer labelled with its threshold.
#'
#' @importFrom rlang .data
#' @export
plot_roc_curve <- function(truth, score,
                           method = c("youden", "f1", "cost"),
                           cost_fp = 1, cost_fn = 1,
                           na_rm = TRUE) {
  method <- match.arg(method)

  sw <- sweep_thresholds(
    truth, score,
    cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )
  auc <- summarize_auc(truth, score, na_rm = na_rm)
  best <- select_best_threshold(
    truth, score,
    method = method, cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )

  curve <- data.frame(fpr = sw$fpr, tpr = sw$tpr)
  opt <- data.frame(fpr = best$fpr, tpr = best$tpr)

  # Flip the label direction near the right/top edges so it is not clipped.
  hjust <- if (opt$fpr > 0.8) 1.05 else -0.05
  vjust <- if (opt$tpr > 0.8) 1.2 else -1.2

  ggplot2::ggplot(curve, ggplot2::aes(x = .data$fpr, y = .data$tpr)) +
    ggplot2::geom_abline(
      slope = 1, intercept = 0, linetype = "dashed", colour = "grey70"
    ) +
    ggplot2::geom_path(colour = "#2C7FB8", linewidth = 0.8) +
    ggplot2::geom_point(
      data = opt,
      ggplot2::aes(x = .data$fpr, y = .data$tpr),
      colour = "#D95F02", size = 2.5
    ) +
    ggplot2::annotate(
      "text",
      x = opt$fpr, y = opt$tpr,
      label = sprintf("threshold = %.3f", best$threshold),
      vjust = vjust, hjust = hjust, size = 3
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, 1), expand = ggplot2::expansion(mult = c(0.02, 0.12))
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1), expand = ggplot2::expansion(mult = c(0.02, 0.12))
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "ROC curve",
      x = "False positive rate (1 - specificity)",
      y = "True positive rate (sensitivity)",
      subtitle = sprintf(
        "ROC-AUC = %.3f; optimal threshold = %.3f (%s)",
        auc$roc_auc, best$threshold, method
      )
    )
}
