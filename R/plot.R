#' Prepare curve data from a single threshold sweep
#'
#' Scan the scores once and derive everything both curve plots need: the
#' threshold sweep, AUC summary, optimal operating point, method and positive
#' class prevalence.
#'
#' @inheritParams select_best_threshold
#' @return A list with elements `sweep`, `auc`, `best`, `method` and
#'   `prevalence`.
#' @keywords internal
#' @noRd
.prepare_curve_data <- function(truth, score,
                                method = c("youden", "f1", "cost"),
                                cost_fp = 1, cost_fn = 1,
                                na_rm = TRUE) {
  method <- match.arg(method)

  sw <- sweep_thresholds(
    truth, score,
    cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )

  list(
    sweep = sw,
    auc = .summarize_from_sweep(sw),
    best = .select_from_sweep(sw, method),
    method = method,
    prevalence = .prevalence_from_sweep(sw)
  )
}

#' Build the ROC curve ggplot from prepared curve data
#'
#' @param d A list produced by `.prepare_curve_data()` or assembled by
#'   `CostEvaluator$plot()` from its cached sweep.
#' @return A `ggplot` object.
#' @keywords internal
#' @noRd
.plot_roc_data <- function(d) {
  sw <- d$sweep
  best <- d$best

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
        d$auc$roc_auc, best$threshold, d$method
      )
    )
}

#' Build the precision-recall curve ggplot from prepared curve data
#'
#' @param d A list produced by `.prepare_curve_data()` or assembled by
#'   `CostEvaluator$plot()` from its cached sweep.
#' @return A `ggplot` object.
#' @keywords internal
#' @noRd
.plot_pr_data <- function(d) {
  sw <- d$sweep
  best <- d$best

  precision <- sw$precision
  # Precision at recall 0 (threshold = Inf) is taken as 1; this matches the
  # trapezoidal PR-AUC convention used in summarize_auc().
  precision[is.na(precision)] <- 1

  curve <- data.frame(recall = sw$recall, precision = precision)
  opt <- data.frame(recall = best$recall, precision = best$precision)

  hjust <- if (opt$recall > 0.8) 1.05 else -0.05
  vjust <- if (opt$precision > 0.8) 1.2 else -1.2

  ggplot2::ggplot(
    curve, ggplot2::aes(x = .data$recall, y = .data$precision)
  ) +
    ggplot2::geom_hline(
      yintercept = d$prevalence, linetype = "dashed", colour = "grey70"
    ) +
    ggplot2::geom_path(colour = "#2C7FB8", linewidth = 0.8) +
    ggplot2::geom_point(
      data = opt,
      ggplot2::aes(x = .data$recall, y = .data$precision),
      colour = "#D95F02", size = 2.5
    ) +
    ggplot2::annotate(
      "text",
      x = opt$recall, y = opt$precision,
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
      title = "Precision-recall curve",
      x = "Recall (sensitivity)",
      y = "Precision",
      subtitle = sprintf(
        "PR-AUC = %.3f; baseline = %.3f; optimal threshold = %.3f (%s)",
        d$auc$pr_auc, d$prevalence, best$threshold, d$method
      )
    )
}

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
  d <- .prepare_curve_data(
    truth, score,
    method = method, cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )
  .plot_roc_data(d)
}

#' Plot the precision-recall curve with the optimal operating point
#'
#' Draw the empirical precision-recall curve with [ggplot2::geom_path()] and
#' mark the operating point selected by [select_best_threshold()]. At recall 0
#' (threshold `Inf`) precision is taken as 1, matching the convention used by
#' [summarize_auc()]. A horizontal dashed line marks the no-skill baseline, the
#' positive class prevalence `mean(truth)`.
#'
#' @inheritParams select_best_threshold
#'
#' @return A `ggplot` object. The curve is drawn with a `GeomPath` layer, the
#'   baseline with a horizontal dashed line, and the optimal point with a
#'   `GeomPoint` layer labelled with its threshold.
#'
#' @importFrom rlang .data
#' @export
plot_pr_curve <- function(truth, score,
                          method = c("youden", "f1", "cost"),
                          cost_fp = 1, cost_fn = 1,
                          na_rm = TRUE) {
  d <- .prepare_curve_data(
    truth, score,
    method = method, cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )
  .plot_pr_data(d)
}
