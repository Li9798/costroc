#' Sweep classification thresholds
#'
#' Evaluate every distinct score threshold. Scores are scanned in descending
#' order, and tied scores are merged and evaluated together at one threshold,
#' so each observation is counted at exactly one threshold.
#'
#' A leading row with `threshold = Inf` represents the all-negative operating
#' point (nothing is predicted positive).
#'
#' @param truth Numeric vector of 0/1 labels containing both classes.
#' @param score Numeric vector of scores in the closed interval 0 to 1.
#' @param cost_fp Cost of a false positive (default 1).
#' @param cost_fn Cost of a false negative (default 1).
#' @param na_rm Logical scalar. If `TRUE` (default), observations whose truth
#'   or score is missing are dropped pairwise; if `FALSE`, missing values
#'   raise an error.
#' @param engine Character scalar: `"r"` (default) uses the pure R reference
#'   implementation; `"cpp"` uses the compiled C++ kernel in
#'   `src/sweep_cpp.cpp`. Both engines return identical columns.
#'
#' @return A data frame with one row per distinct score, in descending order
#'   of `threshold`, preceded by the `Inf` anchor row. Columns:
#'   `threshold`, `tp`, `fp`, `fn`, `tn`, `tpr`, `fpr`, `precision`, `recall`,
#'   `f1` and `cost`. `precision` is `NA` where nothing is predicted positive.
#'   `cost = cost_fp * fp + cost_fn * fn`.
#'
#' @export
sweep_thresholds <- function(truth, score, cost_fp = 1, cost_fn = 1,
                             na_rm = TRUE, engine = c("r", "cpp")) {
  engine <- match.arg(engine)
  .validate_costs(cost_fp, cost_fn)
  inputs <- .validate_inputs(truth, score, na_rm = na_rm)

  if (engine == "cpp") {
    sweep_cpp(
      inputs$truth, inputs$score,
      cost_fp = cost_fp, cost_fn = cost_fn
    )
  } else {
    .sweep_clean(
      inputs$truth, inputs$score,
      cost_fp = cost_fp, cost_fn = cost_fn
    )
  }
}

#' Sweep already-validated inputs
#'
#' @inheritParams sweep_thresholds
#' @return The same data frame as [sweep_thresholds()].
#' @keywords internal
#' @noRd
.sweep_clean <- function(truth, score, cost_fp = 1, cost_fn = 1) {
  n_pos <- sum(truth == 1)
  n_neg <- sum(truth == 0)

  ord <- order(score, decreasing = TRUE)
  s <- score[ord]
  y <- truth[ord]

  runs <- rle(s)
  thresholds <- runs$values
  at <- cumsum(runs$lengths)

  tp <- cumsum(y == 1)[at]
  fp <- cumsum(y == 0)[at]

  # Prepend the all-negative anchor (threshold = Inf).
  threshold <- c(Inf, thresholds)
  tp <- c(0, tp)
  fp <- c(0, fp)
  fn <- n_pos - tp
  tn <- n_neg - fp

  tpr <- tp / n_pos
  fpr <- fp / n_neg
  recall <- tpr

  denom <- tp + fp
  precision <- ifelse(denom > 0, tp / denom, NA_real_)

  f1_denom <- 2 * tp + fp + fn
  f1 <- ifelse(f1_denom > 0, 2 * tp / f1_denom, NA_real_)

  cost <- cost_fp * fp + cost_fn * fn

  data.frame(
    threshold = threshold,
    tp = tp, fp = fp, fn = fn, tn = tn,
    tpr = tpr, fpr = fpr,
    precision = precision, recall = recall, f1 = f1,
    cost = cost,
    stringsAsFactors = FALSE
  )
}

#' ROC-AUC and PR-AUC from a threshold sweep
#'
#' Internal helper so that a single sweep can feed AUC, threshold selection
#' and plotting without rescanning the scores.
#'
#' @param sw A data frame produced by [sweep_thresholds()].
#' @return A one-row data frame with numeric columns `roc_auc` and `pr_auc`.
#' @keywords internal
#' @noRd
.summarize_from_sweep <- function(sw) {
  # Thresholds are swept from Inf downward, so fpr and tpr are non-decreasing.
  fpr <- sw$fpr
  tpr <- sw$tpr
  n_pts <- length(fpr)
  roc_auc <- sum(diff(fpr) * (tpr[-n_pts] + tpr[-1L]) / 2)

  precision <- sw$precision
  precision[is.na(precision)] <- 1
  recall <- sw$recall
  pr_auc <- sum(diff(recall) * (precision[-n_pts] + precision[-1L]) / 2)

  data.frame(roc_auc = roc_auc, pr_auc = pr_auc)
}

#' Positive class prevalence from a threshold sweep
#'
#' At the lowest threshold every observation is predicted positive, so the
#' precision of the last row of the sweep equals the positive class prevalence.
#'
#' @param sw A data frame produced by [sweep_thresholds()].
#' @return A numeric scalar: the positive class proportion.
#' @keywords internal
#' @noRd
.prevalence_from_sweep <- function(sw) {
  sw$precision[nrow(sw)]
}

#' Summarise ROC-AUC and PR-AUC
#'
#' Compute the area under the empirical ROC curve and under the
#' precision-recall curve using the threshold sweep from [sweep_thresholds()].
#'
#' The ROC-AUC is the trapezoidal area under the empirical ROC curve (ties in
#' scores are handled through the merged sweep, giving the exact
#' Mann-Whitney / Wilcoxon statistic). The PR-AUC is the trapezoidal area under
#' the precision-recall curve, taking precision as 1 at recall 0 (the point
#' where nothing is predicted positive).
#'
#' @inheritParams sweep_thresholds
#'
#' @return A one-row data frame with numeric columns `roc_auc` and `pr_auc`.
#'
#' @export
summarize_auc <- function(truth, score, na_rm = TRUE) {
  sw <- sweep_thresholds(truth, score, na_rm = na_rm)
  .summarize_from_sweep(sw)
}
