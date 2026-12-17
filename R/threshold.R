#' Select the best classification threshold
#'
#' Choose an operating threshold from the observed score values using a
#' criterion suited to imbalanced binary classification.
#'
#' @inheritParams sweep_thresholds
#' @param method Criterion to optimise. One of:
#'   * `"youden"`: maximise Youden's J = `tpr - fpr`;
#'   * `"f1"`: maximise the F1 score;
#'   * `"cost"`: minimise `cost_fp * fp + cost_fn * fn`.
#'
#' @details Only observed score values are eligible; the all-negative anchor
#'   (threshold `Inf`) is not returned. If several thresholds attain the same
#'   optimum, the largest threshold (the most conservative choice) is
#'   returned.
#'
#' @return A one-row data frame: the selected row of [sweep_thresholds()],
#'   plus `method` and `criterion` (the optimised value of the chosen
#'   criterion).
#'
#' @export
select_best_threshold <- function(truth, score,
                                  method = c("youden", "f1", "cost"),
                                  cost_fp = 1, cost_fn = 1,
                                  na_rm = TRUE) {
  method <- match.arg(method)

  sw <- sweep_thresholds(
    truth, score,
    cost_fp = cost_fp, cost_fn = cost_fn, na_rm = na_rm
  )
  .select_from_sweep(sw, method)
}

#' Select the best threshold from a threshold sweep
#'
#' @param sw A data frame produced by [sweep_thresholds()].
#' @param method Criterion to optimise; see [select_best_threshold()].
#' @return The selected row of `sw`, plus `method` and `criterion` columns.
#' @keywords internal
#' @noRd
.select_from_sweep <- function(sw, method = c("youden", "f1", "cost")) {
  method <- match.arg(method)

  sw <- sw[is.finite(sw$threshold), , drop = FALSE]

  if (method == "youden") {
    criterion <- sw$tpr - sw$fpr
    best <- which.max(criterion)
  } else if (method == "f1") {
    criterion <- sw$f1
    criterion[is.na(criterion)] <- -Inf
    best <- which.max(criterion)
  } else {
    criterion <- sw$cost
    best <- which.min(criterion)
  }

  out <- sw[best, , drop = FALSE]
  out$method <- method
  out$criterion <- criterion[best]
  rownames(out) <- NULL
  out
}
