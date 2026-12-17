#' Cost-sensitive threshold evaluator
#'
#' @description A reusable R6 evaluator for imbalanced binary classification.
#' Inputs are validated once at construction. The threshold sweep is computed
#' lazily on the first call to `$sweep()` and cached, so `$auc()`, `$best()`
#' and `$plot()` all reuse the same sweep instead of rescanning the scores.
#'
#' @examples
#' ev <- CostEvaluator$new(
#'   anomaly_scores$truth, anomaly_scores$score,
#'   cost_fp = 1, cost_fn = 10
#' )
#' ev$auc()
#' ev$best("cost")
#' ev$plot("pr", "cost")
#'
#' @importFrom R6 R6Class
#' @export
CostEvaluator <- R6Class(
  "CostEvaluator",
  public = list(
    #' @description Create a new evaluator.
    #' @param truth Numeric vector of 0/1 labels containing both classes.
    #' @param score Numeric vector of scores in the closed interval 0 to 1.
    #' @param cost_fp Cost of a false positive (default 1).
    #' @param cost_fn Cost of a false negative (default 1).
    #' @param na_rm Logical scalar. If `TRUE` (default), observations with a
    #'   missing truth or score are dropped pairwise once at construction.
    #' @return A new `CostEvaluator`.
    initialize = function(truth, score, cost_fp = 1, cost_fn = 1,
                          na_rm = TRUE) {
      .validate_costs(cost_fp, cost_fn)
      inputs <- .validate_inputs(truth, score, na_rm = na_rm)

      private$truth_ <- inputs$truth
      private$score_ <- inputs$score
      private$cost_fp_ <- cost_fp
      private$cost_fn_ <- cost_fn
      private$sweep_cache_ <- NULL

      invisible(self)
    },

    #' @description Return the threshold sweep, computing it lazily on the
    #'   first call and reusing the cached result thereafter.
    #' @return A data frame as returned by [sweep_thresholds()].
    sweep = function() {
      if (is.null(private$sweep_cache_)) {
        private$sweep_cache_ <- .sweep_clean(
          private$truth_, private$score_,
          cost_fp = private$cost_fp_, cost_fn = private$cost_fn_
        )
      }
      private$sweep_cache_
    },

    #' @description Compute ROC-AUC and PR-AUC from the cached sweep.
    #' @return A one-row data frame with numeric columns `roc_auc` and
    #'   `pr_auc`.
    auc = function() {
      .summarize_from_sweep(self$sweep())
    },

    #' @description Select the best threshold from the cached sweep.
    #' @param method One of `"youden"`, `"f1"` or `"cost"`.
    #' @return A one-row data frame as returned by [select_best_threshold()].
    best = function(method = c("youden", "f1", "cost")) {
      .select_from_sweep(self$sweep(), method)
    },

    #' @description Plot the ROC or precision-recall curve from the cached
    #'   sweep.
    #' @param type Curve to draw: `"roc"` or `"pr"`.
    #' @param method Threshold rule used to mark the optimal point: `"youden"`,
    #'   `"f1"` or `"cost"`.
    #' @return A `ggplot` object.
    plot = function(type = c("roc", "pr"),
                    method = c("youden", "f1", "cost")) {
      type <- match.arg(type)
      method <- match.arg(method)

      sw <- self$sweep()
      d <- list(
        sweep = sw,
        auc = .summarize_from_sweep(sw),
        best = .select_from_sweep(sw, method),
        method = method,
        prevalence = .prevalence_from_sweep(sw)
      )

      if (type == "roc") .plot_roc_data(d) else .plot_pr_data(d)
    },

    #' @description Update the cost weights and invalidate the cached sweep.
    #'   The next `$sweep()` call recomputes the sweep with the new weights.
    #' @param cost_fp Optional new false-positive cost; `NULL` leaves it
    #'   unchanged.
    #' @param cost_fn Optional new false-negative cost; `NULL` leaves it
    #'   unchanged.
    #' @return The evaluator, invisibly.
    set_costs = function(cost_fp = NULL, cost_fn = NULL) {
      if (!is.null(cost_fp)) {
        checkmate::assert_number(
          cost_fp, lower = 0, finite = TRUE, .var.name = "cost_fp"
        )
        private$cost_fp_ <- cost_fp
      }
      if (!is.null(cost_fn)) {
        checkmate::assert_number(
          cost_fn, lower = 0, finite = TRUE, .var.name = "cost_fn"
        )
        private$cost_fn_ <- cost_fn
      }
      private$sweep_cache_ <- NULL
      invisible(self)
    },

    #' @description Print a compact summary: sample size, positive class
    #'   share, ROC-AUC / PR-AUC and the current cost weights.
    #' @param ... Unused.
    #' @return The evaluator, invisibly.
    print = function(...) {
      auc <- self$auc()
      n <- length(private$truth_)
      pos <- sum(private$truth_ == 1)
      cat("<CostEvaluator>\n")
      cat(sprintf(
        "  n = %d, positives = %d (%.1f%%)\n", n, pos, 100 * pos / n
      ))
      cat(sprintf(
        "  ROC-AUC = %.3f, PR-AUC = %.3f\n", auc$roc_auc, auc$pr_auc
      ))
      cat(sprintf(
        "  cost weights: cost_fp = %g, cost_fn = %g\n",
        private$cost_fp_, private$cost_fn_
      ))
      invisible(self)
    }
  ),
  private = list(
    truth_ = NULL,
    score_ = NULL,
    cost_fp_ = NULL,
    cost_fn_ = NULL,
    sweep_cache_ = NULL
  )
)
