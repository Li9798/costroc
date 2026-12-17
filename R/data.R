#' Simulated anomaly scores for imbalanced binary classification
#'
#' A synthetic data set with 2,000 observations and 5% positive cases,
#' intended for demonstrating cost-sensitive threshold selection and ROC/PR
#' diagnostics.
#'
#' @format A data frame with 2,000 rows and 2 variables:
#' \describe{
#'   \item{truth}{Integer. True binary label, 1 = positive, 0 = negative.}
#'   \item{score}{Numeric. Anomaly score in the closed interval 0 to 1;
#'     higher values indicate stronger evidence for the positive class.}
#' }
#' @source Simulated with a fixed random seed (20240601); see
#'   `data-raw/anomaly_scores.R`.
"anomaly_scores"
