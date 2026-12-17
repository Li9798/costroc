#' Validate binary truth and anomaly scores
#'
#' Internal helper shared by every user-facing function. Checks that `truth`
#' and `score` are numeric vectors of the same length, that `truth` only takes
#' the values 0 and 1 and contains both classes, that `score` lies in `[0, 1]`,
#' and applies the requested missing-value policy.
#'
#' @param truth Numeric vector of 0/1 labels.
#' @param score Numeric vector of scores in `[0, 1]`.
#' @param na_rm Logical scalar. If `TRUE` (default), observations whose truth
#'   or score is missing are dropped pairwise. If `FALSE`, any missing value
#'   is an error.
#' @return A list with the validated vectors `truth` and `score`.
#' @keywords internal
#' @noRd
.validate_inputs <- function(truth, score, na_rm = TRUE) {
  checkmate::assert_flag(na_rm)
  checkmate::assert_numeric(
    truth, any.missing = TRUE, finite = TRUE, lower = 0, upper = 1,
    .var.name = "truth"
  )
  checkmate::assert_numeric(
    score, any.missing = TRUE, finite = TRUE, lower = 0, upper = 1,
    .var.name = "score"
  )
  checkmate::assert_true(
    length(truth) == length(score),
    .var.name = "truth and score must have the same length"
  )

  ok <- !is.na(truth) & !is.na(score)
  if (!na_rm && !all(ok)) {
    stop(
      "Missing values are present in truth or score; remove them or use na_rm = TRUE.",
      call. = FALSE
    )
  }

  truth <- truth[ok]
  score <- score[ok]

  if (length(truth) == 0L) {
    stop("No complete observations remain after removing missing values.", call. = FALSE)
  }
  checkmate::assert_subset(truth, c(0, 1), .var.name = "truth")
  checkmate::assert_true(
    all(c(0, 1) %in% truth),
    .var.name = "truth must contain both classes 0 and 1"
  )

  list(truth = truth, score = score)
}

#' Validate cost weights
#'
#' @param cost_fp Cost of a false positive.
#' @param cost_fn Cost of a false negative.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
.validate_costs <- function(cost_fp, cost_fn) {
  checkmate::assert_number(cost_fp, lower = 0, finite = TRUE, .var.name = "cost_fp")
  checkmate::assert_number(cost_fn, lower = 0, finite = TRUE, .var.name = "cost_fn")
  invisible(NULL)
}
