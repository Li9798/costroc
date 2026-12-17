## code to prepare `anomaly_scores` dataset goes here

set.seed(20240601)

n <- 2000L
n_pos <- round(0.05 * n)
n_neg <- n - n_pos

truth <- c(rep(1L, n_pos), rep(0L, n_neg))

# Positive cases get higher scores on average; negatives lower.
score <- c(
  stats::rbeta(n_pos, shape1 = 5, shape2 = 2),
  stats::rbeta(n_neg, shape1 = 2, shape2 = 6)
)

# Shuffle rows so the data are not ordered by class.
ord <- sample.int(n)

anomaly_scores <- data.frame(
  truth = truth[ord],
  score = round(score[ord], 6)
)

usethis::use_data(anomaly_scores, overwrite = TRUE)
