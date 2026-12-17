#include <Rcpp.h>

#include <algorithm>
#include <vector>

using namespace Rcpp;

// Threshold sweep kernel for already-validated, NA-free inputs.
// R layer (.validate_inputs) is responsible for checking truth, score and
// cost weights; this function only scans the sorted scores.
//
// [[Rcpp::export]]
DataFrame sweep_cpp(NumericVector truth, NumericVector score,
                    double cost_fp, double cost_fn) {
  const int n = truth.size();

  // Sort an index array (0..n-1) by score descending instead of moving the
  // data columns around. Keeping the key next to its index avoids indirect
  // random lookups in the comparator during std::sort (O(n log n)). Ties
  // need no tolerance: equal original doubles are merged into one threshold
  // group below.
  struct ScoreIndex {
    double score;
    int index;
  };

  std::vector<ScoreIndex> idx(n);
  for (int i = 0; i < n; ++i) {
    idx[i] = {score[i], i};
  }
  std::sort(idx.begin(), idx.end(), [](const ScoreIndex& a, const ScoreIndex& b) {
    return a.score > b.score;
  });

  // Counts are kept as double (not 32-bit int) so that 2 * tp + fp + fn cannot
  // overflow for very large samples.
  double n_pos = 0.0;
  for (int i = 0; i < n; ++i) {
    if (truth[i] == 1.0) {
      n_pos += 1.0;
    }
  }
  const double n_neg = static_cast<double>(n) - n_pos;

  // Number of tie groups in the sorted scores; one row per distinct score.
  int groups = 0;
  for (int i = 0; i < n; ++i) {
    if (i == 0 || idx[i].score != idx[i - 1].score) {
      ++groups;
    }
  }

  // Anchor row (threshold = Inf) plus one row per distinct score.
  const int m = groups + 1;

  NumericVector threshold(m);
  NumericVector tp(m), fp(m), fn(m), tn(m);
  NumericVector tpr(m), fpr(m), precision(m), recall(m), f1(m), cost(m);

  // Row 0: all-negative anchor, nothing predicted positive.
  threshold[0] = R_PosInf;
  tp[0] = 0.0;
  fp[0] = 0.0;
  fn[0] = n_pos;
  tn[0] = n_neg;
  tpr[0] = 0.0;
  fpr[0] = 0.0;
  precision[0] = NA_REAL;
  recall[0] = 0.0;
  f1[0] = 0.0;
  cost[0] = cost_fn * n_pos;

  double cum_tp = 0.0;
  double cum_fp = 0.0;
  int row = 1;

  // Single pass over the sorted indices. Only at the end of a tie group
  // (last element, or current score differs from the next one) are the
  // accumulated tp/fp counts written out.
  for (int i = 0; i < n; ++i) {
    const int j = idx[i].index;
    if (truth[j] == 1.0) {
      cum_tp += 1.0;
    } else {
      cum_fp += 1.0;
    }

    const bool end_of_group =
      (i == n - 1) || (idx[i].score != idx[i + 1].score);

    if (end_of_group) {
      const double cur_tp = cum_tp;
      const double cur_fp = cum_fp;
      const double cur_fn = n_pos - cur_tp;
      const double cur_tn = n_neg - cur_fp;

      threshold[row] = idx[i].score;
      tp[row] = cur_tp;
      fp[row] = cur_fp;
      fn[row] = cur_fn;
      tn[row] = cur_tn;

      const double cur_tpr = cur_tp / n_pos;
      const double cur_fpr = cur_fp / n_neg;
      tpr[row] = cur_tpr;
      fpr[row] = cur_fpr;
      recall[row] = cur_tpr;

      const double denom = cur_tp + cur_fp;
      precision[row] = (denom > 0.0) ? cur_tp / denom : NA_REAL;

      const double f1_denom = 2.0 * cur_tp + cur_fp + cur_fn;
      f1[row] = (f1_denom > 0.0) ? 2.0 * cur_tp / f1_denom : NA_REAL;

      cost[row] = cost_fp * cur_fp + cost_fn * cur_fn;

      ++row;
    }
  }

  return DataFrame::create(
    Named("threshold") = threshold,
    Named("tp") = tp,
    Named("fp") = fp,
    Named("fn") = fn,
    Named("tn") = tn,
    Named("tpr") = tpr,
    Named("fpr") = fpr,
    Named("precision") = precision,
    Named("recall") = recall,
    Named("f1") = f1,
    Named("cost") = cost
  );
}
