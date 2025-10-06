#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
List greedy_knapsack_cpp(NumericVector v, NumericVector w, double W) {
  int n = v.size();
  if (w.size() != n) stop("v and w must have same length.");

  // Prepare indices and ratios
  std::vector<int> idx(n);
  std::vector<double> ratio(n);
  idx.reserve(n);
  for (int i = 0; i < n; ++i) {
    idx[i] = i;                      // 0-based indices
    ratio[i] = v[i] / w[i];
  }

  // Sort indices by descending ratio (stable not required, but deterministic helps)
  std::sort(idx.begin(), idx.end(), [&](int a, int b){
    if (ratio[a] == ratio[b]) return a < b;   // tie-break by original order
    return ratio[a] > ratio[b];
  });

  double total_w = 0.0;
  double total_v = 0.0;
  std::vector<int> chosen;
  chosen.reserve(n);

  for (int k = 0; k < n; ++k) {
    int j = idx[k];
    double wj = w[j];
    if (total_w + wj <= W) {
      total_w += wj;
      total_v += v[j];
      chosen.push_back(j);
    }
  }

  // Best single item that fits
  int best_single_idx = -1;
  double best_single_val = 0.0;
  for (int i = 0; i < n; ++i) {
    if (w[i] <= W && v[i] > best_single_val) {
      best_single_val = v[i];
      best_single_idx = i;
    }
  }

  // Choose better of greedy set vs best single
  if (best_single_val > total_v) {
    IntegerVector elements = IntegerVector::create(best_single_idx + 1); // 1-based
    return List::create(
      _["value"] = best_single_val,
      _["elements"] = elements
    );
  } else {
    // Sort selected indices ascending for deterministic output
    std::sort(chosen.begin(), chosen.end());
    IntegerVector elements(chosen.size());
    for (size_t t = 0; t < chosen.size(); ++t) elements[t] = chosen[t] + 1; // 1-based
    return List::create(
      _["value"] = total_v,
      _["elements"] = elements
    );
  }
}
