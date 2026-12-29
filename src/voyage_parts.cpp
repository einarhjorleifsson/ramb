#include <Rcpp.h>
using namespace Rcpp;

// The most likely sequence of states (Viterbi). E: log-likelihood by ping and state; gap: which transition matrix leads to
// a ping, counted from 0; P: log transition matrices; first: the ping opens a voyage; start: log weight of opening in a state
// [[Rcpp::export]]
IntegerVector voyage_path_cpp(NumericMatrix E, IntegerVector gap, List P, LogicalVector first, NumericVector start) {
  int n = E.nrow(), K = E.ncol();
  IntegerMatrix from(n, K);
  NumericMatrix D(n, K);
  IntegerVector out(n);
  std::vector<NumericMatrix> T;
  for (int i = 0; i < P.size(); i++) T.push_back(as<NumericMatrix>(P[i]));
  for (int i = 0; i < n; i++) {
    for (int k = 0; k < K; k++) {
      if (first[i]) { D(i, k) = start[k] + E(i, k); continue; }
      double best = -1e300;
      int w = 0;
      for (int j = 0; j < K; j++) {
        double v = D(i - 1, j) + T[gap[i]](j, k);
        if (v > best) { best = v; w = j; }
      }
      D(i, k) = best + E(i, k);
      from(i, k) = w;
    }
  }
  for (int i = n - 1; i >= 0; i--) {
    if (i == n - 1 || first[i + 1]) out[i] = which_max(D(i, _));
    else out[i] = from(i + 1, out[i + 1]);
  }
  return out;
}

// How likely each voyage's track is (log), over every sequence of parts it could have had
// [[Rcpp::export]]
NumericVector voyage_likelihood_cpp(NumericMatrix E, IntegerVector gap, List P, LogicalVector first, NumericVector start) {
  int n = E.nrow(), K = E.ncol();
  std::vector<std::vector<double>> T(P.size(), std::vector<double>(K * K));
  for (int g = 0; g < P.size(); g++) {
    NumericMatrix M = P[g];
    for (int j = 0; j < K; j++) for (int k = 0; k < K; k++) T[g][k * K + j] = std::exp(M(j, k));
  }
  std::vector<double> out, before(K), now(K), open(K);
  double all = 0;
  for (int k = 0; k < K; k++) all += std::exp(start[k]);
  for (int k = 0; k < K; k++) open[k] = std::exp(start[k]) / all;
  for (int i = 0; i < n; i++) {
    if (first[i]) {
      out.push_back(0);
      now = open;
    } else {
      const std::vector<double>& M = T[gap[i]];
      for (int k = 0; k < K; k++) {
        double v = 0;
        for (int j = 0; j < K; j++) v += before[j] * M[k * K + j];
        now[k] = v;
      }
    }
    // scaled at every ping, so that a long voyage does not run out of digits
    double top = -1e300, sum = 0;
    for (int k = 0; k < K; k++) top = std::max(top, E(i, k));
    for (int k = 0; k < K; k++) { now[k] *= std::exp(E(i, k) - top); sum += now[k]; }
    out.back() += std::log(sum) + top;
    for (int k = 0; k < K; k++) before[k] = now[k] / sum;
  }
  return wrap(out);
}

// How nearly the track closes on itself around each ping: the least distance between two pings, 8 to 45 minutes apart with
// this one between them, over the ground covered from one to the other (a kilometre or more). 1 where it does not close
// [[Rcpp::export]]
NumericVector voyage_closing_cpp(NumericVector e, NumericVector x, NumericVector y, IntegerVector voyage) {
  int n = e.size();
  NumericVector out(n, 1.0);
  std::vector<double> ground(n, 0.0);
  for (int i = 1; i < n; i++) ground[i] = ground[i - 1] + std::hypot(x[i] - x[i - 1], y[i] - y[i - 1]);
  for (int i = 0; i < n; i++) {
    for (int j = i + 2; j < n && voyage[j] == voyage[i] && e[j] - e[i] <= 2700; j++) {
      double g = ground[j] - ground[i];
      if (e[j] - e[i] < 480 || g < 1000) continue;
      double c = std::hypot(x[j] - x[i], y[j] - y[i]) / g;
      if (c < .6) for (int k = i; k <= j; k++) if (c < out[k]) out[k] = c;
    }
  }
  return out;
}
