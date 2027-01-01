#include <Rcpp.h>
#include <algorithm>
#include <unordered_map>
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

// Whether the vessel was within m metres of each ping (e, x, y) `after` to `before` seconds earlier: be, bx, by are the places
// it was at, in order of time. The places are looked up by squares of m metres
// [[Rcpp::export]]
LogicalVector voyage_ran_before_cpp(NumericVector e, NumericVector x, NumericVector y, NumericVector be, NumericVector bx,
                                    NumericVector by, double m, double after, double before) {
  int n = e.size();
  LogicalVector out(n);
  std::unordered_map<long long, std::vector<int>> squares;
  auto square = [](long long i, long long j) { return i * 4000000LL + j; };
  for (int j = 0; j < be.size(); j++) {
    squares[square((long long)std::floor(bx[j] / m), (long long)std::floor(by[j] / m))].push_back(j);
  }
  for (int i = 0; i < n; i++) {
    long long cx = std::floor(x[i] / m), cy = std::floor(y[i] / m);
    double from = e[i] - before, to = e[i] - after;
    bool found = false;
    for (int p = -1; p <= 1 && !found; p++) {
      for (int q = -1; q <= 1 && !found; q++) {
        auto it = squares.find(square(cx + p, cy + q));
        if (it == squares.end()) continue;
        const std::vector<int>& v = it->second;
        auto s = std::lower_bound(v.begin(), v.end(), from, [&](int a, double t) { return be[a] < t; });
        for (; s != v.end() && be[*s] <= to; ++s) {
          double dx = x[i] - bx[*s], dy = y[i] - by[*s];
          if (dx * dx + dy * dy <= m * m) { found = true; break; }
        }
      }
    }
    out[i] = found;
  }
  return out;
}

// How much the track turns at each ping, degrees from 0 to 180: the way made good from the last ping `tau` seconds or more
// before it, against that to the first ping `tau` seconds or more after it, or else the voyage's own end. NA at the two
// ends, and where either way is shorter than `least` metres (no course to speak of) or longer than `most` seconds
// [[Rcpp::export]]
NumericVector voyage_turn_cpp(NumericVector e, NumericVector x, NumericVector y, IntegerVector voyage, double tau,
                              double least, double most) {
  int n = e.size(), a = 0, b = 0;
  NumericVector out(n, NA_REAL);
  for (int i = 0; i < n; i++) {
    while (a < i && (voyage[a] != voyage[i] || (a + 1 < i && e[a + 1] <= e[i] - tau))) a++;
    b = std::max(b, i);
    while (b + 1 < n && voyage[b + 1] == voyage[i] && (b == i || e[b] < e[i] + tau)) b++;
    if (a == i || b == i || e[i] - e[a] > most || e[b] - e[i] > most) continue;
    double x1 = x[i] - x[a], y1 = y[i] - y[a], x2 = x[b] - x[i], y2 = y[b] - y[i];
    if (std::hypot(x1, y1) < least || std::hypot(x2, y2) < least) continue;
    out[i] = std::fabs(std::atan2(x1 * y2 - y1 * x2, x1 * x2 + y1 * y2)) * 180 / M_PI;
  }
  return out;
}
