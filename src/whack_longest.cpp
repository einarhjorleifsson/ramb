// whack_longest.cpp — the engine of rb_flag_ping_impossible(method = "longest"): of one vessel's pings, the most that
// one vessel could have sailed (fishycode decision 414, study 2026-12-24-track-through-ramb).
//
// A leg is possible when its length is no more than ms_max times the time between, a leg taken to last min_dt at least.
// A track is a chain of pings with every leg possible. For each ping i, in time order, f[i] is the number of pings in
// the longest track that ends in it: one more than the largest f among the pings that can reach it. The longest track
// of the vessel is read back from the ping with the largest f. Of tracks as long, the one that sails the shorter way.
//
// Looking at every earlier ping would take the square of their number. The tracks are held as branches instead, each a
// run of pings linked one to the next, a new one starting where a ping joins a track elsewhere than at its end. Two
// facts make it quick: along a branch, a ping that can be reached from one can be reached from all before it, so the
// last that reaches is found by halving; and the branches are held by the f of their ends, so the search stops at the
// first whose end is too low to do better. On a clean track that is the first look. (The floor min_dt bends the first
// fact within a minute or so: a track is then possible as always, and may be a ping short of the longest.)
#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <vector>
using namespace Rcpp;

namespace {
// Haversine, R = 6,371,000 m — the rb_calc_distance() sphere (R/track.R is the reference of record)
inline double hav(double lon1, double lat1, double lon2, double lat2) {
  const double k = M_PI / 180.0;
  const double a = std::sin((lat2 - lat1) * k / 2), b = std::sin((lon2 - lon1) * k / 2);
  double s = std::sqrt(a * a + std::cos(lat1 * k) * std::cos(lat2 * k) * b * b);
  if (s > 1.0) s = 1.0;
  return 2 * 6371000.0 * std::asin(s);
}
}  // namespace

// vid (whole numbers), time (s), lon, lat: sorted by vid and time, nothing missing. TRUE: on the vessel's longest track.
// [[Rcpp::export]]
LogicalVector whack_longest_cpp(IntegerVector vid, NumericVector time, NumericVector lon, NumericVector lat,
                                double ms_max, double min_dt) {
  const int n = vid.size();
  LogicalVector keep(n, false);
  std::vector<int> f(n), from(n);
  std::vector<double> way(n);
  auto ok = [&](int j, int i) {
    return hav(lon[j], lat[j], lon[i], lat[i]) <= ms_max * std::max(time[i] - time[j], min_dt);
  };
  for (int a = 0; a < n;) {
    int z = a;
    while (z < n && vid[z] == vid[a]) z++;
    std::vector<std::vector<int>> branch;
    std::vector<int> by_end;  // the branches, the one whose end has the largest f first
    auto end_f = [&](int o) { return f[branch[by_end[o]].back()]; };
    for (int i = a; i < z; i++) {
      if (((i - a) & 65535) == 0) checkUserInterrupt();
      f[i] = 1;
      way[i] = 0;
      from[i] = -1;
      int joins = -1;  // the place in by_end of the branch whose end is from[i], or -1
      for (int o = 0; o < (int)by_end.size() && end_f(o) + 1 >= f[i]; o++) {
        const std::vector<int>& b = branch[by_end[o]];
        int j = -1;
        if (ok(b.back(), i)) {
          j = b.back();
        } else if (b.size() > 1 && ok(b[0], i)) {
          int lo = 0, hi = (int)b.size() - 1;
          while (hi - lo > 1) {
            const int mid = (lo + hi) / 2;
            if (ok(b[mid], i)) lo = mid; else hi = mid;
          }
          j = b[lo];
        }
        if (j < 0) continue;
        const double w = way[j] + hav(lon[j], lat[j], lon[i], lat[i]);
        if (f[j] + 1 > f[i] || (f[j] + 1 == f[i] && w < way[i])) {
          f[i] = f[j] + 1;
          way[i] = w;
          from[i] = j;
          joins = j == b.back() ? o : -1;
        }
      }
      int o = joins;
      if (o >= 0) {
        branch[by_end[o]].push_back(i);
      } else {
        branch.push_back(std::vector<int>(1, i));
        by_end.push_back((int)branch.size() - 1);
        o = (int)by_end.size() - 1;
      }
      for (; o > 0 && end_f(o - 1) < f[i]; o--) std::swap(by_end[o], by_end[o - 1]);
    }
    int e = -1;
    for (int o = 0; o < (int)by_end.size(); o++) {
      const int h = branch[by_end[o]].back();
      if (e < 0 || f[h] > f[e] || (f[h] == f[e] && way[h] < way[e])) e = h;
    }
    for (; e >= 0; e = from[e]) keep[e] = true;
    a = z;
  }
  return keep;
}
