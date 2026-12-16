#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <numeric>
#include <vector>

namespace {
// Indices are offsets into the foreground voxel list, in native array order.
struct Edge {
  int a, b;
};

class Forest {
  std::vector<int> parent;

public:
  std::vector<int> size, peak;
  explicit Forest(int n) : parent(n), size(n, 1), peak(n) {
    std::iota(parent.begin(), parent.end(), 0);
    peak = parent;
  }

  int root(int x) {
    while (x != parent[x]) {
      parent[x] = parent[parent[x]];
      x = parent[x];
    }
    return x;
  }

  int join(int a, int b, int winner) {
    if (size[a] < size[b]) std::swap(a, b);
    parent[b] = a;
    size[a] += size[b];
    peak[a] = winner;
    return a;
  }
};
}

// Return one representative foreground index per voxel. Only edges within
// a parent are present, including when opposite tails share a face.
// [[Rcpp::export]]
Rcpp::IntegerVector watershed_3d_cpp(const Rcpp::IntegerVector& labels,
                                     const Rcpp::NumericVector& values,
                                     const Rcpp::NumericMatrix& xyz,
                                     int nn, double min_prominence,
                                     double min_dist, int min_size) {
  const Rcpp::IntegerVector dims = labels.attr("dim");
  const int n = xyz.nrow();
  if (dims.size() != 3 || xyz.ncol() != 3 || values.size() != n ||
      nn < 1 || nn > 3 || min_size < 1) Rcpp::stop("Invalid watershed inputs");
  std::vector<int> index(labels.size(), -1), ids;
  ids.reserve(n);
  for (R_xlen_t v = 0; v < labels.size(); ++v) {
    if (labels[v] == NA_INTEGER) continue;
    if (labels[v] <= 0 || labels[v] > labels.size()) Rcpp::stop("Invalid parent index");
    index[v] = ids.size();
    ids.push_back(labels[v]);
  }
  if (ids.size() != static_cast<size_t>(n)) Rcpp::stop("Inconsistent foreground size");
  if (!n) return Rcpp::IntegerVector(0);

  const int ni = dims[0], nj = dims[1], nk = dims[2];
  std::vector<Edge> edges;
  for (R_xlen_t v = 0; v < labels.size(); ++v) {
    if (index[v] < 0) continue;
    const int i = v % ni, j = (v / ni) % nj, k = v / ni / nj;
    // Half-neighborhood so each undirected edge occurs exactly once.
    for (int dk = 0; dk <= 1; ++dk) {
      for (int dj = -1; dj <= 1; ++dj) {
        for (int di = -1; di <= 1; ++di) {
          if (!dk && (dj < 0 || (!dj && di <= 0))) continue;
          if (std::abs(di) + std::abs(dj) + dk > nn ||
              i + di < 0 || i + di >= ni || j + dj < 0 || j + dj >= nj || k + dk >= nk) continue;
          const R_xlen_t w = v + di + ni * (dj + static_cast<R_xlen_t>(nj) * dk);
          if (labels[v] == labels[w]) edges.push_back({index[v], index[w]});
        }
      }
    }
  }
  const auto stronger = [&](int a, int b) {
    return values[a] != values[b] ? values[a] > values[b] : a < b;
  };
  const auto level = [&](Edge e) { return std::min(values[e.a], values[e.b]); };
  std::sort(edges.begin(), edges.end(), [&](Edge x, Edge y) {
    if (level(x) != level(y)) return level(x) > level(y);
    const double hx = std::max(values[x.a], values[x.b]);
    const double hy = std::max(values[y.a], values[y.b]);
    if (hx != hy) return hx > hy;
    return x.a != y.a ? x.a < y.a : x.b < y.b;
  });
  Rcpp::checkUserInterrupt();

  // Descending superlevel sets. A peak dies at the first saddle linking it
  // to a stronger peak. Zero-drop candidates (including plateau ties) vanish.
  std::vector<int> candidates;
  {
    Forest tree(n);
    for (Edge e : edges) {
      int a = tree.root(e.a), b = tree.root(e.b);
      if (a == b) continue;
      if (stronger(tree.peak[b], tree.peak[a])) std::swap(a, b);
      const double drop = values[tree.peak[b]] - level(e);
      if (drop > 0 && drop >= min_prominence) candidates.push_back(tree.peak[b]);
      tree.join(a, b, tree.peak[a]);
    }
    for (int i = 0; i < n; ++i) {
      if (tree.root(i) == i) candidates.push_back(tree.peak[i]);
    }
  }

  // Keep the strongest candidate first within each physical neighborhood.
  std::sort(candidates.begin(), candidates.end(), stronger);
  std::vector<std::vector<int>> selected(*std::max_element(ids.begin(), ids.end()) + 1);
  Forest basins(n);
  std::fill(basins.peak.begin(), basins.peak.end(), -1);
  for (int p : candidates) {
    auto& kept = selected[ids[p]];
    if (min_dist > 0 && std::any_of(kept.begin(), kept.end(), [&](int q) {
      double d2 = 0;
      for (int axis = 0; axis < 3; ++axis) {
        const double delta = xyz(p, axis) - xyz(q, axis);
        d2 += delta * delta;
      }
      return d2 < min_dist * min_dist;
    })) continue;
    kept.push_back(p);
    basins.peak[p] = p;
  }

  // Marker-controlled maximum spanning forest, then join undersized
  // neighbors across their strongest remaining boundaries. Never drop voxels.
  for (int pass = 0; pass < (min_size > 1 ? 2 : 1); ++pass) {
    Rcpp::checkUserInterrupt();
    for (Edge e : edges) {
      const int a = basins.root(e.a), b = basins.root(e.b);
      if (a == b) continue;
      const int x = basins.peak[a], y = basins.peak[b];
      if (!pass && x >= 0 && y >= 0) continue;
      if (pass && basins.size[a] >= min_size && basins.size[b] >= min_size) continue;
      const int winner = x < 0 ? y : (y < 0 || stronger(x, y) ? x : y);
      basins.join(a, b, winner);
    }
  }
  Rcpp::IntegerVector result(n);
  for (int i = 0; i < n; ++i) {
    const int p = basins.peak[basins.root(i)];
    if (p < 0) Rcpp::stop("Each parent component must be connected under the selected connectivity");
    result[i] = p + 1;
  }
  return result;
}
