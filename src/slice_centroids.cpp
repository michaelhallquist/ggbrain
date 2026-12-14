#include <Rcpp.h>
#include <map>

namespace {
struct PixelSums {
  double row = 0;
  double column = 0;
  double count = 0;
};

// Preserve the input ID type, including integer slices without padding.
template <int RTYPE>
SEXP centroids(const Rcpp::Matrix<RTYPE>& slice, int slice_index) {
  // An ordered map handles sparse IDs and emits rows in atlas value order.
  std::map<double, PixelSums> regions;
  for (int col = 0; col < slice.ncol(); ++col) {
    for (int row = 0; row < slice.nrow(); ++row) {
      const auto id = slice(row, col);
      if (id == 0 || Rcpp::Vector<RTYPE>::is_na(id)) continue;
      PixelSums& sums = regions[id];
      sums.row += row + 1;
      sums.column += col + 1;
      sums.count += 1;
    }
  }
  if (regions.empty()) return R_NilValue;

  const R_xlen_t size = regions.size();
  Rcpp::NumericVector dim1(size), dim2(size), n(size);
  Rcpp::Vector<RTYPE> value(size);
  R_xlen_t i = 0;
  for (const auto& region : regions) {
    const PixelSums& sums = region.second;
    dim1[i] = sums.row / sums.count;
    dim2[i] = sums.column / sums.count;
    n[i] = sums.count;
    value[i] = region.first;
    ++i;
  }

  return Rcpp::DataFrame::create(
    Rcpp::Named("dim1") = dim1, Rcpp::Named("dim2") = dim2,
    Rcpp::Named("n") = n, Rcpp::Named("value") = value,
    Rcpp::Named("slice_index") = Rcpp::IntegerVector(size, slice_index)
  );
}
}

// [[Rcpp::export]]
SEXP slice_centroids_cpp(SEXP slice, int slice_index) {
  switch (TYPEOF(slice)) {
  case INTSXP:
    return centroids(Rcpp::IntegerMatrix(slice), slice_index);
  case LGLSXP:
    return centroids(Rcpp::LogicalMatrix(slice), slice_index);
  default:
    return centroids(Rcpp::NumericMatrix(slice), slice_index);
  }
}
