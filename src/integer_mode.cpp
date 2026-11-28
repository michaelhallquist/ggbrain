#include "ggbrain.h"

//' Finds the mode of an integer vector
//' @name integer_mode
//' @param v a vector of integers
//' @param demote_zeros if TRUE, zero will not be allowed to be the mode
//' 
//' @return An integer representing the mode of the vector. If multiple modes are found, then the lowest-valued mode
//'   is returned
//' @keywords internal

// [[Rcpp::depends(RcppArmadillo)]]
// [[Rcpp::export]]

int integer_mode(arma::ivec v, bool demote_zeros) {
  if (v.n_elem == 0) {
    return NA_INTEGER;
  }

  v = arma::sort(v); // sort vector to allow for grouped counting
  int mode = v[0];
  bool has_mode = false;
  arma::uword largest_count = 0;

  arma::uword j = 0;
  while (j < v.n_elem) {
    int number = v[j];
    arma::uword start = j;

    // grouped loop over all values of this number
    while (j < v.n_elem && v[j] == number) { j++; }

    arma::uword this_count = j - start;

    if (demote_zeros && number == 0) {
      continue;
    }

    if (!has_mode || this_count > largest_count) {
      mode = number;
      largest_count = this_count;
      has_mode = true;
    }
  }

  if (!has_mode) {
    return 0; // all elements were 0
  }

  return mode;
}


/*** R
integer_mode(c(1:10000, 5, 50, 10, 100, 50))
microbenchmark(integer_mode(c(1:10000, 10, 100)))
*/


