#include "ggbrain.h"

//' This function finds holes by flood filling TRUE into a 2D binary image, starting from the edge
//'
//' @name fill_from_edge
//' @param im A boolean matrix representing a binary image
//' @param nedges An integer specifying how many starting points along the edge to use for
//'   filling TRUE. The starts are northwest (1), southwest (2), southeast (3), and northeast (4).
//'   The compute time increases with the number of starts.
//' @return A logical matrix of the same size as \code{im} with exterior \code{FALSE} pixels flood-filled to \code{TRUE}
//'
//' @details This is an internal function used by geom_outline to clean up outlines
//' @author Michael Hallquist
//' @keywords internal
// [[Rcpp::export]]
LogicalMatrix fill_from_edge(LogicalMatrix im, int nedges=2) {
  LogicalMatrix out = Rcpp::clone(im);
  int r = out.nrow();
  int c = out.ncol();
  if (r == 0 || c == 0 || nedges <= 0) {
    return out;
  }

  // Seed flood fill along entire edges rather than only corners so background
  // pockets touching a cropped border are not misclassified as interior holes.
  // Edge 1: top (north)
  for (int j = 0; j < c; j++) {
    if (out(0, j) != TRUE) flood_fill(out, 0, j, r, c);
  }
  // Edge 2: left (west)
  if (nedges > 1) {
    for (int i = 0; i < r; i++) {
      if (out(i, 0) != TRUE) flood_fill(out, i, 0, r, c);
    }
  }
  // Edge 3: bottom (south)
  if (nedges > 2) {
    for (int j = 0; j < c; j++) {
      if (out(r - 1, j) != TRUE) flood_fill(out, r - 1, j, r, c);
    }
  }
  // Edge 4: right (east)
  if (nedges > 3) {
    for (int i = 0; i < r; i++) {
      if (out(i, c - 1) != TRUE) flood_fill(out, i, c - 1, r, c);
    }
  }

  return out;
}

/*** R
x <- matrix(rbinom(10000, size = 1, 0.5), nrow=100, ncol=100)
x[1,1] = 0
res <- fill_from_edge(x)
dim(res)
summary(as.vector(res))
*/

