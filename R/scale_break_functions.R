#' breaks function to encourage integer-valued breaks, based on input from pretty
#' @param n number of breaks (default = 5)
#' @param ... Additional arguments passed to the pretty() function
#' @details Code from here: https://joshuacook.netlify.app/post/integer-values-ggplot-axis/
#' @return a function for generating integer-valued breaks on a continuous scale
#' @export
integer_breaks <- function(n = 5, ...) {
  fxn <- function(x) {
    if (is.null(x) || !any(is.finite(x))) return(numeric(0))
    breaks <- unique(floor(pretty(x[is.finite(x)], n, ...)))
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
  return(fxn)
}

#' breaks function for including min + max with labels, and a few unlabeled ticks in between
#' @param n number of breaks added within the min-max range
#' @param digits number of decimal places to display
#' @return a function for generating breaks on a continuous scale with the min and max labeled
#' @export
range_breaks <- function(n=3, digits=2) {
  checkmate::assert_count(n)
  checkmate::assert_count(digits)
  fxn <- function(x) {
    if (is.null(x) || all(is.na(x)) || all(is.infinite(x))) {
      breaks <- logical(0) # no breaks
    } else {
      mn <- min(x, na.rm = TRUE)
      mx <- max(x, na.rm = TRUE)
      if (mn == mx) {
        breaks <- mn
        names(breaks) <- as.character(round(mn, digits))
      } else {
        breaks <- seq(from = mn, to = mx, length.out = n + 2L)
        bnames <- as.character(round(breaks, digits)) # for formatting, don't display so many digits
        if (length(bnames) > 2L) {
          bnames[2L:(length(bnames) - 1L)] <- "" # don't label interior breaks
        }
        names(breaks) <- bnames
      }
    }
    return(breaks)
  }
  return(fxn)
}
