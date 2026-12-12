# Finds the nearest non-missing neighbors of a target point in a 2D matrix

Finds the nearest non-missing neighbors of a target point in a 2D matrix

## Usage

``` r
nearest_pts(x, y, in_mat, neighbors = 4L, radius = 8L, ignore_zeros = TRUE)
```

## Arguments

- x:

  0-based row index of the point whose neighbors should be found within
  `in_mat`

- y:

  0-based column index of the point whose neighbors should be found
  within `in_mat`

- in_mat:

  a 2D matrix to search for neighbors of (`x`, `y`)

- neighbors:

  the number of closest non-NA neighboring values to return within
  `in_mat`

- radius:

  the radius around (`x`, `y`) to search. Default: 8.

- ignore_zeros:

  if TRUE, then zero is not a valid imputation value (since these are
  not data in NIfTIs)

## Value

A vector of `neighbors` closest neighboring values around (`x`, `y`)
