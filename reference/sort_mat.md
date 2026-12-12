# Sort Matrix by Column

Sorts a given matrix by a specific column while retain the elements in
each row.

## Usage

``` r
sort_mat(x, col)
```

## Arguments

- x:

  A `matrix` to sort

- col:

  A `int` that indicates the column the matrix should sort by.

## Value

The matrix sorted by values in the specified column.

## Details

This functions sorts a matrix based on one column, keeping the rows
together. Note that `col` should be a zero-based index of `x` (i.e.,
first column is 0).
