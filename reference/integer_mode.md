# Finds the mode of an integer vector

Finds the mode of an integer vector

## Usage

``` r
integer_mode(v, demote_zeros)
```

## Arguments

- v:

  a vector of integers

- demote_zeros:

  if TRUE, zero will not be allowed to be the mode

## Value

An integer representing the mode of the vector. If multiple modes are
found, then the lowest-valued mode is returned
