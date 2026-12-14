# Add layers and figure settings to a ggbrain specification

Add layers and figure settings to a ggbrain specification

## Usage

``` r
# S3 method for class 'ggb'
o1 + o2
```

## Arguments

- o1:

  A ggbrain specification.

- o2:

  A ggbrain component, a ggplot2 theme, figure labels, a patchwork
  layout or a patchwork annotation. See
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  for precedence and examples.

## Value

A new specification, or a patchwork when adding
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).
