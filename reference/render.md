# Render a ggbrain plot for use with ggplot2 and patchwork

Both `render(p)` and `p + render()` return a visible patchwork. A single
specification produces one ggplot per slice. In a
[composition](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md),
each complete montage occupies one position with its own annotations and
legends. To edit individual slices, render the original specification.
Assign the result to use it later without displaying it.

## Usage

``` r
render(x, ...)

# S3 method for class 'ggbrain_composition'
render(x, guides = NULL, ...)

# S3 method for class 'ggbrain_built'
render(x, guides = NULL, ...)
```

## Arguments

- x:

  A ggbrain specification, a
  [`ggbrain_build()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
  result, or a composition. Omit `x` to use `+ render()`.

- ...:

  Set `guides` to `"collect"`, `"keep"` or `"auto"` to override
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)
  for this rendering only. By default each montage collects its
  duplicate legends. On a composition, `guides = "collect"` lifts and
  deduplicates matching legends across composed montages unless a child
  sets `plot_layout(guides = "keep")`.

- guides:

  Optional legend override for the outer layout (`"collect"`, `"keep"`,
  or `"auto"`).

## Value

A visible `ggbrain_patchwork` object when given a plot, or a component
for a ggbrain addition chain when `x` is omitted.

## Details

Add figure labels, themes, layouts and annotations directly to
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md).
After rendering a single montage, `+ labs(title = ...)` and
`+ theme(...)` affect only the last panel. Use
[`patchwork::plot_annotation()`](https://patchwork.data-imaginist.com/reference/plot_annotation.html)
for a figure title. Apply shared themes to a composition with `&` before
rendering, while its individual plots are still accessible. To display
or save it, use `print(p)` or `ggplot2::ggsave("brain.pdf", plot = p)`
directly.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
brain <- ggbrain() +
  images(c(underlay = t1)) +
  slices(c("x = 25%", "x = 75%")) +
  geom_brain("underlay")

figure <- render(brain)
figure[[1]] + ggplot2::labs(title = "Left hemisphere")

brain + render(guides = "keep")
```
