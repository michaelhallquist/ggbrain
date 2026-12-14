# Render a ggbrain plot for use with ggplot2 and patchwork

Both `render(p)` and `p + render()` return a visible patchwork
containing one ggplot per slice. Assign the result to use it later
without displaying it. The original specification stays available for
more ggbrain layers.

## Usage

``` r
render(x, ...)
```

## Arguments

- x:

  A ggbrain specification. Omit `x` to use `+ render()`.

- ...:

  Set `guides` to `"collect"`, `"keep"` or `"auto"` to override
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)
  for this rendering only. With neither option set, duplicate legends
  are collected.

## Value

A visible `ggbrain_patchwork` object when given a plot, or a component
for a ggbrain addition chain when `x` is omitted.

## Details

Add figure labels, themes, layouts and annotations directly to
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md).
After rendering, `+ labs(title = ...)` and `+ theme(...)` affect only
the last panel. Use
[`patchwork::plot_annotation()`](https://patchwork.data-imaginist.com/reference/plot_annotation.html)
for a figure title and `& theme(...)` to style all panels. To display or
save the specification, use `print(p)` or
`ggplot2::ggsave("brain.pdf", plot = p)` directly.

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
