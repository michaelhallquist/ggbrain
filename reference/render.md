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

  Arguments passed to the render method. Use `guides = "collect"` (the
  default), `"keep"`, or `"auto"` as in
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html).

## Value

A visible `ggbrain_patchwork` object when given a plot, or a component
for a ggbrain addition chain when `x` is omitted.

## Details

Use
[`patchwork::plot_annotation()`](https://patchwork.data-imaginist.com/reference/plot_annotation.html)
for an overall title. In a rendered patchwork, `& theme(...)` styles
every panel and `+ theme(...)` styles only the last panel. To display or
save a plot without modifying it, use `print(p)` or
`ggplot2::ggsave("brain.pdf", plot = p)` directly.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
brain <- ggbrain() +
  images(c(underlay = t1)) +
  slices(c("x = 25%", "x = 75%")) +
  geom_brain("underlay")

figure <- render(brain)
figure + patchwork::plot_annotation(title = "Anatomy")

panels <- brain + render(guides = "keep")
panels & ggplot2::theme(legend.position = "bottom")
```
