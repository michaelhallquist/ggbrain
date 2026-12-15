# Compose complete ggbrain figures

Use `a | b` for a row or `a / b` for a column. Parenthesize a
composition before adding settings, since `+` binds more tightly than
`|`. Both operands can be ggbrain figures or compositions. An ordinary
ggplot can also appear on either side. Each montage keeps its own slice
layout, labels and legends.

## Usage

``` r
# S3 method for class 'ggb'
e1 | e2

# S3 method for class 'ggb'
e1/e2

# S3 method for class 'ggbrain_composition'
e1 | e2

# S3 method for class 'ggbrain_composition'
e1/e2

# S3 method for class 'ggbrain_composition'
e1 + e2

# S3 method for class 'ggbrain_composition'
e1 & e2
```

## Arguments

- e1, e2:

  Figures to arrange. For `+` and `&`, the left operand is a composition
  and the right operand is a figure setting or shared theme.

## Value

A lazy `ggbrain_composition`. Print or save it directly with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html),
or use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
to obtain a patchwork.

## Details

Add
[`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html),
[`patchwork::plot_annotation()`](https://patchwork.data-imaginist.com/reference/plot_annotation.html),
[`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html),
[`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md),
or a theme with `+` to style the combined figure. Use
[`theme_slices()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
(with `+` or `&`) to style slice panels across child montages without
altering montage or outer figure titles, and `& theme_figure()` to style
outer and child figure annotations without altering slice panels. Use
`&` with a theme to also style its children; explicit
`theme(legend.position = "none")` settings on a child are preserved when
`&` repositions legends, while `& theme(legend.position = "none")` still
hides legends across all children. Slice-specific `theme_custom`
settings still win. Add brain layers to the individual specifications
before combining them.

Repeat an operator to extend a row or column. A group with its own
figure annotations or theme stays together when nested, and montage
titles, subtitles, and captions align to the outer cell edges across
rows and columns regardless of slice aspect ratio. Outer tags label
whole montages. Use `plot_layout(guides = "collect")` (or
`render(x, guides = "collect")`) to collect and deduplicate matching
legends across composed montages. The outer legend position and
direction orient collected colour bars, even if children used different
positions. For example, use `+ theme(legend.position = "bottom")` to put
the collected legends below the figure. A montage with a blank legend
background carries its slice background behind the collected legend when
it differs from the outer figure background, and matching legends shared
across montages and ordinary ggplots deduplicate when drawn. Children
that explicitly set `plot_layout(guides = "keep")` keep their internal
legends.

When a standalone patchwork of ordinary ggplots is the left operand and
the outer operator changes direction (for example `(g1 | g2) / brain` or
`(g1 / g2) | brain`), patchwork can take over dispatch on ggplot2 4.x.
Use `patchwork::wrap_elements(panel = group) / brain` in that case.
Ordinary ggplots, same-direction chains, and rendered ggbrain figures
work directly on either side.

## Examples

``` r
img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
base <- ggbrain(images = list(stat = img)) + geom_brain("stat")
a <- base + slices("k=1") + ggplot2::labs(title = "Inferior")
b <- base + slices("k=2") + ggplot2::labs(title = "Superior")
pair <- (a | b) + ggplot2::labs(title = "Two views")
pair & ggplot2::theme(legend.position = "bottom")
```
