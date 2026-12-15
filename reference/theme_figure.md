# Style the overall figure or slice panels separately

Adding a plain
[`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
to a
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
montage styles both the overall figure annotation (montage title,
subtitle, caption, background) and every slice panel. Use
`theme_figure()` to style only the figure/montage annotation without
overwriting per-slice titles or panel themes, and `theme_slices()` to
style all slice panels without altering the figure title, subtitle, or
caption.

## Usage

``` r
theme_figure(...)

theme_slices(...)
```

## Arguments

- ...:

  Named arguments forwarded to
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html),
  existing
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  objects (unnamed), or a combination merged in argument order.

## Value

A `ggb` specification component carrying the scoped theme.

## Details

Both functions compose with `+` on
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
specifications and reusable components, and on [figure
compositions](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md).

- On a montage, `theme_figure()` is equivalent to
  `patchwork::plot_annotation(theme = ...)` for figure framing (titles,
  subtitles, captions, backgrounds, margins) and also styles collected
  legends (`legend.*` elements) without overwriting per-slice titles or
  panel themes.

- On a montage, `theme_slices()` applies to every slice panel in
  addition order (beneath any per-slice
  `slices(..., theme_custom = ...)` override) and never touches the
  figure annotation.

- On a composition, `+ theme_figure()` styles the outer composition
  annotation (and collected legends when
  `plot_layout(guides = "collect")` is active), `& theme_figure()`
  styles the outer and child figure annotations without touching slice
  panels, and `+ theme_slices()` or `& theme_slices()` styles slice
  panels across child montages without touching montage or outer figure
  titles.

## Examples

``` r
img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
p <- ggbrain(images = list(stat = img)) +
  slices("k = 1", title = "Inferior") +
  slices("k = 2", title = "Superior") +
  geom_brain("stat") +
  ggplot2::labs(title = "B  Prediction-error slices") +
  theme_slices(plot.title = ggplot2::element_text(size = 9.5, hjust = 0.5)) +
  theme_figure(plot.title = ggplot2::element_text(size = 11, face = "bold", hjust = 0))
```
