# Create a ggbrain plot

Combine images, slices, and layers with `+`. A complete plot displays
automatically at the console. Use `print(p)` in a loop or function, and
save with `ggplot2::ggsave("brain.pdf", plot = p)`. See [the plot
methods](https://michaelhallquist.github.io/ggbrain/reference/plot.ggb.md)
for drawing behavior and [figure
composition](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md)
for arranging plots.

## Usage

``` r
ggbrain(
  images = NULL,
  slices = NULL,
  title = NULL,
  bg_color = "grey8",
  text_color = NULL,
  base_size = 14
)
```

## Arguments

- images:

  a character vector or existing ggbrain_images object defining which
  images should be included in this plot

- slices:

  a set of slices to be added to the plot

- title:

  the overall title to be added to the plot

- bg_color:

  The background color of the overall plot

- text_color:

  The default text color of the overall plot (passes through to panels).
  If NULL, a high-contrast color is chosen based on `bg_color`.

- base_size:

  The base size of fonts used in the plot (cf. `theme_minimal`)

## Value

a `ggb` object containing basic information for a `ggbrain` plot such as
background color, text color, and font size

## Drawing order

ggbrain draws image layers, outlines, annotations and region text or
labels in the order you add them with `+`. Later marks can cover earlier
ones. For example, add
[`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md)
between the anatomy and a thresholded overlay to keep the activation
colors visible where the lines cross them. Move the crosshairs to the
end to draw them above the overlay.

A reusable group keeps its internal order. Slice targeting can omit a
mark from one panel while preserving its position on the others.
Coordinates placed in the caption stay outside the image. Images,
definitions, slice selection and figure settings do not occupy drawing
positions.

Default legends follow the layers from bottom to top. Mapped opacity
stays with its layer and explicit guide orders take precedence. Use
[`ggbrain_build()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
to inspect the sequence, including annotations.

## Targeting slices

Use `slice_index`, `plane` or `coord` on any geom to restrict where it
draws. For example, `geom_brain("stat", plane = "axial")` draws on all
axial slices. Add `slice_index = 1:3` to draw only on axial slices among
the first three panels. Multiple values within one selector are
alternatives. A slice must match every selector supplied. Omit all three
for every slice.

[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
chooses the montage. Targeting a geom leaves the panels in place,
including panels with no visible layers. Only matching slices evaluate
that geom's aesthetic mappings and contribute to its automatic scale
limits. Native calculations in
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
still use the full volume. See
[`annotate_slice()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_slice.md)
for coordinate matching and
[`ggbrain_build()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
for inspecting the result.

## Styling a figure

Add any of the following with `+` before or after the brain layers. Each
addition returns a new specification that you can extend or save
directly.

- [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
  accepts `title`, `subtitle` and `caption` for the whole figure.
  [`ggplot2::ggtitle()`](https://ggplot2.tidyverse.org/reference/labs.html)
  is shorthand for the title and subtitle. Use
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  for panel titles, subtitles and axes, and name the scale on the
  relevant layer for a legend title.

- [`patchwork::plot_annotation()`](https://patchwork.data-imaginist.com/reference/plot_annotation.html)
  also sets figure text and can tag panels. Each supplied field replaces
  its previous value, including the initial `ggbrain(title = ...)`.
  Omitted fields stay unchanged. Use `NULL` to remove a title, subtitle
  or caption.

- [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  applies to every panel and the figure in addition order. Complete
  themes such as
  [`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
  replace earlier settings. A slice's `theme_custom` takes precedence
  over shared themes. Use
  [`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
  (or `patchwork::plot_annotation(theme = ...)`) to style only the
  overall figure/montage without affecting slice titles or panels, and
  [`theme_slices()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
  to style all slice panels without affecting the overall figure title,
  subtitle, or caption.

- [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)
  arranges the selected slices. Legends are collected by default. Set
  `guides = "keep"` to keep them separate.

Arrange complete figures with `a | b` or `a / b`. See [figure
composition](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md).
Use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
to access the individual ggplots. After rendering, patchwork's own
addition rules apply.

## Examples

``` r
img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
brain <- ggbrain(images = list(stat = img)) +
  slices("k=1", title = "Inferior") + slices("k=2", title = "Superior") +
  geom_brain("stat") +
  ggplot2::labs(title = "Two slices", caption = "Example data") +
  ggplot2::theme(legend.position = "bottom") +
  patchwork::plot_layout(ncol = 2) +
  patchwork::plot_annotation(tag_levels = "A")
brain + annotate_coordinates()
```
