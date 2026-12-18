# Variant of geom_text used for plotting region labels on slices

Variant of geom_text used for plotting region labels on slices

## Usage

``` r
geom_region_text(
  image,
  mapping = NULL,
  min_px = 1L,
  ...,
  color_scale = NULL,
  show_legend = NULL,
  colour_scale = NULL,
  slice_index = NULL,
  plane = NULL,
  coord = NULL
)
```

## Arguments

- image:

  The name of the image within the underlying ggbrain_slices object that
  contains the labeled data positions

- mapping:

  A [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html)
  mapping. The default uses the column named `label`. Map `label` and
  optional `color` to columns or expressions in the region table (one
  row per region on each slice). A fixed `color` belongs outside
  `aes()`. Mapped colors share a scale across the displayed slices.

- min_px:

  The minimum number of pixels present on a slice that will result in a
  text label. Default: 1

- ...:

  All other parameters passed through to geom_text

- color_scale:

  A ggplot2 color scale for this layer's `aes(color = ...)`, such as
  [`ggplot2::scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html),
  [`ggplot2::scale_color_gradient2()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html),
  or
  [`scale_color_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md).
  The same scale applies across displayed slices. Only nonempty labels
  meeting `min_px` contribute to automatic limits. Layers without an
  explicit scale share the default text color scale. For literal colors
  use `aes(color = I(hex))` without a scale.

- show_legend:

  Whether this layer contributes to the color legend. By default mapped
  colors contribute a key. Use `FALSE` to hide it without changing the
  colors or the legends of other layers.

- colour_scale:

  Alternate spelling of `color_scale`.

- slice_index:

  Optional vector of 1-based panel positions after duplicate slices are
  removed. Indices outside the montage raise an error at build time.

- plane:

  Optional vector of anatomical planes (`"sagittal"`, `"coronal"`,
  `"axial"` or `"x"`, `"y"`, `"z"`, case-insensitive).

- coord:

  Optional vector of slice coordinates, such as `"z = 20"`, `"x = 25%"`
  or `"k = 3"`. Matching follows
  [`annotate_slice()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_slice.md).
  The geom draws only where all supplied selectors match. With no
  selectors it draws on every slice. See
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  for how this affects scales.

## Value

a `ggb` object with the relevant ggbrain_label field and an action of
"add_region_labels"

## Examples

``` r
# For an atlas with parcel and network columns in its label table
parcel_text <- geom_region_text(
  "atlas", ggplot2::aes(label = parcel, color = network),
  color_scale = ggplot2::scale_color_brewer(palette = "Dark2"), show_legend = FALSE
)
parcel_boxes <- geom_region_label_repel("atlas", ggplot2::aes(label = parcel),
                                        color = "black", fill = "white")
```
