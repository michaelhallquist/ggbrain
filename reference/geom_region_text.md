# Variant of geom_text used for plotting region labels on slices

Variant of geom_text used for plotting region labels on slices

## Usage

``` r
geom_region_text(image, mapping = NULL, min_px = 1L, ...)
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

## Value

a `ggb` object with the relevant ggbrain_label field and an action of
"add_region_labels"

## Examples

``` r
# For an atlas with parcel and network columns in its label table
parcel_text <- geom_region_text("atlas", ggplot2::aes(label = parcel, color = network))
parcel_boxes <- geom_region_label_repel("atlas", ggplot2::aes(label = parcel),
                                        color = "black", fill = "white")
```
