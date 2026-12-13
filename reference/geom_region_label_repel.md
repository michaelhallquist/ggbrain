# Place repelled boxed labels beside labeled regions on a slice

Place repelled boxed labels beside labeled regions on a slice

## Usage

``` r
geom_region_label_repel(
  image,
  mapping = NULL,
  min_px = 1L,
  ...,
  avoid_leader_lines = FALSE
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

  All other parameters passed through to geom_label_repel

- avoid_leader_lines:

  Set to `TRUE` to try nearby positions when another label in the layer
  covers a straight leader line. This may lengthen leaders. Check the
  result at the intended export size. Defaults to `FALSE`.

## Value

a `ggb` object with the relevant ggbrain_label field and an action of
"add_region_labels"

## Details

The starting position favors nearby space clear of named ROIs in `image`
and labels in this layer. Leader lines point to the ROI center, or the
nearest ROI pixel when the center falls outside the region. ggrepel
adjusts the final boxes on the graphics device, so crowded panels can
still have overlaps. Supply `nudge_x`, `nudge_y`, or `position` to
choose the starting positions yourself. Use `nudge_x = 0` for the
original center-based placement.
