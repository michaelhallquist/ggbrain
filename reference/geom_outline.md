# Adds an outline layer to the ggbrain plot, displaying outlines from the non-missing pixels in the specified layer definition

Adds an outline layer to the ggbrain plot, displaying outlines from the
non-missing pixels in the specified layer definition

## Usage

``` r
geom_outline(
  definition = NULL,
  mapping = ggplot2::aes(),
  name = NULL,
  color = NULL,
  color_scale = NULL,
  size = NULL,
  limits = NULL,
  breaks = NULL,
  show_legend = TRUE,
  interpolate = FALSE,
  unify_scales = TRUE,
  alpha = 1,
  blur_edge = NULL,
  fill_holes = NULL,
  remove_specks = NULL,
  trim_threads = NULL,
  dil_ero = 0L,
  colour = NULL,
  colour_scale = NULL
)
```

## Arguments

- definition:

  a character string of the contrast or image definition used to define
  this layer. Can be a simple image name (e.g., 'underlay') or a
  contrast string (e.g., `'overlay[overlay > 5]'`)

- mapping:

  A [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html)
  mapping for `group` and `color`. Pixels with the same group form a
  region on each slice. With no explicit group, a discrete color groups
  pixels by category. A continuous color requires an explicit group.
  Each group must have one color value per slice. Missing groups are
  omitted. Both mappings can use layer columns, aligned images, or named
  contrasts. The default legend title uses the explicit layer name or
  the color expression.

- name:

  the name of this layer, used for referencing in layer and panel
  modifications

- color:

  Fixed stroke color. Defaults to cyan when color is unmapped.

- color_scale:

  A layer-local ggplot2 color scale, such as
  [`ggplot2::scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html),
  [`scale_color_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md),
  or
  [`scale_color_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md).

- size:

  the size of outlines to be drawn in pixel units. Default: 1

- limits:

  Numeric bounds for a continuous scale or category names in the desired
  order for a discrete scale.

- breaks:

  if provided, a function to draw the breaks on the color scale

- show_legend:

  if TRUE, show the stroke color scale in the plot legend. Discrete
  outline legends display hollow stroked boxes to distinguish contours
  from filled layers.

- interpolate:

  retained for the common raster layer interface. Boundary pixels are
  drawn as tiles.

- unify_scales:

  if TRUE, when this layer is reused across panels, unify the scales to
  match

- alpha:

  a number between 0 and 1 that sets the alpha transparency of this
  layer. Default: 1

- blur_edge:

  the standard deviation (sigma) of a Gaussian kernel applied to the
  edge of this layer to smooth it. This makes the layer less jagged in
  appearance and is akin to antialiasing.

- fill_holes:

  An optional positive integer specifying the size of holes (in pixels)
  inside clusters to be filled by nearest neighbor imputation. Default:
  0.

- remove_specks:

  An optional positive integer specifying the size of specks (in pixels)
  to be removed from each slice prior to display. Specks are small
  clusters that may be distracting and contribute to a 'salt and pepper'
  appearance.

- trim_threads:

  the minimum number of neighboring pixels (including diagonals) that
  must be present to keep a pixel.

- dil_ero:

  the number of pixels to dilate (\> 0) or erode (\< 0) the outline for
  display purposes. Default: 0L

- colour:

  Alternate spelling of `color`.

- colour_scale:

  Alternate spelling of `color_scale`.

## Value

a ggb object populated with the geom_outline layer and the action of
'add_layers'

## Details

An unmapped logical image outlines its TRUE pixels. Mapping the logical
values to group or color can draw both TRUE and FALSE regions. With a
fixed color and no grouping, the boundary follows the full nonmissing
footprint. On an atlas, `aes(color = network)` traces networks, while
`aes(group = value, color = network)` preserves parcel boundaries.

## Examples

``` r
  # T1-weighted template
  t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")

  # signed reward prediction error map
  signed_pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  gg_obj <- ggbrain() +
    images(c(underlay = t1, overlay = signed_pe)) +
    slices(c("x = 25%", "x = 75%")) +
    geom_brain("underlay") +
    geom_outline(definition="overlay[overlay > 2]", color="cyan")
```
