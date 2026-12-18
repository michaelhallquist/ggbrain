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
  colour_scale = NULL,
  method = c("raster", "contour"),
  linewidth = NULL,
  linetype = NULL,
  slice_index = NULL,
  plane = NULL,
  coord = NULL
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

  Fixed stroke color. Defaults to cyan when color is unmapped. Setting a
  fixed color outside `aes()` never creates a legend, matching
  `ggplot2`.

- color_scale:

  A layer-local ggplot2 color scale, such as
  [`ggplot2::scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html),
  [`ggplot2::scale_color_identity()`](https://ggplot2.tidyverse.org/reference/scale_identity.html),
  [`scale_color_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md),
  or
  [`scale_color_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md).
  Requires a mapping in `aes(color = ...)` and cannot be combined with a
  fixed `color` or literal `aes(color = I(...))` colors.

- size:

  the size of outlines to be drawn in pixel units when
  `method = "raster"`. Default: 1

- limits:

  Numeric bounds for a continuous scale or category names in the desired
  order for a discrete scale.

- breaks:

  if provided, a function to draw the breaks on the color scale

- show_legend:

  if TRUE, show the mapped stroke color scale in the plot legend.
  Applies only when `color` is mapped in `aes()` (fixed `color` values
  do not add a legend). Discrete outline legends display hollow stroked
  boxes to distinguish contours from filled layers.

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
  edge of this layer to smooth it when `method = "raster"`. This makes
  the layer less jagged in appearance and is akin to antialiasing.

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

- method:

  Outline algorithm: `"raster"` (default) traces pixel-aligned boundary
  tiles, whereas `"contour"` traces marching-squares vector paths via
  [`isoband::isolines()`](http://isoband.r-lib.org/reference/isobands.md)
  and draws them with
  [`ggplot2::geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html).
  Contours join pixels that share an edge and keep corner-only contacts
  separate on the display grid. This does not affect 3D cluster
  membership. Use thinner strokes in small panels to keep narrow gaps
  visible. Use `"raster"` for pixel boundaries between adjacent atlas
  parcels.

- linewidth:

  Stroke width in mm when `method = "contour"`. Default: `0.5`.

- linetype:

  Line type (e.g., `"solid"`, `"dashed"`, `"dotted"`) when
  `method = "contour"`. Default: `"solid"`.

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

a ggb object populated with the geom_outline layer and the action of
'add_layers'

## Details

An unmapped logical image outlines its TRUE pixels. Mapping the logical
values to group or color can draw both TRUE and FALSE regions. With a
fixed color and no grouping, the boundary follows the full nonmissing
footprint without adding a legend (matching `ggplot2`). On an atlas,
`aes(color = network)` traces networks, while
`aes(group = value, color = network)` preserves parcel boundaries.

To include a single constant-colored outline in the legend, follow the
standard `ggplot2` pattern of mapping a label string with a one-entry
[`ggplot2::scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
(for example,
`geom_outline("mask", aes(color = "Mask boundary"), color_scale = ggplot2::scale_color_manual(NULL, values = "#1C302A"))`),
or map a literal color with
`color_scale = ggplot2::scale_color_identity(NULL, labels = "Mask boundary", guide = "legend")`.
For literal per-group colors without a scale or legend, use
`aes(color = I(...))`.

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

  # Smooth marching-squares vector contours with dashed linetype
  gg_contour <- ggbrain() +
    images(c(underlay = t1, overlay = signed_pe)) +
    slices(c("x = 25%", "x = 75%")) +
    geom_brain("underlay") +
    geom_outline(
      "overlay[overlay > 2]",
      color = "black",
      method = "contour",
      linewidth = 0.4,
      linetype = "dashed"
    )

  # Single-color outline with a hollow legend key (standard ggplot2 pattern)
  gg_keyed <- ggbrain() +
    images(c(underlay = t1, overlay = signed_pe)) +
    slices(c("x = 25%", "x = 75%")) +
    geom_brain("underlay") +
    geom_outline(
      "overlay[overlay > 2]",
      ggplot2::aes(color = "z > 2 boundary"),
      color_scale = ggplot2::scale_color_manual(NULL, values = "#1C302A")
    )
```
