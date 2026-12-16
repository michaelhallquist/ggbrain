# R6 class for a single layer of a ggbrain panel using outline geom

Note that this class is exported only for power users and rarely needs
to be called directly in typical use of the package. Instead, look at
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).

## Value

a `ggbrain_layer_outline` R6 class with fields related to a brain visual
layer (relates to `geom_outline`)

## Super class

[`ggbrain_layer`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.md)
-\> `ggbrain_layer_outline`

## Active bindings

- `mapping`:

  the ggplot2 aesthetic mapping between the data columns and the display

- `colour`:

  Alternate spelling of `color`.

- `color`:

  Fixed stroke color.

- `colour_scale`:

  Alternate spelling of `color_scale`.

- `color_scale`:

  A ggplot2 color scale for the outline stroke.

- `size`:

  controls size of outline drawn around non-NA (valid) voxels

- `dil_ero`:

  controls the number of pixels to dilate (\> 0) or erode (\< 0) the
  outline

- `method`:

  controls the outline algorithm: `"raster"` (pixel-aligned boundary
  tiles) or `"contour"` (marching-squares vector paths via
  [`isoband::isolines()`](http://isoband.r-lib.org/reference/isobands.md)).

- `linewidth`:

  stroke width in mm when `method = "contour"`.

- `linetype`:

  ggplot2 line type (e.g., `"solid"`, `"dashed"`, `"dotted"`) when
  `method = "contour"`.

## Methods

### Public methods

- [`ggbrain_layer_outline$new()`](#method-ggbrain_layer_outline-initialize)

- [`ggbrain_layer_outline$clone()`](#method-ggbrain_layer_outline-clone)

Inherited methods

- [`ggbrain_layer$add_to_gg()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-add_to_gg)
- [`ggbrain_layer$get_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-get_data)
- [`ggbrain_layer$is_empty()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-is_empty)
- [`ggbrain_layer$plot()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-plot)
- [`ggbrain_layer$prepare_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-prepare_data)
- [`ggbrain_layer$set_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_breaks)
- [`ggbrain_layer$set_limits()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_limits)
- [`ggbrain_layer$set_neg_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_neg_breaks)
- [`ggbrain_layer$set_neg_limits()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_neg_limits)
- [`ggbrain_layer$set_pos_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_pos_breaks)
- [`ggbrain_layer$set_pos_limits()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.html#method-set_pos_limits)

------------------------------------------------------------------------

### `ggbrain_layer_outline$new()`

create a new ggbrain_layer object

#### Usage

    ggbrain_layer_outline$new(
      name = NULL,
      definition = NULL,
      limits = NULL,
      breaks = NULL,
      show_legend = TRUE,
      interpolate = NULL,
      unify_scales = TRUE,
      alpha = NULL,
      mapping = ggplot2::aes(),
      colour = NULL,
      colour_scale = NULL,
      size = NULL,
      blur_edge = NULL,
      fill_holes = NULL,
      remove_specks = NULL,
      trim_threads = NULL,
      dil_ero = NULL,
      data = NULL,
      color = NULL,
      color_scale = NULL,
      method = "raster",
      linewidth = NULL,
      linetype = NULL
    )

#### Arguments

- `name`:

  the name of this layer, used for referencing in layer and panel
  modifications

- `definition`:

  an optional character string defining the image or contrast that
  should be used to lookup data from a ggbrain_slices object. This is
  mostly used internally by the ggbrain + syntax to allow layers to be
  defined without data in advance of the plot.

- `limits`:

  if provided, sets the upper and lower bounds on the scale

- `breaks`:

  if provided, a function to draw the breaks on the color scale

- `show_legend`:

  if TRUE, show the scale on the plot legend

- `interpolate`:

  passes to geom_raster and controls whether the fill is interpolated
  over continuous space

- `unify_scales`:

  if TRUE, when this layer is reused across panels, unify the scales to
  match

- `alpha`:

  a number between 0 and 1 that sets the alpha transparency of this
  layer. Default: 1

- `mapping`:

  the ggplot2 aesthetic mapping between the data columns and the display

- `colour`:

  Alternate spelling of `color`.

- `colour_scale`:

  Alternate spelling of `color_scale`.

- `size`:

  controls the thickness of outlines in pixel units when
  `method = "raster"`

- `blur_edge`:

  the standard deviation (sigma) of a Gaussian kernel applied to the
  edge of this layer to smooth it when `method = "raster"`. This makes
  the layer less jagged in appearance and is akin to antialiasing.

- `fill_holes`:

  the size of holes (in pixels) inside clusters to be filled by nearest
  neighbor imputation prior to display

- `remove_specks`:

  the size of specks (in pixels) to be removed from each slice prior to
  display

- `trim_threads`:

  the minimum number of neighboring pixels (including diagonals) that
  must be present to keep a pixel

- `dil_ero`:

  the number of pixels to dilate (\> 0) or erode (\<0) the outline.

- `data`:

  the data.frame containing image data for this layer. Must contain
  "dim1", "dim2", and "value" as columns

- `color`:

  Fixed stroke color.

- `color_scale`:

  A ggplot2 color scale for the outline stroke.

- `method`:

  outline algorithm: `"raster"` (default) draws pixel-aligned boundary
  tiles, whereas `"contour"` traces marching-squares vector paths via
  [`isoband::isolines()`](http://isoband.r-lib.org/reference/isobands.md).

- `linewidth`:

  stroke width in mm when `method = "contour"`. Default: 0.5.

- `linetype`:

  line type when `method = "contour"`. Default: `"solid"`.

#### Details

Map group to a region identifier and color to its stroke color.

------------------------------------------------------------------------

### `ggbrain_layer_outline$clone()`

The objects of this class are cloneable with this method.

#### Usage

    ggbrain_layer_outline$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
