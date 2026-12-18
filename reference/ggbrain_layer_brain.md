# R6 class for a single layer of a ggbrain panel using fill geom

Note that this class is exported only for power users and rarely needs
to be called directly in typical use of the package. Instead, look at
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md).

## Value

a `ggbrain_layer_brain` R6 class with fields related to a brain visual
layer (relates to `geom_brain`)

## Super class

[`ggbrain_layer`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_layer.md)
-\> `ggbrain_layer_brain`

## Active bindings

- `fill`:

  controls color of the filled in pixels for non-NA (valid) voxels. Note
  that this **sets** the fill color, while `aes(fill = <value>)`
  **maps** the fill to a column in the data, consistent with ggplot2
  logic.

- `default_fill`:

  read-only logical indicating whether the fill mapping was filled in by
  default

- `alpha_scale`:

  Optional ggplot2 scale for the mapped opacity statistic.

- `mapping`:

  the ggplot2 aesthetic mapping between the data columns and the display

## Methods

### Public methods

- [`ggbrain_layer_brain$new()`](#method-ggbrain_layer_brain-initialize)

- [`ggbrain_layer_brain$set_fill_levels()`](#method-ggbrain_layer_brain-set_fill_levels)

- [`ggbrain_layer_brain$add_to_gg()`](#method-ggbrain_layer_brain-add_to_gg)

- [`ggbrain_layer_brain$clone()`](#method-ggbrain_layer_brain-clone)

Inherited methods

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

### `ggbrain_layer_brain$new()`

create a new ggbrain_layer object

#### Usage

    ggbrain_layer_brain$new(
      name = NULL,
      definition = NULL,
      limits = NULL,
      breaks = NULL,
      show_legend = TRUE,
      interpolate = NULL,
      unify_scales = TRUE,
      alpha = NULL,
      mapping = NULL,
      fill = NULL,
      fill_scale = NULL,
      blur_edge = NULL,
      fill_holes = NULL,
      remove_specks = NULL,
      trim_threads = NULL,
      data = NULL,
      alpha_cutoff = NULL,
      alpha_power = 2,
      alpha_scale = NULL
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

  An
  [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html)
  mapping for fill and optional voxelwise alpha. See
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  for mapping columns, images and contrasts.

- `fill`:

  A character string indicating the color used to fill all non-NA pixels
  in this layer. This is used in distinction to
  `aes(fill = <variable>)`.

- `fill_scale`:

  a ggplot scale object used for mapping the value column as the fill
  color for the layer.

- `blur_edge`:

  retained for the common raster layer interface. Edge blurring is
  applied only by
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).

- `fill_holes`:

  the size of holes (in pixels) inside clusters to be filled by nearest
  neighbor imputation prior to display

- `remove_specks`:

  the size of specks (in pixels) to be removed from each slice prior to
  display

- `trim_threads`:

  the minimum number of neighboring pixels (including diagonals) that
  must be present to keep a pixel

- `data`:

  the data.frame containing image data for this layer. Must contain
  "dim1", "dim2", and "value" as columns

- `alpha_cutoff`:

  Positive statistic magnitude at which opacity reaches 1.

- `alpha_power`:

  Positive, finite exponent for the fade below `alpha_cutoff`. The
  default is 2 (quadratic). See
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  for the opacity formula.

- `alpha_scale`:

  Optional ggplot2 scale for `aes(alpha = ...)`. See
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md).

#### Details

Map `fill` and `alpha` to expressions evaluated on the displayed pixels
of each slice.

------------------------------------------------------------------------

### `ggbrain_layer_brain$set_fill_levels()`

Align a discrete fill with the levels used by other panels without
repeating image cleanup.

#### Usage

    ggbrain_layer_brain$set_fill_levels(levels)

#### Arguments

- `levels`:

  The ordered category names for the displayed slices. Use `NULL` for
  numeric mappings that returned only untyped missing values on this
  slice.

------------------------------------------------------------------------

### `ggbrain_layer_brain$add_to_gg()`

Draw the fill and its layer-specific opacity key.

#### Usage

    ggbrain_layer_brain$add_to_gg(base_gg, prepared = NULL, guide_order = NULL)

#### Arguments

- `base_gg`:

  The ggplot to which the layer is added.

- `prepared`:

  Optional raster data returned by `prepare_data()`.

- `guide_order`:

  Optional internal list of default legend order slots (`fill`, `neg`,
  `alpha`).

------------------------------------------------------------------------

### `ggbrain_layer_brain$clone()`

The objects of this class are cloneable with this method.

#### Usage

    ggbrain_layer_brain$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
