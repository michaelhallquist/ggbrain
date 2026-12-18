# Adds a raster layer to the ggbrain plot, displaying pixels from the specified layer definition

Adds a raster layer to the ggbrain plot, displaying pixels from the
specified layer definition

## Usage

``` r
geom_brain(
  definition = NULL,
  mapping = NULL,
  name = NULL,
  fill = NULL,
  fill_scale = NULL,
  limits = NULL,
  breaks = NULL,
  show_legend = TRUE,
  interpolate = FALSE,
  unify_scales = TRUE,
  alpha = NULL,
  blur_edge = NULL,
  fill_holes = NULL,
  remove_specks = NULL,
  trim_threads = NULL,
  alpha_cutoff = NULL,
  alpha_power = 2,
  alpha_scale = NULL,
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
  mapping for `fill` and `alpha`. Each expression runs on the displayed
  pixels of one slice and returns one value per pixel or a single value
  to repeat. Use `value`, columns joined with
  `images(..., labels = ...)`, aligned images, named contrasts, or
  variables and functions from the calling environment. Layer columns
  take precedence over image names. Aligned images retain measured zeros
  and named contrasts retain their masks. Fill defaults to `value` or
  the category labels of a categorical contrast. A logical mask displays
  only its true pixels by default. Explicitly mapping
  `aes(fill = value)` shows both logical values or the numeric codes of
  a categorical contrast. Numeric results use a continuous scale.
  Character, logical and factor results use a discrete scale. Wrap
  literal colors in [`I()`](https://rdrr.io/r/base/AsIs.html) (for
  example, `aes(fill = I(color))`) to use an identity scale. Missing
  source pixels remain transparent. By default, mapped alpha gives
  literal opacity between 0 and 1. Set a constant color or opacity
  outside `aes()`. Each aesthetic can be either mapped or fixed. Use
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  to map stroke color.

- name:

  the name of this layer, used for referencing in layer and panel
  modifications and as the default fill legend title when supplied.
  Otherwise the fill legend defaults to the mapped expression or layer
  definition.

- fill:

  A character string indicating the color used to fill all non-NA pixels
  in this layer. This is used to set the fill color, in distinction to
  color mapping via `aes(fill = <variable>)`.

- fill_scale:

  a ggplot scale_fill\_\* object used for mapping the fill column to the
  color of pixels in this layer. Cannot be combined with a fixed `fill`.

- limits:

  Optional fill scale limits. Supply a 2-element numeric vector
  (allowing `NA` for automatic bounds) for continuous scales, or a
  character vector of category names for discrete scales

- breaks:

  if provided, a function to draw the breaks on the fill scale

- show_legend:

  if TRUE, show the fill and mapped opacity keys. Defaults to FALSE for
  `definition = "underlay"` and TRUE otherwise.

- interpolate:

  passes to geom_raster and controls whether the fill is interpolated
  over continuous space

- unify_scales:

  if TRUE, when this layer is reused across panels, unify the scales to
  match

- alpha:

  an optional number between 0 and 1 that sets a fixed alpha
  transparency for this layer. Defaults to `NULL` (fully opaque). Cannot
  be combined with `aes(alpha = ...)` or `alpha_cutoff`.

- blur_edge:

  retained for the common raster layer interface. Edge blurring is
  applied only by
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).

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

- alpha_cutoff:

  Positive statistic magnitude at which the layer is fully opaque.
  Opacity is `pmin(1, abs(statistic) / alpha_cutoff)^alpha_power` on
  every slice. The statistic defaults to the evaluated numeric fill
  after image cleanup, or `value` for fixed or categorical fills. Use
  `aes(alpha = z)` to supply a separate statistic. Missing values are
  transparent. The opacity key shows statistic magnitudes and is
  displayed when `show_legend = TRUE`.

- alpha_power:

  Positive, finite exponent for the fade below `alpha_cutoff`. The
  default of 2 gives quadratic fading. Use 1 for linear fading or a
  larger exponent to make weak statistics more transparent. At half the
  cutoff, powers of 1, 2 and 3 give 50%, 25% and 12.5% opacity,
  respectively.

- alpha_scale:

  Optional ggplot2 scale for `aes(alpha = ...)`, such as
  [`ggplot2::scale_alpha_continuous()`](https://ggplot2.tidyverse.org/reference/scale_alpha.html)
  for a statistic or
  [`ggplot2::scale_alpha_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
  for categories. Set the input limits, transformation, output range,
  breaks, labels and guide on this scale. Output opacity must be between
  0 and 1. Missing pixels remain transparent. Use `guide = "none"` on
  the scale to hide just the opacity key. Requires an alpha mapping and
  cannot be combined with fixed `alpha` or `alpha_cutoff`.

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

a ggb object populated with the relevant geom_brain and the action of
'add_layers'

## Details

Use
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
for calculations on the native 3D grid before interpolation. Use `aes()`
for display mappings after resampling. For example,
`geom_brain("atlas", aes(fill = beta / se))` maps the ratio of two
joined columns. The resulting values determine the scale limits and the
split between positive and negative colors across the displayed slices.

Supply `fill_scale` and `alpha_scale` inside the geom so each image can
have its own scales. By default each scale trains on the displayed
slices after cleanup. Both halves of a signed fill share one opacity
scale. With `unify_scales = FALSE`, automatic limits can differ by
slice. Map `abs(z)` explicitly if opacity should depend on magnitude
alone.

## Examples

``` r
  # For an atlas with beta, se and confidence columns in its lookup table
  estimates <- geom_brain("atlas", ggplot2::aes(fill = beta / se), name = "Estimate / SE")
  mask <- geom_brain("atlas", ggplot2::aes(alpha = confidence), fill = "navy")
  # Retain some color even for estimates close to zero
  faded <- geom_brain("atlas", ggplot2::aes(fill = beta, alpha = abs(beta / se)),
    alpha_scale = ggplot2::scale_alpha_continuous("Absolute z", range = c(0.2, 1)))

  # T1-weighted template
  t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")

  # signed reward prediction error map
  signed_pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  gg_obj <- ggbrain() +
    images(c(underlay = t1, overlay = signed_pe)) +
    slices(c("x = 25%", "x = 75%")) +
    geom_brain("underlay") +
    geom_brain(definition="overlay[overlay > 1]", fill_scale=ggplot2::scale_fill_viridis_c("pos z"))
```
