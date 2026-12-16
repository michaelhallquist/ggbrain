# Generic R6 base class that is used to support + semantics

this object becomes a simple storage class that contains all relevant
objects (e.g., ggbrain_images) required to generate a brain plot

## Value

A `ggb` R6 class object storing plot specifications for
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md).

## Public fields

- `ggb_images`:

  ggbrain_images object for this plot

- `ggb_image_labels`:

  a named list of data.frames that label corresponding images

- `ggb_slices`:

  list slices to extract for this plot

- `ggb_cluster_stats`:

  Named native-volume clustering specifications.

- `ggb_contrasts`:

  a character vector of contrasts to be computed as part of this plot

- `ggb_draw_order`:

  Sequence of image layers, annotations and region labels added with
  `+`.

- `ggb_layers`:

  a list of ggbrain_layer objects containing the bottom-to-top layers to
  be plotted

- `ggb_plot`:

  a ggbrain_plot object containing the specification of the plot

- `ggb_annotations`:

  a list of annotation objects

- `ggb_region_labels`:

  a list of ggbrain_label objects to be added as text to label regions

- `ggb_target_resolution`:

  a list with target resolution settings (voxel_size, interpolation,
  interpolation_value)

- `ggb_render_args`:

  optional list of arguments forwarded to \$render() when using +
  render(...)

- `action`:

  what should this ggb object contribute to another when added with it?

## Methods

### Public methods

- [`ggb$new()`](#method-ggb-initialize)

- [`ggb$add_layers()`](#method-ggb-add_layers)

- [`ggb$add_slices()`](#method-ggb-add_slices)

- [`ggb$add_contrasts()`](#method-ggb-add_contrasts)

- [`ggb$add_annotations()`](#method-ggb-add_annotations)

- [`ggb$add_image_labels()`](#method-ggb-add_image_labels)

- [`ggb$add_region_labels()`](#method-ggb-add_region_labels)

- [`ggb$render()`](#method-ggb-render)

- [`ggb$prepare()`](#method-ggb-prepare)

- [`ggb$get_slice_data()`](#method-ggb-get_slice_data)

- [`ggb$plot()`](#method-ggb-plot)

- [`ggb$clone()`](#method-ggb-clone)

------------------------------------------------------------------------

### `ggb$new()`

create a new ggb object. Note that inputs are always cloned to avoid
unintended modify-in-place behaviors of R6 classes.

#### Usage

    ggb$new(
      images = NULL,
      slices = NULL,
      contrasts = NULL,
      layers = NULL,
      labels = NULL,
      annotations = NULL,
      region_labels = NULL,
      title = NULL,
      bg_color = NULL,
      text_color = NULL,
      base_size = NULL,
      action = NULL
    )

#### Arguments

- `images`:

  a ggbrain_images object containing relevant images

- `slices`:

  a character vector of slices to extract

- `contrasts`:

  a character vector of contrasts to define and compute

- `layers`:

  a list of ggbrain_layer objects

- `labels`:

  a list of data.frames with labels that align with one or more images

- `annotations`:

  a list of data.frames with annotations that will be added to specific
  slices

- `region_labels`:

  a list of ggbrain_label objects with text-based labels to be drawn on
  the plot

- `title`:

  overall title of the plot

- `bg_color`:

  the background color of the overall plot

- `text_color`:

  the text color of the overall plot; if NULL, a contrasting color is
  chosen from the background

- `base_size`:

  the base size of text on the plot

- `action`:

  the action to be taken when adding this object to an existing ggb

------------------------------------------------------------------------

### `ggb$add_layers()`

add layers from another ggb object to this one

#### Usage

    ggb$add_layers(ilist)

#### Arguments

- `ilist`:

  a list of ggbrain_layer objects. If a ggb object is passed, we will
  get this list from obj\$ggb_layers

------------------------------------------------------------------------

### `ggb$add_slices()`

add slices to the existing vector of slices

#### Usage

    ggb$add_slices(slices = NULL)

#### Arguments

- `slices`:

  a character vector of slices to be appended to the existing slices

------------------------------------------------------------------------

### `ggb$add_contrasts()`

add contrast definitions to the plot object

#### Usage

    ggb$add_contrasts(contrasts)

#### Arguments

- `contrasts`:

  a character vector of contrasts to compute as part of the plot
  generation

------------------------------------------------------------------------

### `ggb$add_annotations()`

add annotations to panels

#### Usage

    ggb$add_annotations(annotations = NULL)

#### Arguments

- `annotations`:

  a list or data.frame containing the annotations to add to each panel.
  Minimally, the list or data.frame must contain `position` and `label`
  columns that define the position and text to be added. Other arguments
  that pass through to ggplot2::annotate() can be provided as
  columns/elements in `annotations` and these will be passed through to
  annotate

------------------------------------------------------------------------

### `ggb$add_image_labels()`

add labels to a given image

#### Usage

    ggb$add_image_labels(...)

#### Arguments

- `...`:

  a named list of arguments where each is a data.frame with labels
  denoting corresponding images

------------------------------------------------------------------------

### `ggb$add_region_labels()`

add a list of ggbrain_label objects to the overall ggb for compiling a
plot

#### Usage

    ggb$add_region_labels(labels = NULL)

#### Arguments

- `labels`:

  a list of data.frames with region labels that should be plotted on
  each slice. This is generated internally by
  ggbrain_images\$get_slices() in the \$slice_labels field.

------------------------------------------------------------------------

### `ggb$render()`

Compile a plot into a patchwork of ggplot2 panels. The original
specification remains available for further ggbrain additions.

#### Usage

    ggb$render(guides = NULL)

#### Arguments

- `guides`:

  Optional legend override for this rendering. Defaults to the setting
  in
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)
  or `"collect"` if unspecified.

------------------------------------------------------------------------

### `ggb$prepare()`

Resolve a montage without constructing graphics. See
[`ggbrain_build()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md).

#### Usage

    ggb$prepare(plot = self$ggb_plot, volume_callback = NULL, slices_only = FALSE)

#### Arguments

- `plot`:

  Destination for resolved slices and layer settings.

- `volume_callback`:

  Optional function receiving native volumes before extraction.

- `slices_only`:

  Stop after extracting slices.

------------------------------------------------------------------------

### `ggb$get_slice_data()`

get the slice data from the plot for inspection

#### Usage

    ggb$get_slice_data(image_name = NULL, slice_index = NULL, as_matrix = FALSE)

#### Arguments

- `image_name`:

  optional character string specifying a single image to extract. If
  NULL, returns all images for each slice.

- `slice_index`:

  optional integer vector specifying which slices to return. If NULL,
  returns all slices.

- `as_matrix`:

  if TRUE, convert data.frames to matrices using df2mat(). Default:
  FALSE

#### Details

Extracts slices on demand without drawing. See
[`ggbrain_slice_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md).

#### Returns

A list of slice data. If `image_name` is specified, returns a list of
data.frames (or matrices) for that image across slices. If `image_name`
is NULL, returns a nested list where each element contains all images
for that slice.

------------------------------------------------------------------------

### `ggb$plot()`

plot this ggb object – just an alias for render

#### Usage

    ggb$plot(guides = NULL)

#### Arguments

- `guides`:

  Optional legend override for this rendering. Defaults to the setting
  in
  [`patchwork::plot_layout()`](https://patchwork.data-imaginist.com/reference/plot_layout.html)
  or `"collect"` if unspecified.

#### Details

requires that required elements are in place already.

------------------------------------------------------------------------

### `ggb$clone()`

The objects of this class are cloneable with this method.

#### Usage

    ggb$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
