# R6 class for adding labels to a ggbrain_panel

R6 class for adding labels to a ggbrain_panel

## Value

a `ggbrain_label` R6 class containing fields related to ggbrain plot
labels

## Public fields

- `region_map`:

  Optional matrix of ROI values on the panel's display grid, used for
  repel placement.

- `addl_args`:

  a named list of additional argument to be passed to
  geom_text/geom_label at render

## Active bindings

- `data`:

  a data.frame containing labels to be printed on the panel. Must
  contain dim1, dim2, n, and the columns used by the mapping. The dim1
  and dim2 columns control where the labels will appear on the panel

- `image`:

  A character string specifying the image to which these labels pertain

- `mapping`:

  A ggplot2 aesthetic mapping for label text and optional text color.

- `mapped_colors`:

  Color values of visible labels, used to share scales across slices.

- `min_px`:

  A positive integer indicating the minimum number of pixels present on
  slice that will generate a label

## Methods

### Public methods

- [`ggbrain_label$new()`](#method-ggbrain_label-initialize)

- [`ggbrain_label$add_to_gg()`](#method-ggbrain_label-add_to_gg)

- [`ggbrain_label$clone()`](#method-ggbrain_label-clone)

------------------------------------------------------------------------

### `ggbrain_label$new()`

create a new ggbrain_label object

#### Usage

    ggbrain_label$new(
      data = NULL,
      geom = "text",
      image = NULL,
      mapping = NULL,
      min_px = NULL,
      ...,
      avoid_leader_lines = FALSE
    )

#### Arguments

- `data`:

  a data.frame containing labels to be printed on the panel. Must
  contain dim1, dim2, n, and the columns used by the mapping. The dim1
  and dim2 columns control where the labels will appear on the panel

- `geom`:

  The geom type to be plotted. One of text, label, text_repel, or
  label_repel.

- `image`:

  A string specifying the image to which these labels pertain

- `mapping`:

  A [`ggplot2::aes()`](https://ggplot2.tidyverse.org/reference/aes.html)
  mapping for label and optional color.

- `min_px`:

  the minimum number of pixels on a slice required to display label.
  Default: 1

- `...`:

  All other arguments that will be passed directly to geom_text or
  geom_label such as hjust, size, and color

- `avoid_leader_lines`:

  Whether to check straight leader lines for obstruction when placing
  repelled labels.

------------------------------------------------------------------------

### `ggbrain_label$add_to_gg()`

add this text layer to an existing ggplot object

#### Usage

    ggbrain_label$add_to_gg(base_gg)

#### Arguments

- `base_gg`:

  the ggplot object to which we add the layer

------------------------------------------------------------------------

### `ggbrain_label$clone()`

The objects of this class are cloneable with this method.

#### Usage

    ggbrain_label$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
