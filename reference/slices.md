# Adds slices to the ggbrain plot, including additional panel aesthetics

Adds slices to the ggbrain plot, including additional panel aesthetics

## Usage

``` r
slices(
  coordinates = NULL,
  title = NULL,
  bg_color = NULL,
  text_color = NULL,
  border_color = NULL,
  border_size = NULL,
  xlab = NULL,
  ylab = NULL,
  theme_custom = NULL,
  clip = NULL,
  subtitle = NULL
)
```

## Arguments

- coordinates:

  a character vector specifying the x, y, or z coordinates of the slices
  to be added. Can also be a `cluster_slices_spec` object from
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md),
  which will select locations from a named cluster statistic.

- title:

  a title for the slice panels added to the ggplot object using
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).
  May be a single string reused across all slices or a character vector
  matching the number of slices (use `NA_character_` to omit the title
  on specific slices).

- bg_color:

  the color used for the background of the panels. Default: `'gray10'`
  (nearly black)

- text_color:

  the color used for text displayed on the panels. If NULL (default),
  the plot's text color is used; when the plot text color is automatic,
  it is chosen for contrast against the panel background.

- border_color:

  the color used for drawing a border around on the panels. Default:
  `'gray60'` (though borders are not drawn by default).

- border_size:

  the size of the border line drawn around the panels. Default: NULL. If
  this value is greater than zero, a border of this size and with color
  `border_color` will be drawn around the panels.

- xlab:

  The label to place on x axis. Default is NULL.

- ylab:

  The label to place on y axis. Default is NULL.

- theme_custom:

  A
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  for these panels. Its settings take precedence over shared themes
  added to the
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  specification.

- clip:

  Controls whether panel drawing is clipped to the panel box (`"off"` or
  `"on"`). Default is `NULL`, which uses the panel default (`"off"`).
  Set `clip = "on"` to clip annotations strictly to each panel's
  coordinate box.

- subtitle:

  an optional subtitle for the slice panels added to the ggplot object
  using
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).
  May be a single string reused across all slices or a character vector
  matching the number of slices (use `NA_character_` to omit the
  subtitle on specific slices).

## Value

a `ggb` object with the relevant slices and an action of 'add_slices'

## Details

When multiple coordinates are supplied (for example via `c(...)`,
[`montage()`](https://michaelhallquist.github.io/ggbrain/reference/montage.md),
or
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)),
`title` and `subtitle` may be either length 1 (applied to every slice)
or a character vector matching the number of slices; `NA` entries omit
the label on those slices. Other panel attributes (`bg_color`,
`border_color`, `theme_custom`, etc.) are shared across the slices added
by this call; chain multiple `slices()` calls to vary them across groups
of slices.

You can also pass the result of
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
to automatically select slices based on a cluster result named with
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md).

## Examples

``` r
  t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  gg_obj <- ggbrain() +
    images(c(underlay = t1)) +
    slices(c("x = 25%", "x = 75%"), title = c("Left", "Right"), border_color = "blue")
```
