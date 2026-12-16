# Annotate crosshairs at world coordinates or cluster locations

All arms of a crosshair draw together at the position of this call in
the
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
specification. Add crosshairs after the anatomical layer and before an
overlay to let the overlay cover the lines.

## Usage

``` r
annotate_crosshairs(
  xyz = NULL,
  color = NULL,
  linewidth = 0.65,
  alpha = 0.7,
  linetype = "solid",
  tol = 1,
  ...,
  at = NULL,
  stat = NULL,
  n = Inf,
  gap = 6,
  outline_width = 0.15
)
```

## Arguments

- xyz:

  A numeric matrix, data.frame, or named numeric vector with elements
  `x`, `y`, and `z` giving world-space coordinates (in mm) at which to
  draw crosshairs (e.g., `c(x = 0, y = 0, z = 20)` or
  `data.frame(x = 0, y = 0, z = NA)`).

- color:

  Line color. By default, crosshairs inherit the panel's text color.
  Unless you set `text_color`, this is `"gray10"` on light backgrounds
  and `"gray90"` on dark backgrounds, based on each panel's `bg_color`.

- linewidth:

  Width of the central line, excluding its outline. Defaults to 0.65.

- alpha:

  Line opacity from 0 (transparent) to 1 (opaque). Defaults to 0.7.

- linetype:

  Line type. Defaults to `"solid"`.

- tol:

  Tolerance (in mm) for matching a coordinate to a displayed slice along
  its slicing axis (and as a minimum in-plane edge tolerance) when using
  `xyz`. Default: 1.

- ...:

  Additional arguments passed to
  [`ggplot2::annotate`](https://ggplot2.tidyverse.org/reference/annotate.html)
  for the crosshair segments.

- at:

  Location for each retained cluster, independent of slice selection.
  Defaults to `"peak"`. See
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
  for `"center_of_mass"` and `"nearest"`.

- stat:

  Name assigned by
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  to a
  [`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
  or
  [`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md)
  result. Supply either `stat` or `xyz`.

- n:

  Maximum number of clusters to mark when using `stat`, ranked by
  decreasing voxel count (positive integer or `Inf`). Defaults to `Inf`
  (mark every retained cluster).

- gap:

  Radius in image millimeters to leave clear around the focus. The
  default of 6 leaves a 12 mm opening. Arms shorter than the gap are
  omitted. Use a smaller radius for tight crops or `gap = 0` for
  intersecting lines.

- outline_width:

  Width of a contrasting border on each side of the line, in the same
  units as `linewidth`. Defaults to 0.15. Set to 0 to disable the
  border. The border is white for dark lines and black for light lines.

## Value

A `ggb` object with action "add_annotations"

## Details

Crosshairs are drawn on slices whose slicing axis (e.g., z for axial)
falls within `tol` mm of the requested coordinate. If the coordinate on
the slicing axis is `NA`, the crosshair is shown on all slices along
that axis where the remaining two axes match. For example,
`c(x = 0, y = 0, z = NA)` will show a crosshair on every axial slice
where x/y = 0 falls within the displayed slice bounds (within half a
voxel or `tol` mm of the nearest displayed voxel). In-plane coordinates
outside a slice's displayed extent are omitted rather than clamped to
the slice edge. Coordinates are provided in world space to match the
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
API.

Each selected cluster location is marked on every displayed slice
through its native voxel. When `n` is finite, only the `n` largest
clusters are marked (matching the size ranking of
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
and
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)).
Multiple clusters can contribute crosshairs to one slice. On a
continuously resampled grid, the center can lie between display pixels.
With nearest-neighbor resizing, the crosshair is centered on the
displayed block of pixels for the closest voxel.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

# Show crosshairs on any axial slice at x/y = 0
gg_obj <- ggbrain() +
  images(c(underlay = t1)) +
  slices(c("z = 20", "z = 40")) +
  geom_brain("underlay") +
  annotate_crosshairs(c(x = 0, y = 0, z = NA))
```
