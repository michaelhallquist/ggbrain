# Annotate crosshairs at world coordinates or cluster peaks

Annotate crosshairs at world coordinates or cluster peaks

## Usage

``` r
annotate_crosshairs(
  xyz = NULL,
  color = NULL,
  linewidth = 0.4,
  alpha = 0.7,
  linetype = "dashed",
  tol = 1,
  ...,
  at = NULL
)
```

## Arguments

- xyz:

  A numeric matrix, data.frame, or named numeric vector with elements
  `x`, `y`, and `z` giving world-space coordinates (in mm) at which to
  draw crosshairs (e.g., `c(x = 0, y = 0, z = 20)` or
  `data.frame(x = 0, y = 0, z = NA)`).

- color:

  Line color for the crosshairs. If `NULL` (default), uses the panel's
  text color (which automatically contrasts with the panel background).

- linewidth:

  Line width passed to
  [`ggplot2::annotate`](https://ggplot2.tidyverse.org/reference/annotate.html).
  Default: 0.4.

- alpha:

  Line alpha. Default: 0.7.

- linetype:

  Line type (e.g., "dashed"). Default: "dashed".

- tol:

  Tolerance (in mm) for matching a coordinate to a displayed slice along
  its slicing axis (and as a minimum in-plane edge tolerance) when using
  `xyz`. Default: 1.

- ...:

  Additional arguments passed to
  [`ggplot2::annotate`](https://ggplot2.tidyverse.org/reference/annotate.html)
  for the crosshair segments.

- at:

  Set to `"cluster_peaks"` to mark peaks from
  `slices(cluster_slices(..., slice_at = "peak"))`. Supply either `xyz`
  or `at`.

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

With `at = "cluster_peaks"`, each peak is marked on every displayed
slice that passes through its voxel. The slice match uses the exact
voxel index. If several peaks lie on a slice, each gets a crosshair.
When no peaks are selected, this annotation draws nothing.

## Examples

``` r
if (FALSE) { # \dontrun{
# Show crosshairs on any axial slice at x/y = 0
ggbrain() +
  images(c(underlay = underlay_2mm)) +
  slices(c("z = 20", "z = 40")) +
  geom_brain("underlay") +
  annotate_crosshairs(c(x = 0, y = 0, z = NA), linewidth = 0.6)
} # }
```
