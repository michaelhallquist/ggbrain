# Annotate orientation labels (L/R/A/P/S/I) on each panel using NIfTI header info

Annotate orientation labels (L/R/A/P/S/I) on each panel using NIfTI
header info

## Usage

``` r
annotate_orientation(
  size = 3,
  color = NULL,
  offset = "3%",
  show = "all",
  ...,
  plane = NULL,
  slice_index = NULL
)
```

## Arguments

- size:

  Text size passed to ggplot2::annotate

- color:

  Text color passed to ggplot2::annotate. If NULL, defaults to the panel
  text color.

- offset:

  Offset to nudge labels away from the outer edge of the slice raster.
  Can be scalar or length 4 (left, right, bottom, top). Numeric values
  are in pixel units; percentage strings (e.g., `"3%"`, `"10%"`) are
  interpreted relative to the slice raster width (left/right) or height
  (bottom/top). Use `0` to place labels flush against the outer pixel
  boundary, or negative values to nudge labels inward. Default: `"3%"`.

- show:

  Character vector controlling which orientation labels to display
  (case-insensitive). Accepts anatomical directions
  `c("A", "P", "I", "S", "L", "R")`, panel-edge keywords `"horizontal"`
  (left/right edges of each panel: P/A on sagittal, L/R on axial and
  coronal) and `"vertical"` (bottom/top edges: I/S on sagittal and
  coronal, P/A on axial), or `"all"` (default) to show all four edges.
  Keywords and anatomical directions may be combined (e.g.,
  `c("horizontal", "S")`).

- ...:

  Additional arguments passed to ggplot2::annotate (e.g., fontface)

- plane:

  Optional character vector restricting orientation labels to specific
  anatomical planes: one or more of `"sagittal"`, `"coronal"`,
  `"axial"`, `"x"`, `"y"`, or `"z"` (case-insensitive). Default `NULL`
  applies to all planes.

- slice_index:

  Optional integer vector of panel indices (1-based, in slice wrapping
  order) to restrict orientation labels to specific slices (e.g.,
  `slice_index = 1` to label only the first slice of a montage). Other
  slices in the same plane reserve matching space so the labels do not
  change the relative size of the images. Default `NULL` applies to all
  slices.

## Value

a `ggb` object with action "add_annotations"

## Details

Uses RNifti::orientation on the first image in the ggbrain object
(cached in the slices object) to infer axis labels and places them along
the edges of each panel. If orientation cannot be determined, no
annotations are added.

Multiple `annotate_orientation()` calls can be combined with `+` to
apply different settings across planes or slices (for example,
`annotate_orientation(plane = "sagittal", show = c("P", "A")) + annotate_orientation(plane = "axial", show = c("L", "R"))`).

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

# Mixed-plane plot: show horizontal edges (P/A on sagittal, L/R on axial)
p <- ggbrain() +
  images(c(underlay = t1)) +
  slices(c("x = -35", "z = 40")) +
  geom_brain("underlay") +
  annotate_orientation(show = "horizontal")

# Label only the first slice of a montage
m <- ggbrain() +
  images(c(underlay = t1)) +
  slices(montage("axial", 4)) +
  geom_brain("underlay") +
  annotate_orientation(show = "horizontal", slice_index = 1)
```
