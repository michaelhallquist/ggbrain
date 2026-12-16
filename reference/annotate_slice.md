# Adds custom annotations to one or more panels on the ggbrain plot

Adds custom annotations to one or more panels on the ggbrain plot

## Usage

``` r
annotate_slice(slice_index = NULL, ..., plane = NULL, coord = NULL)
```

## Arguments

- slice_index:

  Optional integer vector of slice indices (1-based, in slice wrapping
  order) to which this annotation is added. Default `NULL` does not
  restrict by index.

- ...:

  Additional parameters passed to
  [`ggplot2::annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html)
  such as `label`, `geom`, `x`, `y`, `xmin`, `xmax`, etc.

- plane:

  Optional character vector restricting the annotation to specific
  anatomical planes: one or more of `"sagittal"`, `"coronal"`,
  `"axial"`, `"x"`, `"y"`, or `"z"` (case-insensitive). Default `NULL`
  does not restrict by plane.

- coord:

  Optional character vector of slice coordinates restricting the
  annotation to matching slices (e.g., `"x = -35.1"`,
  `c("x = -35.1", "z = 48.5")`, `"x = 25%"`, or `"k = 1"`). World
  coordinates match normalized slice inputs, rounded coordinate labels,
  or exact slice world positions; voxel coordinates (`i`, `j`, `k`)
  match the resolved slice number on that plane. Default `NULL` does not
  restrict by coordinate.

## Value

a `ggb` object with the relevant annotations field and an action of
"add_annotations"

## Details

Add the annotation before a layer to place it underneath that layer, or
after the layer to place it on top. See
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
for drawing order.

Target slices by position (`slice_index`), anatomical `plane`, or slice
`coord`. Combining selectors intersects them (for example,
`plane = "sagittal", slice_index = c(1, 2)` annotates sagittal slices
among panels 1 and 2). Omitting all three selectors applies the
annotation to every slice.

For annotation coordinates such as `x`, `y`, or `xmin`, you may pass in
a number. In this case, the value specifies the pixel position along the
relevant axis (e.g., `x=26`). In addition, convenience values of 'left',
'right', and 'middle' can be used for the x axis, and 'top', 'bottom',
and 'middle' for the y axis. 'middle' uses the midpoint of the
coordinate range.

Use `"q1"` through `"q100"` for percentile positions along the relevant
axis. For example, `x = "q25"` uses the 25th percentile. Decimal
fractions also work, so `"q0.25"` is equivalent to `"q25"` and `"q1.0"`
is equivalent to `"q100"`.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
p <- ggbrain() +
  images(c(underlay = t1)) +
  slices(c("x = -35", "z = 40")) +
  geom_brain("underlay") +
  annotate_slice(coord = "x = -35", x = "left", y = "top", label = "Sagittal", hjust = 0, vjust = 1) +
  annotate_slice(plane = "axial", x = "right", y = "top", label = "Axial", hjust = 1, vjust = 1)
```
