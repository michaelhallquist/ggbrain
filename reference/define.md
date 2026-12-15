# Name a derived volume or a cluster analysis

Name a derived volume or a cluster analysis

## Usage

``` r
define(contrasts = NULL, ...)
```

## Arguments

- contrasts:

  One or more named contrast definitions. The preferred form is an
  unquoted expression, `<name> := <expression>`. Character strings using
  that syntax and named character vectors are retained for compatibility
  and for defining several results in one call.

- ...:

  Additional unquoted `name := expression` definitions.

## Value

A ggbrain component registering the named definitions.

## Details

`define()` names a derived image that can subsequently be used by
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
or
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).
A definition has two parts:

- The left side of `:=` is a simple, unquoted name for the new contrast.

- The right side is an expression involving image names previously
  supplied to
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md).

For example, if
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
includes images named `img1` and `img2`, use
`define(zdiff := img1 - img2)`, followed by `geom_brain("zdiff")`.
Standard arithmetic, comparison, and logical operators can be used.
Bracket expressions restrict values to matching voxels, for example
`define(pos := img1[img1 > 2])`.

Use
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
as the right-hand side to name a 3D membership image with a table of
region properties. For example,
`define(regions := cluster_voxels(active, nn = 1))` reads `active` from
the plot's native volumes. Clustering options in an unquoted call may
use R variables from the caller. In character definitions, supply
literal options. Use the name with
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
or
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md),
or refer to joined columns in another definition such as
`define(large := active[regions.voxels >= 100])`. The latter defines a
filtered volume. Cluster reports refer to the original membership and
IDs established by
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md).
Use
[`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md)
to partition those components into peak-based regions.

Named and inline contrasts are evaluated on complete aligned volumes
before slicing and display resampling. For example,
`img1[img1 > mean(img1)]` uses the mean of the entire volume, including
background zeros. Changing the selected slices or
[`target_resolution()`](https://michaelhallquist.github.io/ggbrain/reference/target_resolution.md)
does not change this threshold. Interpolation can still change displayed
pixel values near a boundary. Aesthetic expressions inside
`aes(fill = ..., alpha = ...)` are evaluated after display resampling on
each extracted slice, so place nonlinear transforms (such as
`abs(img1)`) in `define()` or a layer `definition` when they should
operate on native voxels.

Categorical conjunctions use a constrained `case_when()` syntax:

    define(overlap := case_when(
      img1 > 2 & img2 > 2 ~ "Both",
      img1 > 2 ~ "Image 1",
      img2 > 2 ~ "Image 2"
    ))

Conditions are evaluated from top to bottom and the first match wins.
Category labels must be quoted strings and become factor levels.
Unmatched voxels remain missing unless a final `TRUE ~ "Other"` clause
is supplied. The legacy semicolon form is still accepted in character
definitions and follows the same first-match precedence.

To define several results at once, use
`define(regions := cluster_voxels(z), parts := subcluster_voxels(regions))`
or a named character vector such as
`define(c(diff = "img1 - img2", sum = "img1 + img2"))`. The older
character form, `define("diff := img1 - img2")`, also remains supported.

Defining a contrast does not draw it. Add a layer that refers to the
contrast name, such as `geom_brain("diff")`. Defining it separately is
useful when the same contrast is reused or further restricted in
multiple layers.

## Examples

``` r
  # T1-weighted template
  t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")

  # signed reward prediction error map
  signed_pe <- system.file("extdata", "signed_pe_unthresholded.nii.gz", package = "ggbrain")

  # unsigned (absolute value) prediction error map
  abspe <- system.file("extdata", "absolute_pe_unthresholded.nii.gz", package = "ggbrain")

  # preferred unquoted syntax: symbols on the right refer to names in images()
  gg_obj <- ggbrain() +
    images(c(underlay = t1, signed_pe = signed_pe, abspe = abspe)) +
    slices(c("x = 25%", "x = 75%")) +
    define(signed_gt_abs := signed_pe - abspe) +
    geom_brain("signed_gt_abs")

  # a defined contrast can be restricted when used by a layer
  gg_obj <- ggbrain() +
    images(c(underlay = t1, signed_pe = signed_pe, abspe = abspe)) +
    slices(c("x = 25%", "x = 75%")) +
    define(signed_gt_abs := signed_pe - abspe) +
    geom_brain(
      "signed_gt_abs[signed_gt_abs > 0]",
      fill_scale = ggplot2::scale_fill_distiller("Positive difference", palette = "Reds")
    )

  # categorical conjunction with first-match precedence
  conjunction <- define(pe_type := case_when(
    signed_pe > 3 & abspe > 3 ~ "Both",
    signed_pe > 3 ~ "Signed PE",
    abspe > 3 ~ "Absolute PE"
  ))

  # multiple definitions and legacy string syntax
  several <- define(c(
    difference = "signed_pe - abspe",
    total = "signed_pe + abspe"
  ))
  legacy <- define("difference := signed_pe - abspe")
```
