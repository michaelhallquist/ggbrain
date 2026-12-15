# Select slice locations from a named cluster statistic

Pass this selector to
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
to request one plane per selected cluster. Clusters are ranked by
decreasing voxel count. Clusters on the same plane share a panel. Slice
selection does not filter layers, crosshairs or reports.

## Usage

``` r
cluster_slices(
  stat,
  n = 10,
  plane = "axial",
  at = c("center_of_mass", "peak", "nearest")
)
```

## Arguments

- stat:

  Name assigned by
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  to a
  [`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
  or
  [`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md)
  result.

- n:

  Maximum number of clusters to use for slice selection (positive
  integer or `Inf`).

- plane:

  One of `"axial"`, `"sagittal"`, `"coronal"` or `"z"`, `"x"`, `"y"`.

- at:

  Use the center of mass rounded to the nearest native voxel
  (`"center_of_mass"`), the strongest absolute statistic (`"peak"`), or
  the cluster voxel nearest its center in millimeters (`"nearest"`). The
  center can fall outside an irregular cluster. Peak and nearest ties
  use the first voxel in array order, with i varying fastest.

## Value

A slice selector resolved when the plot is rendered.

## Examples

``` r
path <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
p <- ggbrain() + images(c(z = path)) +
  define(clusters := cluster_voxels(z, min_clust_size = 40)) +
  slices(cluster_slices("clusters", n = 3, at = "peak")) +
  geom_brain("z") +
  geom_outline("clusters", mapping = ggplot2::aes(group = cluster_id), color = "white")
```
