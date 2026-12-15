# Define connected regions on the native voxel grid

Use this operation on the right of an assignment in
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
to name a membership image and its cluster properties. Clusters are
computed on the native grid before slice selection and interpolation.
Each render or table call computes the components once per statistic. A
named result acts like a labelled image, with missing values outside
retained clusters. Its integer values are the `cluster_index` in
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md),
ranked by decreasing size with ties broken by component ID.

## Usage

``` r
cluster_voxels(
  x,
  min_clust_size = 1L,
  nn = 3L,
  sided = c("bisided", "two_sided")
)
```

## Arguments

- x:

  An unquoted image name, named contrast or numeric/logical volume
  expression. A literal string can also supply the expression. Subset a
  signed image to retain its values for peak and mean calculations.

- min_clust_size:

  Smallest component to retain, in voxels.

- nn:

  Connectivity by face (1), face or edge (2), or face, edge or corner
  (3).

- sided:

  Separate positive and negative components (`"bisided"`) or connect
  adjacent voxels regardless of sign (`"two_sided"`).

## Value

A deferred clustering specification for
`define(regions := cluster_voxels(x))`.

## Details

Map `cluster_id` (factor), `cluster_label` (ID and voxel count), `rank`
(integer), `side`, `hemisphere`, `voxels`, `volume_mm3`, `peak_value`,
`mean_value`, peak and center coordinates (`peak_x`, `com_x`, and
corresponding y and z), or peak indices (`peak_i`, `peak_j`, `peak_k`).
In expressions prefix columns with the statistic name, e.g.
`regions.voxels`. Filtering preserves the original IDs.

## See also

[`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md),
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md),
[`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md)

## Examples

``` r
path <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
brain <- ggbrain() + images(c(z = path)) +
  define(regions := cluster_voxels(z[z != 0], min_clust_size = 40, nn = 1))
cluster_table(brain, stat = "regions")
#> # A tibble: 5 × 16
#>   cluster_index side   hemisphere voxels volume_mm3 peak_value mean_value peak_x
#>           <int> <chr>  <chr>       <int>      <dbl>      <dbl>      <dbl>  <dbl>
#> 1             1 posit… Bilateral   33544    408130.      13.3        8.62  -35.1
#> 2             2 posit… R             619      7531.       9.63       6.99   45.4
#> 3             3 posit… R             183      2227.       5.86       5.44   29.3
#> 4             4 posit… L              73       888.       5.56       5.26  -25.9
#> 5             5 negat… L              60       730.      -6.26      -5.62  -14.4
#> # ℹ 8 more variables: peak_y <dbl>, peak_z <dbl>, com_x <dbl>, com_y <dbl>,
#> #   com_z <dbl>, peak_i <int>, peak_j <int>, peak_k <int>
p <- brain + slices(cluster_slices(stat = "regions", n = 3, at = "peak")) +
  geom_brain("regions")
```
