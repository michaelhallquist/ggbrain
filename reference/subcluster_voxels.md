# Partition connected components by a peak-seeded watershed

Use inside
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
to subdivide a
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
result on its native grid. Subclusters are descriptive regions within
the original mask. They do not have separate significance tests.

## Usage

``` r
subcluster_voxels(
  x,
  stat = NULL,
  method = "watershed",
  min_prominence = 0,
  min_peak_dist = 12,
  min_size = 1L,
  parents = NULL
)
```

## Arguments

- x:

  Name of a
  [`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
  definition, unquoted or a string.

- stat:

  Optional image, named contrast or numeric volume expression (unquoted
  or a string). Defaults to the values used for the parent. For a binary
  mask, supply a continuous statistic to distinguish peaks. The
  expression must yield finite numbers within the selected parents. The
  original parent membership and side are retained even at zero.

- method:

  Partitioning method. Currently only `"watershed"` is supported.

- min_prominence:

  Minimum fall in absolute statistic from a peak to the highest saddle
  connecting it to a stronger peak, in statistic units. Zero keeps all
  distinct local maxima before distance filtering.

- min_peak_dist:

  Minimum Euclidean distance in mm between seeds in the same parent.
  Stronger peaks take priority. Use zero to disable.

- min_size:

  Minimum basin size in voxels. Smaller basins merge across the
  strongest shared boundary. A parent smaller than this stays intact.

- parents:

  Optional vector of parent cluster indices (size ranks). By default,
  subdivide all parents.

## Value

A deferred specification for
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md).

## Details

Each selected parent inherits its original connectivity. The watershed
processes neighboring voxel pairs in descending order of their lower
absolute statistic, breaking ties by higher endpoint and then array
order. Equal peaks favor the first voxel in array order. A flat maximum
has one seed. The strongest peak always survives seed selection. Regions
grow until they meet another seeded region. Every selected voxel belongs
to exactly one connected region, with no watershed gaps.

As with
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md),
the integer image and `cluster_index` rank regions globally by
decreasing extent. Additional columns available to layers and
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
are `parent_index`, `subcluster_index` (size rank within parent), and
`subcluster_id` (e.g. 1a, 1b, ..., 1aa). Peak and mean values summarize
the signed `stat` within the final region. The reported absolute maximum
can differ from its seed after filtering.

## See also

[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md),
[`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md),
[`format_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/format_cluster_table.md)

## Examples

``` r
mask <- system.file("extdata", "absolute_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
raw <- system.file("extdata", "absolute_pe_unthresholded.nii.gz", package = "ggbrain")
brain <- ggbrain() + images(c(corrected = mask, z = raw)) +
  define(clusters := cluster_voxels(corrected, nn = 1, min_clust_size = 20)) +
  define(regions := subcluster_voxels(clusters, stat = z, parents = 1,
                                      min_prominence = 3, min_size = 50))
cluster_table(brain, stat = "regions")
#> # A tibble: 14 × 19
#>    cluster_index side  hemisphere voxels volume_mm3 peak_value mean_value peak_x
#>            <int> <chr> <chr>       <int>      <dbl>      <dbl>      <dbl>  <dbl>
#>  1             1 posi… L            5319     64716.       9.68       3.87 -37.4 
#>  2             2 posi… R            3278     39883.       7.10       3.83  24.7 
#>  3             3 posi… L            3090     37596.       7.26       3.45  -7.50
#>  4             4 posi… R            2182     26548.       6.89       3.85  43.1 
#>  5             5 posi… R            1440     17520.       7.01       3.46   6.30
#>  6             6 posi… L            1345     16365.       7.61       3.65 -46.6 
#>  7             7 posi… Bilateral    1245     15148.       5.98       3.24  -5.20
#>  8             8 posi… R             929     11303.       6.62       3.22  31.6 
#>  9             9 posi… R             506      6157.       7.44       4.08  17.8 
#> 10            10 posi… L             468      5694.       6.73       3.60 -32.8 
#> 11            11 posi… L             297      3614.       6.41       3.80 -39.7 
#> 12            12 posi… R             296      3601.       6.06       3.39  17.8 
#> 13            13 posi… R             201      2446.       6.27       3.74  43.1 
#> 14            14 posi… L             164      1995.       6.25       3.56 -23.6 
#> # ℹ 11 more variables: peak_y <dbl>, peak_z <dbl>, com_x <dbl>, com_y <dbl>,
#> #   com_z <dbl>, peak_i <int>, peak_j <int>, peak_k <int>, parent_index <int>,
#> #   subcluster_index <int>, subcluster_id <chr>
p <- brain + slices(cluster_slices("regions", n = 3, at = "peak")) +
  geom_brain("regions", ggplot2::aes(fill = subcluster_id))
```
