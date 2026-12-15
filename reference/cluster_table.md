# Extract a publication-ready table of 3D clusters and peaks from a ggbrain object

Computes a tidy table of 3D connected clusters – including voxel counts,
physical volumes (`mm^3`), peak and mean statistics, peak and
center-of-mass world coordinates, hemisphere labels, optional
distance-separated local sub-peaks, and optional anatomical atlas
labeling/overlap – from a `ggb` object built with
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md).

## Usage

``` r
cluster_table(
  x,
  stat = NULL,
  n = Inf,
  atlas = NULL,
  label_column = NULL,
  subpeaks = FALSE,
  min_peak_dist = 12,
  max_subpeaks = 3L,
  midline_tol = 4,
  overlap_top_n = 3L,
  min_overlap_pct = 5,
  return_overlap = FALSE
)
```

## Arguments

- x:

  A `ggb` object created with
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  (e.g., `ggbrain() + images(...) + ...`). `cluster_table()` does not
  modify `x`, so plot specifications remain directly plottable with
  `plot(x)` or
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).

- stat:

  Name assigned by
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  to a
  [`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
  or
  [`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md)
  result. By default, report every statistic once. Multiple results are
  distinguished by `cluster_source`.

- n:

  Maximum number of clusters per statistic, in decreasing size order.
  Defaults to all retained clusters. This limit is independent of slice
  and layer selection and applies before adding sub-peaks.

- atlas:

  Optional name of an atlas image in `x` (added via
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md))
  to annotate peak regions and cluster percent overlap.

- label_column:

  Optional column name in the label table attached to `atlas` (e.g.,
  `"schaefer_region"` or `"network"`). If `NULL` and `atlas` has a label
  table, uses `"label"` if present or the first categorical column.

- subpeaks:

  Logical. If `TRUE`, report distance-separated local maxima (sub-peaks)
  within each cluster in addition to the primary peak. Default: `FALSE`.

- min_peak_dist:

  Minimum Euclidean distance (in mm) separating local sub-peaks within
  the same cluster (following SPM/FSL conventions). Default: `12`.

- max_subpeaks:

  Maximum number of sub-peaks to report per cluster when
  `subpeaks = TRUE`. Default: `3L`.

- midline_tol:

  Distance from `x = 0` (in mm) treated as `"Midline"` when inferring
  hemisphere from NIfTI RAS+ world coordinates. Default: `4`.

- overlap_top_n:

  Maximum number of overlapping atlas regions to summarize in the
  `atlas_overlap` column. Default: `3L`.

- min_overlap_pct:

  Minimum percentage of a cluster's voxels required for an atlas region
  to appear in the `atlas_overlap` summary string. Default: `5`.

- return_overlap:

  Logical. If `TRUE` (and `atlas` is supplied), return a list with
  elements `clusters` (the `ggbrain_cluster_table`) and `overlap` (the
  full cluster-by-region overlap tibble including `pct_cluster` and
  `pct_parcel`). Default: `FALSE`.

## Value

A `tibble` of class `ggbrain_cluster_table` (or, when
`return_overlap = TRUE`, a named list with `clusters` and `overlap`
tibbles).

## Details

Define membership with
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
and
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
before calling `cluster_table()`. For
[`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md),
the cluster and overlap tables also include `parent_index`,
`subcluster_index` and `subcluster_id`. Formatted tables display the
hierarchical ID in the Cluster column. No rendering, layers or slice
selection are required. The `cluster_index` is the integer value of the
named cluster image and matches its `cluster_id`.

Hemisphere labels (`"L"`, `"R"`, `"Midline"`, and `"Bilateral"` for
primary clusters with at least 25% of voxels in each hemisphere outside
`midline_tol`) are inferred from NIfTI RAS+ world `x` coordinates
whenever the image has a valid spatial transform (`sform` or `qform`
code \> 0); otherwise `hemisphere` is `NA`.

Pipe the result into
[`format_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/format_cluster_table.md)
to produce a publication-formatted `tibble` or APA-style `flextable`
(via `output = "flextable"`), or export directly to `.docx`, `.html`, or
`.csv` with
[`save_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/save_cluster_table.md).
An automatically generated footnote describing the clustering parameters
is stored in `attr(tbl, "table_note")`.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
atlas_file <- system.file("extdata", "Schaefer_200_7networks_2009c_pe_grid.nii.gz", package = "ggbrain")
atlas_csv <- system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain")
atlas_labs <- read.csv(atlas_csv)
atlas_labs$value <- atlas_labs$roi_num

# 1. Build a ggbrain specification (no slices/layers required) and extract clusters
spec <- ggbrain() +
  images(c(underlay = t1, pe = pe, atlas = atlas_file), labels = list(atlas = atlas_labs)) +
  define(active := pe[abs(pe) > 3]) +
  define(clusters := cluster_voxels(active, min_clust_size = 40))

tbl <- cluster_table(
  spec,
  atlas = "atlas",
  label_column = "schaefer_region",
  subpeaks = TRUE,
  min_peak_dist = 16
)

# 2. Format cleanly for publication (tibble ready for knitr::kable, gt, or flextable)
format_cluster_table(tbl, stat_name = "z", coord_digits = 0)
#> # A tibble: 9 × 11
#>   Cluster Region    Hemi  Side  k     `Volume (mm^3)` `Peak x` `Peak y` `Peak z`
#>   <chr>   <chr>     <chr> <chr> <chr> <chr>           <chr>    <chr>    <chr>   
#> 1 "1"     "9"       Bila… "pos… "341… "415661"        -35      -93      -7      
#> 2 ""      "  3"     L     ""    ""    ""              -42      -70      -14     
#> 3 ""      "  Post1" R     ""    ""    ""              41       -61      -11     
#> 4 ""      "  15"    R     ""    ""    ""              25       -68      39      
#> 5 "2"     "FEF2"    R     "pos… "184" "2239"          29       1        65      
#> 6 ""      "  PFCm6" R     ""    ""    ""              32       11       51      
#> 7 "3"     "PFC12"   L     "pos… "73"  "888"           -26      13       60      
#> 8 ""      "  PFC9"  L     ""    ""    ""              -19      31       55      
#> 9 "4"     "9"       L     "neg… "60"  "730"           -14      -102     16      
#> # ℹ 2 more variables: z <chr>, `Atlas Overlap` <chr>

# 3. Build an APA-style booktabs flextable and export to Word (.docx)
if (requireNamespace("flextable", quietly = TRUE)) {
  ft <- format_cluster_table(tbl, stat_name = "z", coord_digits = 0, output = "flextable")
  if (requireNamespace("officer", quietly = TRUE)) {
    out_docx <- tempfile(fileext = ".docx")
    save_cluster_table(
      tbl,
      path = out_docx,
      title = "Table 1. Reward Prediction Error Activation Clusters",
      stat_name = "z",
      coord_digits = 0
    )
    unlink(out_docx)
  }
}
```
