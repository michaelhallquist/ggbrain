# Extract a publication-ready table of 3D clusters and peaks from a ggbrain object

Computes a tidy table of 3D connected clusters—including voxel counts,
physical volumes (`mm^3`), peak and mean statistics, peak and
center-of-mass world coordinates, hemisphere labels, optional
distance-separated local sub-peaks, and optional anatomical atlas
labeling/overlap—using the same `+` grammar as
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
and
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).

## Usage

``` r
cluster_table(
  x,
  definition = NULL,
  layer = NULL,
  nclusters = NULL,
  min_clust_size = NULL,
  nn = NULL,
  sided = NULL,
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

  Optional. A `ggb` object (created with
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)).
  If omitted, `cluster_table()` can be added at the end of a
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  `+` pipeline (just like
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)),
  including a no-plot pipeline that omits
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  and
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md).

- definition:

  Optional character string giving an image or contrast definition to
  cluster (e.g., `"stat[abs(stat) > 3]"` or a name created with
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)).
  Mutually exclusive with `layer`. If both `definition` and `layer` are
  `NULL`, `cluster_table()` inherits any cluster specifications already
  attached to `x` via
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
  or
  [`geom_brain_clusterized()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain_clusterized.md).

- layer:

  Optional name of a layer in `x` whose definition should be clustered.
  Mutually exclusive with `definition`.

- nclusters:

  Optional maximum number of clusters to retain (ranked by descending
  voxel count). When inheriting from
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
  /
  [`geom_brain_clusterized()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain_clusterized.md),
  defaults to the spec's `nclusters`; otherwise defaults to `Inf` (all
  surviving clusters).

- min_clust_size:

  Optional minimum cluster size in voxels. Defaults to the inherited
  spec's `min_clust_size` when available, or `1L`.

- nn:

  Optional 3D neighborhood connectivity: `1` (6-connected faces), `2`
  (18-connected faces/edges), or `3` (26-connected faces/edges/corners).
  Defaults to the inherited spec's `nn` when available, or `3L`.

- sided:

  Optional sidedness: `"bisided"` (positive and negative surviving
  voxels clustered separately) or `"two_sided"`. Defaults to the
  inherited spec's `sided` when available, or `"bisided"`.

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

`cluster_table()` supports the same two calling styles as
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md):

1.  **In a `+` chain** (plot or no-plot): omit `x` and append
    `+ cluster_table(...)` to a
    [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
    specification. Because no
    [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
    or
    [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
    layers are required, you can compute tables directly from
    `ggbrain() + images(...) + define(...) + cluster_table(...)`.

2.  **On an existing `ggb` object**: pass `brain` as
    `cluster_table(brain, ...)` to extract a table guaranteed to match
    the clustering parameters of a rendered figure.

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
t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
pe <- system.file("extdata", "pe_ptfce_fwep_0.05_2mm.nii.gz", package = "ggbrain")
atlas_file <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")
atlas_csv <- system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain")
atlas_labs <- read.csv(atlas_csv)
atlas_labs$value <- atlas_labs$roi_num

# 1. No-plot workflow using the same ggbrain + grammar (with atlas overlap and sub-peaks)
tbl <- ggbrain() +
  images(c(underlay = t1, pe = pe, atlas = atlas_file), labels = list(atlas = atlas_labs)) +
  define(active := pe[abs(pe) > 3]) +
  cluster_table(
    definition = "active",
    min_clust_size = 40,
    atlas = "atlas",
    label_column = "schaefer_region",
    subpeaks = TRUE,
    min_peak_dist = 16
  )

# 2. Format cleanly for publication (tibble ready for knitr::kable, gt, or flextable)
format_cluster_table(tbl, stat_name = "z", coord_digits = 0)
#> # A tibble: 9 × 10
#>   Cluster Region    Hemi      Side       k     `Volume (mm^3)` x     y     z    
#>   <chr>   <chr>     <chr>     <chr>      <chr> <chr>           <chr> <chr> <chr>
#> 1 "1"     "9"       Bilateral "positive" "414… "331952"        -34   -94   12.99
#> 2 ""      "  3"     L         ""         ""    ""              -42   -70   12.64
#> 3 ""      "  Post1" R         ""         ""    ""              42    -60   12.32
#> 4 ""      "  Post7" R         ""         ""    ""              34    -60   12.13
#> 5 "2"     "PFCl4"   R         "positive" "779" "6232"          44    34    7.06 
#> 6 ""      "  PFCl3" R         ""         ""    ""              40    46    6.39 
#> 7 ""      "  PFCl5" R         ""         ""    ""              38    42    5.67 
#> 8 "3"     "PrCv1"   R         "positive" "667" "5336"          46    8     9.54 
#> 9 "4"     "9"       L         "negative" "44"  "352"           -14   -102  -6.20
#> # ℹ 1 more variable: `Atlas Overlap` <chr>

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
