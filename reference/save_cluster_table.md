# Save a publication cluster table to Word (.docx), HTML, or CSV

Exports a cluster table (from
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
or
[`format_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/format_cluster_table.md))
to a `.docx` Word document (using `officer` and `flextable`), `.html`
file (using `flextable`), or `.csv` spreadsheet.

## Usage

``` r
save_cluster_table(x, path, title = NULL, ...)
```

## Arguments

- x:

  A `ggbrain_cluster_table` (from
  [`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)),
  a `list(clusters = ..., overlap = ...)` (from
  `cluster_table(..., return_overlap = TRUE)`), a formatted
  `data.frame`/`tibble` (from
  [`format_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/format_cluster_table.md)),
  or a `flextable` object.

- path:

  Output file path with extension `.docx`, `.html`/`.htm`, or `.csv`.
  Parent directories are created automatically if needed.

- title:

  Optional heading added above the table in Word (`.docx`) files.

- ...:

  Additional formatting arguments passed to
  [`format_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/format_cluster_table.md)
  (e.g., `stat_name = "z"`, `digits = 2`, `coord_digits = 0`,
  `coords = "peak"`, `note = "..."`). Ignored when `x` is already a
  `flextable`.

## Value

Invisibly returns the normalized path to the written file.

## Details

Word (`.docx`) export requires the optional `officer` and `flextable`
packages; HTML export requires `flextable`; CSV export uses base R
[`utils::write.csv()`](https://rdrr.io/r/utils/write.table.html) with no
additional packages.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

spec <- ggbrain() + images(c(underlay = t1, pe = pe))
tbl <- cluster_table(spec + define(clusters := cluster_voxels(pe[abs(pe) > 3], min_clust_size = 40)))

# Always available: CSV export
out_csv <- tempfile(fileext = ".csv")
save_cluster_table(tbl, out_csv, stat_name = "z", coord_digits = 0)
unlink(out_csv)

# Word DOCX export (requires optional officer and flextable packages)
if (requireNamespace("flextable", quietly = TRUE) &&
    requireNamespace("officer", quietly = TRUE)) {
  out_docx <- tempfile(fileext = ".docx")
  save_cluster_table(
    tbl,
    path = out_docx,
    title = "Table 1. Significant Activation Clusters",
    stat_name = "z",
    coord_digits = 0
  )
  unlink(out_docx)
}
```
