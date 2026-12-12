# Format a cluster table for publication

Converts the tidy output of
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
into either a clean, publication-ready `tibble` (default, ready to pipe
into [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or
`gt::gt()`) or an APA/booktabs `flextable` (`output = "flextable"`, with
coordinate spanner headers, right-aligned numeric columns, and a `Note.`
footer) suitable for Word `.docx` or HTML export via
[`save_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/save_cluster_table.md).

## Usage

``` r
format_cluster_table(
  x,
  coords = c("peak", "com", "both"),
  digits = 2L,
  coord_digits = 1L,
  stat_name = "Peak",
  include_volume = TRUE,
  include_mean = FALSE,
  include_side = NULL,
  subpeak_indent = "  ",
  output = c("tibble", "flextable"),
  note = NULL,
  font_size = 9,
  footer_size = 8
)
```

## Arguments

- x:

  A `ggbrain_cluster_table` returned by
  [`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md),
  the list returned by `cluster_table(..., return_overlap = TRUE)`, or
  an already-formatted `ggbrain_formatted_cluster_table` tibble.

- coords:

  Which coordinates to include: `"peak"` (default), `"com"` (center of
  mass), or `"both"`.

- digits:

  Number of decimal places for statistic columns (`peak_value`,
  `mean_value`). Default: `2L`.

- coord_digits:

  Number of decimal places for world coordinate columns (`x`, `y`, `z`).
  Default: `1L`.

- stat_name:

  Display label for the peak statistic column (e.g., `"t"`, `"z"`, or
  `"Peak"`). Default: `"Peak"`. Coordinate columns carry a Peak or CoM
  prefix when the label is x, y, or z. Other labels that match an
  included column receive a ` (statistic)` suffix.

- include_volume:

  Logical; whether to include physical volume (`Volume (mm^3)`).
  Default: `TRUE`.

- include_mean:

  Logical; whether to include cluster mean statistic (`Mean`). Default:
  `FALSE`.

- include_side:

  Logical or `NULL`. If `NULL` (default), includes a `Side` column when
  both positive and negative clusters are present.

- subpeak_indent:

  Character string prepended to `Region` labels on sub-peak rows.
  Default: `" "`.

- output:

  Output object format: `"tibble"` (default) or `"flextable"` (requires
  the optional `flextable` package).

- note:

  Optional footnote text stored in `attr(out, "table_note")` (for
  `"tibble"`) and rendered as a `"Note. ..."` footer line (for
  `"flextable"`). If `NULL` (default), inherits the auto-generated
  `table_note` attribute from
  [`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md).
  Pass `""` to omit the note.

- font_size:

  Font size (in points) for table header and body when
  `output = "flextable"`. Default: `9`.

- footer_size:

  Font size (in points) for the footer note when `output = "flextable"`.
  Default: `8`.

## Value

A `tibble` (class `ggbrain_formatted_cluster_table`) when
`output = "tibble"`, or a `flextable` object when
`output = "flextable"`.

## Examples

``` r
t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

spec <- ggbrain() + images(c(underlay = t1, pe = pe))
tbl <- cluster_table(spec + define(clusters := cluster_voxels(pe[abs(pe) > 3], min_clust_size = 40)), subpeaks = TRUE)

# Plain formatted tibble (e.g., for knitr::kable or gt)
format_cluster_table(tbl, stat_name = "z", coord_digits = 0)
#> # A tibble: 9 × 9
#>   Cluster Hemi      Side  k     `Volume (mm^3)` `Peak x` `Peak y` `Peak z` z    
#>   <chr>   <chr>     <chr> <chr> <chr>           <chr>    <chr>    <chr>    <chr>
#> 1 "1"     Bilateral "pos… "341… "415661"        -35      -93      -7       13.28
#> 2 ""      L         ""    ""    ""              -42      -81      -4       12.77
#> 3 ""      L         ""    ""    ""              -42      -70      -14      12.74
#> 4 ""      R         ""    ""    ""              41       -61      -11      12.44
#> 5 "2"     R         "pos… "184" "2239"          29       1        65       5.86 
#> 6 ""      R         ""    ""    ""              32       11       51       5.45 
#> 7 "3"     L         "pos… "73"  "888"           -26      13       60       5.56 
#> 8 ""      L         ""    ""    ""              -19      31       55       5.47 
#> 9 "4"     L         "neg… "60"  "730"           -14      -102     16       -6.26

# APA-style booktabs flextable (optional flextable package)
if (requireNamespace("flextable", quietly = TRUE)) {
  ft <- format_cluster_table(tbl, stat_name = "z", coord_digits = 0, output = "flextable")
}
```
