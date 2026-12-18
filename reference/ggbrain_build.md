# Build and inspect a ggbrain montage

Build a single montage to check how native voxels become display pixels,
how mappings change their values, and which scales the panels share.
This step creates no ggplots or patchwork and leaves the specification
and
[`ggplot2::last_plot()`](https://ggplot2.tidyverse.org/reference/get_last_plot.html)
alone. Use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
on the result to reuse the calculations. For a composition, inspect each
montage separately.

## Usage

``` r
ggbrain_build(x)

ggbrain_slice_data(x, image_name = NULL, slice_index = NULL, as_matrix = FALSE)

ggbrain_layer_data(x, layer = 1L, slice = 1L)
```

## Arguments

- x:

  A complete
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  specification. The extractors also accept a saved build, which avoids
  repeating the calculations. For `ggbrain_slice_data()`, images and
  slices suffice without any geoms.

- image_name:

  Optional image or contrast name. The default selects all.

- slice_index:

  Optional vector of 1-based slice positions. The default selects every
  displayed slice.

- as_matrix:

  Return matrices of pixel values instead of data frames.

- layer:

  One 1-based layer index, exact layer name, or unique source name.

- slice:

  One 1-based position in display order, after duplicate slices have
  been removed. This can differ from the native voxel index.

## Value

`ggbrain_build()` returns a `ggbrain_built` snapshot. Treat its fields
as inspection results. To change the plot, edit the specification and
build again.

- `volumes` holds named native images, calculated contrasts, and cluster
  membership before display resampling. Retaining these can use
  substantial memory. Ordinary rendering releases derived volumes after
  extraction.

- `slices` has one row per panel, with coordinates, pixel data, region
  summaries, matrices and grid geometry.

- `layers` lists the index, name, geom, source, definition, mappings and
  per-slice data in the order added with `+`. Every geom and annotation
  call occupies one row, even when it draws several marks or skips a
  slice. Annotation names follow the function name, with suffixes for
  repeats (for example, `annotate_slice` and `annotate_slice.1`).
  Numeric layer indices include annotations. Use a layer name for a
  stable lookup.

- `scales` reports the resolved domain of each mapped aesthetic per
  slice. A geom skipped by its slice selectors has no scale rows on that
  slice. Numeric limits use transformed scale units. Signed scales have
  separate positive and negative rows. Identity colors and continuous
  scales without enough data to resolve their limits have a `NULL`
  domain.

- `panels` lists resolved panel settings and annotations in display
  order.

- `clusters` contains the named native cluster results, including
  membership (`labels`) and the full table (`report$clusters`).

`ggbrain_slice_data()` returns a list by slice, nested by image if
`image_name` is omitted, before layer mappings and cleanup.
`ggbrain_layer_data()` returns one data frame after cleanup and mapping,
before color lookup and text placement. For a custom `alpha_scale`,
`.ggbrain_alpha_input` contains the statistic before transformation and
`.ggbrain_alpha` gives the resulting opacity. Inspect `.ggbrain_fill`
and `.ggbrain_alpha` for raster pixels, `.ggbrain_color` and (when
grouped) `.ggbrain_group` for traced boundaries, and `.ggbrain_label`
for visible region text. A signed raster remains one layer here. For
annotations the result contains the settings for that slice, including
any position keywords that are resolved at render time. An untargeted
geom or annotation keeps its layer index and returns zero rows on that
slice.

## Examples

``` r
img <- RNifti::asNifti(array(1:18, c(3, 3, 2)))
p <- ggbrain() + images(list(z = img)) +
  define(centered := z - 9) + slices(c("k = 1", "k = 2")) +
  geom_brain("centered", ggplot2::aes(fill = abs(value)), name = "magnitude")
built <- ggbrain_build(p)
built$slices[c("slice_index", "coord_label")]
#> # A tibble: 2 × 2
#>   slice_index coord_label
#>         <int> <chr>      
#> 1           1 z = 0      
#> 2           2 z = 1      
built$scales
#> # A tibble: 2 × 6
#>   slice layer     aesthetic side  type       limits   
#>   <int> <chr>     <chr>     <chr> <chr>      <list>   
#> 1     1 magnitude fill      NA    continuous <dbl [2]>
#> 2     2 magnitude fill      NA    continuous <dbl [2]>
ggbrain_slice_data(built, "centered", 1, as_matrix = TRUE)
#> [[1]]
#>      [,1] [,2] [,3]
#> [1,]   -8   -5   -2
#> [2,]   -7   -4   -1
#> [3,]   -6   -3   NA
#> 
head(ggbrain_layer_data(built, "magnitude", 1))
#>   dim1 dim2 value    image .ggbrain_fill .ggbrain_alpha
#> 1    1    1    -8 centered             8              1
#> 2    2    1    -7 centered             7              1
#> 3    3    1    -6 centered             6              1
#> 4    1    2    -5 centered             5              1
#> 5    2    2    -4 centered             4              1
#> 6    3    2    -3 centered             3              1
figure <- render(built)
```
