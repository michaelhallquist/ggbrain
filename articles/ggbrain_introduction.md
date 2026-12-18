# Introduction to ggbrain

This vignette provides an overview of basic usage of the `ggbrain`
package. The package seeks to generate 2D volumetric plots of brain data
stored in the NIfTI format. Additional details about the structure of
NIfTI data are here:
<https://neuroconductor.org/tutorials/nifti_basics>. The `ggbrain`
package uses `ggplot2` to generate its plots, allowing users to access
the wide array of popular features in `ggplot2`, including annotations
and fine control over coloration and themes.

Note that this package is unrelated to the
[ggBrain](https://aaronjfisher.github.io/ggBrain-debut.html) package
developed by Aaron Fisher in 2014. I had developed most of the current
`ggbrain` package and had named it prior to discovering Aaron’s work.
The earlier `ggBrain` package was also not released publicly to CRAN and
has not been updated much over the years, whereas `ggbrain` is hosted on
CRAN and also offers a wider array of functionality.

## Images that will be used in the demo

The package includes a few images that can be used for demonstrating its
capabilities. The locations of the images on your machine are listed
below.

``` r

print(c(pe_underlay, pe_corrected, abspe_corrected, pe_unthresholded, abspe_unthresholded))
```

    ## [1] "/home/runner/work/_temp/Library/ggbrain/extdata/mni_template_2009c_pe_grid.nii.gz"
    ## [2] "/home/runner/work/_temp/Library/ggbrain/extdata/signed_pe_ptfce_fwe_p05.nii.gz"   
    ## [3] "/home/runner/work/_temp/Library/ggbrain/extdata/absolute_pe_ptfce_fwe_p05.nii.gz" 
    ## [4] "/home/runner/work/_temp/Library/ggbrain/extdata/signed_pe_unthresholded.nii.gz"   
    ## [5] "/home/runner/work/_temp/Library/ggbrain/extdata/absolute_pe_unthresholded.nii.gz"

## Installing the package

You can install the latest public version of the `ggbrain` package using
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html):

``` r

install.packages("ggbrain")
```

To try changes under development, install the package from GitHub.

``` r

devtools::install_github("michaelhallquist/ggbrain")
```

## Building a ggbrain plot layer by layer

One can create an empty ggbrain object using the `ggbrain` function.
This is akin to creating an empty ggplot object using `ggplot()`.

``` r

gg_obj <- ggbrain()
```

Enter the object name to see what is missing. Once you supply images,
slices, and a brain or outline layer, the same expression draws the
figure.

``` r

gg_obj
```

    ## <ggbrain> Add images(), slices(), geom_brain() or geom_outline() to draw this plot.

Consistent with the `ggplot2` approach, additional elements can be added
using the `+` operator, as we elaborate below. You can add figure labels
(`labs()`, `ggtitle()`), themes (`theme()`, `theme_*()`), and patchwork
`plot_layout()` or `plot_annotation()` directly to a `ggbrain`
specification in any order. Arrange complete figures with `|` or `/`.
Use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
to edit individual slice panels.

You can add
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
and
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
in either order. Within each panel, ggbrain draws every geom and
annotation in the order you add it with `+`. Start with the anatomical
underlay, then add the statistical overlay. Add text last to keep it
legible above both images. A group of layers saved in a variable keeps
its internal order when you add it to another plot.

### When does ggbrain evaluate expressions?

Whether you name a contrast with
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
or write it directly in a layer, ggbrain evaluates it on the full,
aligned 3D volumes. The order of these calculations is the same even if
you add
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
or
[`target_resolution()`](https://michaelhallquist.github.io/ggbrain/reference/target_resolution.md)
before
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md).

``` text
Aligned 3D volumes                   images()
        |
        v
Evaluate native 3D expressions       define(), including cluster_voxels(), or inline expressions
        |
        +--> Report clusters         cluster_table() (optional)
        |
        v
Select slices                        slices(), cluster_slices()
        |
        v
Extract 2D slices
        |
        v
Resample for display (optional)      target_resolution()
        |
        v
Refine and draw each slice           e.g., remove_specks, fill_holes, aes() mappings
```

Why transform first? Suppose two neighboring voxels have values of −4
and +4. Linear interpolation gives a midpoint of 0. If you take the
absolute value first, both voxels have magnitude 4, so the midpoint is
also 4. With this order, changing the display resolution can smooth a
boundary without changing which native voxels pass a threshold or
contribute to a cluster report. Expressions inside
`aes(fill = ..., alpha = ...)` still run at the draw stage after
resampling, so put nonlinear transforms such as `abs(pe)` in
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
or the layer `definition` when you want them evaluated on native voxels.

### Add images

Supply NIfTI images on a common voxel grid. ggbrain checks that the
image dimensions, voxel sizes, and voxel-to-world transforms agree.
Prepare images on the same grid before combining them. Slice selection
by world coordinate assumes the voxel axes run along the sagittal,
coronal, and axial directions, in either sign. Reorient permuted or
oblique images to a common cardinal grid for this workflow.

Use `images(c(overlay = path), volumes = 3)` to select the third volume
of a 4D file. The default is the first volume. To select different
volumes from different files, use a separate
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
call for each volume index. After slice extraction,
[`target_resolution()`](https://michaelhallquist.github.io/ggbrain/reference/target_resolution.md)
can change the display pixel spacing.

Name each image so that layers, labels, and contrast expressions can
refer to it.

``` r

gg_obj <- gg_obj + images(c(underlay = pe_underlay))
```

Note that the image name of ‘underlay’ has a special meaning in the
package. Specifically, using this name will set a default color scale
that is grayscale and will not show the legend of this scale in the
plot. You don’t have to use ‘underlay’ but it can make things a bit
simpler if you have a conventional plot that shows an anatomical scan
underneath functional activations.

You can add many images at once by providing a named vector:

``` r

gg_obj <- ggbrain() + 
  images(c(underlay = pe_underlay, pe = pe_unthresholded))
```

Or you can add many images in independent `images` steps. Note that the
order of addition is not important.

``` r

gg_obj <- ggbrain() +
  images(c(underlay = pe_underlay)) +
  images(c(pe = pe_unthresholded))
```

### Add slices

After adding images to the ggbrain object, the next step is to specify
which slices should be displayed on the plot. This is achieved using the
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
function. Following standard neuroimaging terminology, we can add axial,
sagittal, and coronal slices.

The order of the addition operations, whether within a single
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
call or in a sequence of calls like
`slices("x=12") + slices(c("y=15", "z=10"))`, determines the order of
panels on the rendered plot from upper left to lower right (following
the standard `facet_wrap()` conventions in ggplot2). Thus, consider the
order in which you wish the panels to appear so that the slice additions
follow this order.

#### Adding slices by spatial position

The most conventional approach is add slices based on their spatial
position along one of three cardinal axes, x/sagittal, y/coronal, or
z/axial. You can determine the locations of interest using an
interactive image viewer such as afni or fsleyes. Or, as described
below, you could add a montage of images, add the coordinate labels on
the panels, then choose the coordinates of the slices that are most
relevant.

You can add one or more slices using
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
by passing a character vector of positions.

``` r

gg_obj <- gg_obj + slices(c("x = 10", "y = 50", "z = 15"))
```

This will add one sagittal slice (x=10), one coronal (y=50), and one
axial slice (z=15).

#### Adding slices by quantile

If you want to use standardized coordinates in terms of percentiles,
rather than spatial coordinates, you can append `%` at the end of the
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
specification. This will find the position of the corresponding slice
along the axis between 0% and 100%. The endpoints are the first and last
slices with nonzero data across the images. The percentage selects a
position between those endpoints, so the chosen slice can fall in a gap.

``` r

gg_obj <- gg_obj + slices(c("x = 25%", "y = 50%", "z = 90%"))
```

#### Adding slices with additional aesthetic details

If you would like to alter specific aesthetic elements of the slices
such as the panel title, border, or axis labels, these can be added as
arguments to
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md).
Aesthetic arguments that will alter the appearance of the relevant
slices include:

- `title`: The panel title
- `subtitle`: The panel subtitle
- `bg_color`: The background color of the panel
- `text_color`: The color of text on the panel
- `border_color`: The color of a border around the panel
- `border_size`: The size (thickness) of the border around the panel.
  Default is NULL (none).
- `xlab`: The x axis label of the panel
- `ylab`: The y axis label of the panel
- `theme_custom`: A ggplot2 `theme()` added to this panel that
  customizes its appearance.

``` r

gg_obj <- gg_obj +
  slices(
    c("x = 25%", "x = 50%"),
    bg_color = "gray25", xlab = "x axis", theme_custom = theme(axis.text.x = element_text(size = 24))
  )
```

#### Adding montages

If you would like a set of slices along one of the image planes to form
a montage, you can use the
[`montage()`](https://michaelhallquist.github.io/ggbrain/reference/montage.md)
convenience function to specify the inputs to
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md).
The arguments are

- `plane`: “sagittal”, “coronal”, or “axial” (“x”, “y”, and “z” also
  work)
- `n`: the number of slices to render along this plane
- `min`: the lowest quantile to be included (between 0 and 1). Default:
  0.1
- `max`: the highest quantile to be included (between 0 and 1). Default:
  0.9
- `min_coord`: the lowest spatial position to be included. Mutually
  exclusive with quantile approach. Default: NULL
- `max_coord`: the highest spatial position to be included. Mutually
  exclusive with quantile approach. Default: NULL

The code below adds 10 axial slices between the 10th and 80th
percentiles.

``` r

gg_obj <- gg_obj + slices(montage("axial", 10, min = 0.1, max = 0.8))
```

This code adds 5 sagittal slices between the x = -10 and x = 10
(millimeters, in image coordinates).

``` r

gg_obj <- gg_obj + slices(montage("sagittal", 5, min_coord = -10, max_coord = 10))
```

#### Automatically locating clusters and outlines

Use
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
within
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
to select locations from the largest 3D clusters in a statistical
overlay. The default, `at = "center_of_mass"`, chooses the native voxel
plane closest to the cluster’s center of mass. Use `at = "peak"` to show
the voxel with the strongest absolute statistic, or `at = "nearest"` to
show the cluster voxel nearest its center of mass in millimeters. The
nearest-voxel option is useful when the center of an irregular cluster
lies in the surrounding background.

#### Share a cluster analysis across layers and tables

Use
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
to name both voxel values and connected regions. Put
[`cluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_voxels.md)
on the right side to compute 3D membership and per-region properties.
The corrected map below stores zero outside the surviving regions.
Subsetting keeps the original signed statistics so that the peak is the
strongest absolute value in each cluster. A logical expression such as
`z != 0` alone would give every surviving voxel the same value.

``` r

analysis <- ggbrain() +
  images(c(underlay = pe_underlay, z = pe_corrected)) +
  define(active := z[z != 0]) +
  define(regions := cluster_voxels(active, nn = 1, min_clust_size = 40))

report <- cluster_table(analysis, stat = "regions")
report[c("cluster_index", "side", "voxels", "peak_value")]
```

    ## # A tibble: 5 × 4
    ##   cluster_index side     voxels peak_value
    ##           <int> <chr>     <int>      <dbl>
    ## 1             1 positive  33544      13.3 
    ## 2             2 positive    619       9.63
    ## 3             3 positive    183       5.86
    ## 4             4 positive     73       5.56
    ## 5             5 negative     60      -6.26

``` r

peak_view <- analysis +
  slices(cluster_slices("regions", n = 3, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("regions", aes(fill = cluster_id)) +
  annotate_crosshairs(stat = "regions", at = "peak")
```

This analysis finds five clusters. The three largest determine which
slices to show. All five remain eligible to appear on those slices and
in the table. To draw only the three largest, use
`geom_brain("regions[regions.rank <= 3]")`. Each ID still matches the
original `cluster_index`. Use `cluster_table(analysis, n = 3)` to limit
the report separately.

Each render or table call computes membership on the native grid once
per named statistic. Interpolating first could connect separate regions
or change their sizes. Display resampling uses nearest neighbors for IDs
so boundaries stay categorical. You can also use a cluster property to
select voxels from the original map, preserving their signed values.

``` r

large_view <- analysis +
  define(large := z[regions.voxels >= 100]) +
  slices("z = 0") +
  geom_brain("underlay") +
  geom_brain("large") +
  geom_outline("regions[regions.voxels >= 100]",
               mapping = aes(group = cluster_id), color = "white")
```

Within a layer, use unprefixed columns such as `aes(fill = voxels)` or
`aes(fill = side, alpha = voxels)` with `alpha_cutoff = 100`. In
expressions, the prefix in `regions.voxels` identifies the source. A
plot can define several cluster analyses. With no source specified,
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
reports each once and identifies it in `cluster_source` when there are
several. To compare connectivity or sidedness, name each analysis in its
own
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
call.

#### Subdivide a large connected component

A narrow bridge can connect several peaks within one corrected
component. To see the surrounding territory of each peak, keep the
corrected mask and grow regions using the original statistic. This
example partitions only the largest component of the absolute
prediction-error map.

``` r

parts <- ggbrain() +
  images(c(underlay = pe_underlay, corrected = abspe_corrected,
           raw_z = abspe_unthresholded)) +
  define(
    clusters := cluster_voxels(corrected, nn = 1, min_clust_size = 20),
    regions := subcluster_voxels(clusters, stat = raw_z, parents = 1,
                                 min_prominence = 3, min_peak_dist = 12,
                                 min_size = 50)
  )

regions <- cluster_table(parts, stat = "regions")
regions[c("subcluster_id", "voxels", "peak_value", "peak_x", "peak_y", "peak_z")]
```

    ## # A tibble: 14 × 6
    ##    subcluster_id voxels peak_value peak_x  peak_y peak_z
    ##    <chr>          <int>      <dbl>  <dbl>   <dbl>  <dbl>
    ##  1 1a              5319       9.68 -37.4  -95.2    -4.40
    ##  2 1b              3278       7.10  24.7  -65.3    37.0 
    ##  3 1c              3090       7.26  -7.50  10.6    -4.40
    ##  4 1d              2182       6.89  43.1  -60.7   -11.3 
    ##  5 1e              1440       7.01   6.30   1.40   30.1 
    ##  6 1f              1345       7.61 -46.6    3.70   25.5 
    ##  7 1g              1245       5.98  -5.20 -76.8   -41.2 
    ##  8 1h               929       6.62  31.6   17.5     2.50
    ##  9 1i               506       7.44  17.8   10.6    -6.70
    ## 10 1j               468       6.73 -32.8   15.2     2.50
    ## 11 1k               297       6.41 -39.7   -3.20   14.0 
    ## 12 1l               296       6.06  17.8  -37.7     2.50
    ## 13 1m               201       6.27  43.1   -0.900   7.10
    ## 14 1n               164       6.25 -23.6  -42.3   -43.5

``` r

stopifnot(sum(regions$voxels) == cluster_table(parts, "clusters", n = 1)$voxels)

region_view <- parts +
  slices(cluster_slices("regions", n = 4, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("regions", aes(fill = subcluster_id)) +
  annotate_crosshairs(stat = "regions", n = 4)
plot(region_view)
```

![](ggbrain_introduction_files/figure-html/watershed_regions-1.png)

Prominence measures how far the absolute statistic must fall to reach a
stronger peak inside the same parent. Increasing the minimum prominence
suppresses shallow peaks. Here the seeds are at least 12 mm apart.
Regions smaller than 50 voxels merge with neighbors, preserving the full
extent of Component 1. The resulting regions describe the map and have
no separate significance tests.

Use `subcluster_id` for labels such as 1a and 1b. The number identifies
the parent and the letters rank its regions by decreasing voxel count.
For multiple parents, `cluster_index` ranks all regions together. Omit
`parents` to partition every component. To report local maxima without
assigning territories, use
`cluster_table(analysis, "regions", subpeaks = TRUE)`.

#### Inspect the montage before drawing

Which cluster IDs actually appear on the second panel? Build the montage
once and compare the IDs in the layer with the full set of clusters. The
panel number follows display order. The `slice_number` column gives the
corresponding native plane index.

``` r

built <- ggbrain_build(peak_view)
built$slices[c("slice_index", "plane", "slice_number", "coord_label")]
```

    ## # A tibble: 3 × 4
    ##   slice_index plane slice_number coord_label
    ##         <int> <chr>        <dbl> <chr>      
    ## 1           1 axial           32 z = -6.7   
    ## 2           2 axial           46 z = 25.5   
    ## 3           3 axial           63 z = 64.6

``` r

built$layers[c("index", "name", "geom", "source")]
```

    ## # A tibble: 3 × 4
    ##   index name                geom                source  
    ##   <int> <chr>               <chr>               <chr>   
    ## 1     1 layer               brain               underlay
    ## 2     2 layer.1             brain               regions 
    ## 3     3 annotate_crosshairs annotate_crosshairs NA

``` r

pixels <- ggbrain_layer_data(built, layer = "regions", slice = 2)
table(pixels$.ggbrain_fill)
```

    ## 
    ##   1   2   3   4   5 
    ## 792  57   0   0   0

``` r

arms <- ggbrain_layer_data(built, layer = "annotate_crosshairs", slice = 2)
nrow(arms)
```

    ## [1] 4

``` r

built$clusters$regions$report$clusters[c("cluster_index", "voxels")]
```

    ## # A tibble: 5 × 2
    ##   cluster_index voxels
    ##           <int>  <int>
    ## 1             1  33544
    ## 2             2    619
    ## 3             3    183
    ## 4             4     73
    ## 5             5     60

``` r

figure <- render(built)
```

The crosshairs occupy a single row of `built$layers` above the two image
layers. The extracted data have one row per arm on this slice. Numeric
layer indices count annotation calls, so using a name such as
`"regions"` keeps the lookup stable when you move a layer.

Zero counts identify levels retained for a consistent legend across
panels. The native membership array is available in
`built$volumes$regions`. The resolved settings and crosshairs for the
second panel are in `built$panels[[2]]`.

Building leaves the current plot unchanged. `render(built)` assembles
the prepared panels without running clustering, extracting slices or
evaluating mappings again. Keep the build while inspecting it, then
discard it to release the native volumes. To change a layer, edit
`peak_view` and build again. For a composition such as
`peak_view | large_view`, inspect each montage separately.

#### Draw outlines on the selected slices

Use
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
to control which boundaries appear. Grouping by `cluster_id` preserves
boundaries even when positive and negative clusters touch. Here the
three largest clusters choose the planes and the outline layer traces
every retained cluster visible on them.

``` r

outlined <- analysis +
  slices(cluster_slices("regions", n = 3, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("active") +
  geom_outline("regions", mapping = aes(group = cluster_id), color = "white")
plot(outlined)
```

![](ggbrain_introduction_files/figure-html/cluster_outlines-1.png)

### Add brain overlay layers

The first argument to
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
selects an image or contrast. The second takes an `aes()` mapping, just
as it does for outlines and region labels. Use `name =` to name a layer.
By default, `geom_brain("overlay")` maps the displayed values to fill
color.

- `geom_brain("overlay", aes(fill = abs(value)), name = "Magnitude")`
  colors pixels by their displayed magnitude.
- `geom_brain("overlay", aes(alpha = confidence), fill = "navy")` draws
  a single color with varying opacity when `confidence` ranges from 0 to
  1.
- `geom_brain("overlay", aes(alpha = abs(value)), alpha_scale = scale_alpha_continuous(range = c(0.2, 1)))`
  gives the weakest visible response 20% opacity and the strongest 100%.
  The same magnitude gets the same opacity on every slice.
- `geom_brain("atlas", aes(fill = beta / se), alpha = 0.7)` combines two
  columns from an atlas lookup table and gives every parcel the same
  opacity.

For a logical contrast such as `define(mask := z > 3)`,
`geom_brain("mask")` draws only the pixels above the threshold. Use
`geom_brain("mask", aes(fill = value))` to give both `TRUE` and `FALSE`
their own colors. For a categorical contrast, omitting the mapping
selects the category labels and explicitly mapping `value` selects the
numeric codes.

Map each aesthetic inside `aes()` or set it outside. Supplying both
forms for the same aesthetic raises an error. Use
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
for stroke color. Set `interpolate = TRUE` to smooth the raster when
drawing it and `show_legend = FALSE` to hide the layer’s keys.

Each raster layer has its own fill scale. This lets you combine a
grayscale underlay with a colored statistical map. Set the scale options
on the layer that uses them.

- `limits`: a two-element vector that if provided, sets the upper and
  lower bounds on the scale
- `breaks`: a function to draw the breaks on the scale. The default is
  [`integer_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/integer_breaks.md),
  which draws a few integer-valued breaks (usually, 5) between the min
  and max of the scale.
- `unify_scales`: if TRUE (default), the color scale across panels
  (slices) will be equated. If FALSE, each panel will apply the color
  scale independently such that the min and max are slice-dependent.
- `fill_scale`: a `scale_fill_*` object use for mapping the numeric
  values in the data to the fill channel on the plot. Standard scales
  such as `scale_fill_viridis_c()` can be used for continuous layers.
  Note that the package also provides a
  [`scale_fill_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md)
  option that, if added, creates separate color scales for the positive
  and negative pixels on the plot. This is a conventional approach in
  displays of fMRI activation maps where, for example, positive
  modulation is mapped to warm colors (reds) while negative modulation
  is mapped to cool colors (blues). Note that
  [`scale_fill_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md)
  has arguments of `neg_scale` and `pos_scale` that allow the scales
  used for negative and positive values, respectively, to be specified
  directly.

#### Draw different layers on different slices

Use
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
to choose the panels and the geom arguments to choose where each layer
appears. Here the sagittal view provides anatomical context, the coronal
view traces the corrected map, and the two axial views show the signed
statistic in color.

``` r

views <- ggbrain() +
  images(c(underlay = pe_underlay, activation = pe_corrected)) +
  slices(c("x = -35", "y = 0", "z = 20", "z = 40")) +
  geom_brain("underlay") +
  geom_outline("activation", plane = "coronal", color = "cyan") +
  geom_brain("activation", plane = "axial", name = "Signed z") +
  annotate_coordinates()
plot(views)
```

![](ggbrain_introduction_files/figure-html/geom_slice_targets-1.png)

The two axial slices train the color scale together. Use
`coord = "z = 40"` to keep a layer on a specific slice when you reorder
the panels. Use `slice_index = 4` to follow the fourth position instead.
Positions count displayed slices after duplicates are removed. You can
also combine selectors. For example,
`plane = "axial", slice_index = 1:3` selects only the third panel here.
A valid plane or coordinate that matches no slice leaves the layer out
of the figure.

#### Defining an image layer

The
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
function includes an argument called `definition`. This controls the
numeric values that are selected for display on the layer. The simplest
definition is to name the image to be displayed. Recall that when you
use
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md),
you provide names for the images. These are used as a reference by
`ggbrain` to interpret your layer definitions.

For example, here I want to render the underlay and overlay layers with
their numeric values:

``` r

# define a reusable object that has the same images and slices
gg_base <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = pe_unthresholded)) +
  slices(c("x = 10", "y = 50", "z = 15"))
```

``` r

gg_obj <- gg_base +
  geom_brain(definition = "underlay", fill_scale = scale_fill_gradient(low = "grey8", high = "grey62"), show_legend = FALSE) +
  geom_brain(definition = "overlay", fill_scale = scale_fill_bisided(), show_legend = TRUE)
```

The plot is complete. At the console or in a notebook, enter its name to
display it. Inside a function or loop, use `print(gg_obj)`.

``` r

gg_obj
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-16-1.png)

#### Defining subset layers

Oftentimes, we wish to modify the display by selecting a subset of
values to display. One of the most common applications is thresholding
of voxelwise statistics so that small/nonsignificant values are omitted.
To achieve this,
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
supports standard subsetting syntax used in R. Here is an example of
thresholding the overlay layer so that the absolute (z) statistic is
above 2.5:

``` r

gg_obj <- gg_base +
  geom_brain(definition = "overlay[abs(overlay) > 2.5]", fill_scale = scale_fill_bisided(), show_legend = TRUE)

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-17-1.png)

Note how ‘overlay’ is treated as an R object that is subset using square
brackets. The subsetting expression inside the brackets uses standard R
syntax and can reference other images currently in the ggbrain object.
For example, you could display overlay values only where the underlay is
greater than 10:

``` r

gg_obj <- gg_base +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "overlay[underlay > 10]", fill_scale = scale_fill_bisided(), show_legend = TRUE)

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-18-1.png)

Finally, note that one can combine subsetting expressions using logical
operators `&` and `|` , as in standard R syntax for vector operations.
For example, here’s how you could include pixels where
`abs(overlay) > 2.5` and `underlay > 20`:

``` r

gg_obj <- gg_base +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay[abs(overlay) > 2.5 & underlay > 20]",
    fill_scale = scale_fill_bisided("z"), show_legend = TRUE
  )

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-19-1.png)

#### Transparent thresholding

An unthresholded map lets the reader see whether a cluster sits in a
broader pattern of positive or negative responses. Here the signed
reward prediction-error z statistic controls both color and opacity. At
`|z| = 1.5` the overlay is 25% opaque. At `|z| >= 3` it is fully opaque.
The black outline marks this illustrative voxelwise cutoff. The same
opacity rule applies across slices. Start with the full statistic image
because a thresholded file has already lost the values needed for the
fade. [Taylor et al. (2026)](https://doi.org/10.1038/s41592-026-03206-7)

``` r

pe_alpha_plot <- ggbrain(bg_color = "white") +
  images(c(underlay = pe_underlay, z = pe_unthresholded)) +
  slices(c("z = 15", "z = 35")) +
  geom_brain("underlay") +
  geom_brain("z", alpha_cutoff = 3, fill_scale = scale_fill_gradient2("z")) +
  geom_outline("z[abs(z) >= 3]", color = "black", size = 1)
plot(pe_alpha_plot)
```

![](ggbrain_introduction_files/figure-html/transparent-pe-1.png)

Set `alpha_power = 1` in the same layer for a linear fade. At half the
cutoff, the voxel is then 50% opaque, compared with 25% for the
quadratic default (`alpha_power = 2`) and 12.5% for a steeper fade
(`alpha_power = 3`). Choose one cutoff and power for panels you intend
to compare, and report both in the caption. The cutoff sets the display
opacity. To indicate which voxels pass a statistical correction, draw
the outline from the corresponding analysis mask.

Use `alpha_cutoff` when you have a specific magnitude at which the layer
should become fully opaque. Choose `alpha_scale` when you want to
transform the statistic, set a minimum opacity, or customize the legend.
With an explicit scale, map `abs(z)` to treat negative and positive
responses of equal magnitude alike. Mapping `z` directly lets the scale
distinguish their signs.

An effect estimate and its uncertainty can also vary independently. The
next example constructs two illustrative regions with equal peak effect
magnitudes in percent BOLD signal change. The standard errors are larger
on the right. We calculate a two-sided z statistic and a separate
Benjamini–Hochberg false discovery rate (FDR) mask across the synthetic
volume.

``` r

dims <- c(41, 41, 7)
grid <- expand.grid(x = seq(-2, 2, length.out = dims[1]),
                    y = seq(-2, 2, length.out = dims[2]),
                    z = seq(-1, 1, length.out = dims[3]))
effect <- with(grid, 0.8 * (exp(-((x + 0.9)^2 + y^2 + z^2) / 0.45) -
                            exp(-((x - 0.9)^2 + y^2 + z^2) / 0.45)))
z_stat <- effect / ifelse(grid$x < 0, 0.16, 0.32)
q <- p.adjust(2 * pnorm(-abs(z_stat)), method = "BH")
as_image <- function(x) RNifti::asNifti(array(as.numeric(x), dims))
maps <- list(effect = as_image(effect), z = as_image(z_stat), fdr = as_image(q <= 0.05))
```

For a study, supply your aligned effect image, unthresholded statistic,
and corrected mask under the corresponding names. The color bar carries
the effect units, the opacity key gives the statistic magnitude, and the
mask determines which regions receive an outline. A named contrast
created by
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
can also supply the alpha mapping.

``` r

effect_plot <- ggbrain(bg_color = "white") +
  images(maps) + slices("k = 4") +
  geom_brain("effect", aes(fill = value, alpha = z), alpha_cutoff = 3, alpha_power = 2,
             fill_scale = scale_fill_gradient2("BOLD change (%)"),
             breaks = function(...) c(-0.75, -0.5, 0, 0.5, 0.75)) +
  geom_outline("fdr[fdr > 0]", color = "black", size = 1)
plot(effect_plot)
```

![Color shows synthetic effect estimates in percent BOLD signal change.
Opacity increases quadratically (power 2) up to \|z\| = 3 and stays at 1
above it. Black outlines mark voxels surviving two-sided BH FDR
correction at q ≤ 0.05 across the
volume.](ggbrain_introduction_files/figure-html/transparent-effect-1.png)

Color shows synthetic effect estimates in percent BOLD signal change.
Opacity increases quadratically (power 2) up to \|z\| = 3 and stays at 1
above it. Black outlines mark voxels surviving two-sided BH FDR
correction at q ≤ 0.05 across the volume.

#### Comparing signed and absolute prediction error

In [Hallquist et al. (2024)](https://doi.org/10.1126/sciadv.adj2219),
participants learned when to respond during a four-second clock trial to
earn rewards. The signed reward prediction error indicates whether
feedback was better or worse than the model expected. The absolute error
measures how far the outcome was from expectation in either direction.
For example, errors of −4 and +4 both have a magnitude of 4. The maps
show group-level BOLD associations with those trial-level regressors.
Both maps can have negative *z* statistics: blue indicates lower BOLD
activity as the corresponding regressor increases.

First, plot the original unthresholded maps on matched axial slices with
one color scale. The underlay has been aligned to the study’s 2.3 mm
grid.

``` r

pe_slices <- c("z = -6.7", "z = 48.5")
pe_scale <- scale_fill_gradient2("Group z", low = "#20629C", mid = "#F7F3E9",
                                 high = "#9D350B", limits = c(-10, 10))
pe_base <- ggbrain(bg_color = "white", text_color = "black") +
  slices(pe_slices) +
  geom_brain("underlay", unify_scales = FALSE) +
  annotate_coordinates(placement = "panel", x = "middle", y = "bottom", hjust = 0.5, size = 3)

pe_view <- function(overlay) {
  pe_base + images(c(underlay = pe_underlay, overlay = overlay)) +
    geom_brain("overlay", fill_scale = pe_scale, unify_scales = FALSE) +
    annotate_orientation(show = c("L", "R"), size = 2.8) +
    render()
}

signed <- pe_view(pe_unthresholded)
absolute <- pe_view(abspe_unthresholded)
wrap_plots(signed[[1]] + labs(title = "Signed PE"),
           absolute[[1]] + labs(title = "Absolute PE"),
           signed[[2]], absolute[[2]], ncol = 2, guides = "collect") &
  theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
```

![Unthresholded feedback-phase z statistics for signed and absolute
reward prediction error. Within each row, both maps show the same axial
location in MNI
millimeters.](ggbrain_introduction_files/figure-html/pe-comparison-1.png)

Unthresholded feedback-phase z statistics for signed and absolute reward
prediction error. Within each row, both maps show the same axial
location in MNI millimeters.

#### Defining an arithmetic layer

Use
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
to calculate a descriptive difference between the unthresholded *z*
statistics. Subtraction compares the two displayed statistics voxel by
voxel. A statistical test of the difference between regression
coefficients requires a model contrast and its uncertainty.

``` r

pe_statistics <- pe_base +
  images(c(underlay = pe_underlay, pe = pe_unthresholded, abspe = abspe_unthresholded))

pe_difference <- pe_statistics +
  define(diff := pe - abspe) +
  geom_brain("diff", fill_scale = scale_fill_gradient2("Signed z minus absolute z"),
             unify_scales = FALSE)

plot(pe_difference)
```

![](ggbrain_introduction_files/figure-html/pe-z-difference-1.png)

For a single layer, the same calculation can be written inline as
`geom_brain("diff := pe - abspe")`. A named definition can also be
reused with voxel subsetting, for example `geom_brain("diff[diff > 3]")`
to display differences above a chosen plotting cutoff.

Named and inline contrasts use the full native voxel grid. For example,
`define(active := pe[abs(pe) > 3])` thresholds the original voxels
before slice extraction. With `target_resolution(1)`, ggbrain
interpolates the thresholded image for display. Pixels along its edges
may have magnitudes below 3. Cluster membership, peak locations, and
counts still refer to the native voxels. Use a logical contrast such as
`define(mask := abs(pe) > 3)` for a binary mask that stays discrete when
resized.

#### Mapping overlap after correction

Use `case_when()` to classify voxels retained in the corrected signed
map, absolute map, or both. The study used probabilistic threshold-free
cluster enhancement (pTFCE) with whole-brain familywise-error-corrected
*p* \< .05. Nonzero values in the corrected files identify retained
voxels in either tail. The first matching condition takes precedence.
Unmatched voxels remain `NA`.

``` r

pe_overlap <- pe_base +
  images(c(underlay = pe_underlay, pe = pe_corrected, abspe = abspe_corrected)) +
  define(pe_class := case_when(
    pe != 0 & abspe != 0 ~ "Both maps",
    pe != 0 ~ "Signed only",
    abspe != 0 ~ "Absolute only"
  )) +
  geom_brain("pe_class", fill_scale = scale_fill_manual(
    "Retained voxels",
    values = c("Both maps" = "#DFA126", "Signed only" = "#007B91", "Absolute only" = "#995298")
  ))

plot(pe_overlap)
```

![](ggbrain_introduction_files/figure-html/pe-overlap-1.png)

The dorsal slice shows shared frontoparietal territory as well as a
broader signed footprint. The ventral slice also shows absolute-only
territory in posterior cortex. Each category describes where the study
threshold retained a voxel. A between-regressor contrast answers whether
the effects differ.

The categories are stored as factor levels for discrete fill scales such
as `scale_fill_brewer()` and `scale_fill_manual()`. Internally, integer
codes support image-processing operations. The original semicolon syntax
also uses first-match precedence.

``` r

define(paste(
  "pe_class :=",
  "both = pe != 0 & abspe != 0;",
  "signed = pe != 0;",
  "absolute = abspe != 0"
))
```

### Add outlines

In addition to filling in regions with colors, brain plots often benefit
from being able to outline, rather than fill, regions. This is
accomplished using
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).
This geometry finds the boundaries of distinct clusters in the
image/contrast and traces the boundaries with a line of some thickness
(controlled by `size`).

For continuous images (e.g., z-statistics), one typically *sets* the
outline color using `geom_outline(color="cyan")` or whatever color is
desired. This draws the outlines for non-NA voxels in a single color.
For categorical images (e.g., anatomical or functional atlases), it may
be useful to map the color of the outlines to a categorical label such
as network or region. This is accomplished with
`geom_outline(mapping=aes(color=roi_name))` or whatever column in the
data corresponds to the categories one wishes to draw with different
colors.

Here we outline voxels where the unthresholded signed reward
prediction-error statistic has \\\|z\| \> 3\\. This is an illustrative
display cutoff.

``` r

gg_obj <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  geom_brain(definition = "underlay") +
  geom_outline(definition = "pe[abs(pe) > 3]", size = 1, color = "cyan")

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-21-1.png)

### Show cluster identity and size

`geom_brain("regions")` assigns a discrete color to each cluster. Map
`cluster_label` to include the voxel count in the legend, or print it
with
`geom_region_text("regions", aes(label = cluster_label, color = side))`.
This example filters membership to the three largest clusters before
drawing. The same filter can be reused by several layers.

``` r

categorical <- analysis +
  define(top3 := regions[regions.rank <= 3]) +
  slices(cluster_slices("regions", n = 3, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("top3", aes(fill = cluster_label), name = "PE clusters")
plot(categorical)
```

![](ggbrain_introduction_files/figure-html/cluster_labels-1.png)

### Styling a figure and editing its panels

A ggbrain specification can hold both the slice selection and the
arrangement of the figure. Here
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
selects four views and `plot_layout()` arranges them in two columns. You
can still add layers after choosing the layout.

``` r

brain_plot <- ggbrain() +
  slices(c("x = -2", "x = 2", "y = 40", "z = 15")) +
  plot_layout(ncol = 2) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  geom_brain("underlay") +
  geom_outline("pe[abs(pe) > 3]", size = 1, color = "cyan")

brain_plot
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-22-1.png)

Use `labs()` for the figure title, subtitle and caption. Each field you
supply replaces the previous value, including a title supplied to
[`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md).
For example, `styled + labs(subtitle = NULL)` removes only the subtitle.
Use `slices(title = ..., subtitle = ...)` for individual panel titles
and subtitles.

``` r

styled <- brain_plot +
  labs(title = "Signed prediction error", subtitle = "Absolute z above 3") +
  theme(plot.title = element_text(face = "bold")) +
  plot_annotation(tag_levels = "A") +
  annotate_coordinates()

styled
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-23-1.png)

Printing draws the figure and leaves `styled` editable. Both
`render(styled)` and `styled + render()` return a patchwork. Assign it
to a variable to postpone display. For example,
`figure <- render(styled)` lets you extract the first ggplot with
`figure[[1]]`. At that point patchwork applies `+ theme(...)` or
`+ labs(...)` to the last panel. Use `& theme(...)` for all panels of a
rendered figure.

### Comparing two figures

Use `+` to add layers to one specification. Use `|` to place complete
figures side by side or `/` to stack them. Each figure keeps its own
slice layout. Here the two views show the same slices, and only the
second adds an outline. Parenthesize the pair before adding a title so
it describes the comparison.

``` r

anatomy <- ggbrain(base_size = 11) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  slices(c("z = 15", "z = 40")) +
  geom_brain("underlay")

outlined <- anatomy + geom_outline("pe[abs(pe) > 3]", color = "cyan")
comparison <- ((anatomy + labs(title = "Anatomy")) |
               (outlined + labs(title = "Absolute z above 3"))) +
  labs(title = "Signed prediction error") +
  plot_annotation(tag_levels = "A")
comparison
```

![](ggbrain_introduction_files/figure-html/compare-views-1.png)

Printing, saving and rendering leave the composition editable. To style
the outer figure, use `comparison + theme(...)`. To apply the theme to
each montage as well, use `comparison & theme(...)`.

## Saving ggbrain plots to file

Pass the specification directly to `ggsave()` to include the figure
settings. If you edit a rendered patchwork, save that object to include
those edits.

``` r

td <- tempdir()
ggsave(file.path(td, "brain.pdf"), plot = styled, width = 8, height = 6)
```

When working with an open graphics device, use
[`print()`](https://rdrr.io/r/base/print.html) or
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) to draw the
figure. Both return invisibly.
[`print()`](https://rdrr.io/r/base/print.html) returns the original
specification and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns the
rendered patchwork.

``` r

pdf(file.path(td, "brain-with-coordinates.pdf"), width = 8, height = 6)
print(brain_plot + annotate_coordinates())
invisible(dev.off())
```

Like with standard `ggplot`, one of the beautiful aspects of saving
files in vector formats such as PDF is that you can open and edit the
elements of the plot using vector editors like Adobe Illustrator or
Inkscape!

One small note: some PDF viewers will automatically interpolate the
‘raster’ parts of a PDF, leading the image to look blurry even though it
isn’t really so. I have seen this in recent version of Apple Preview
(which is otherwise a nice piece of software). Thus, if you want to see
precisely how your PDFs look coming out of `ggbrain`, I would suggest
opening them in Adobe Acrobat Viewer.

## Publication cluster tables and Word export

Cognitive neuroscience manuscripts routinely pair slice figures with a
summary table of cluster extents, peak coordinates, local sub-peaks, and
anatomical labels.
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
is a pure extractor on a `ggbrain` object—so passing `brain` to
`cluster_table(brain)` extracts Table 1 using the exact same thresholded
contrast, connectivity (`nn`), and sidedness (`bisided` vs. `two_sided`)
as Figure 1 while leaving `brain` intact and plottable via `plot(brain)`
or `render(brain)`.

A named statistic also works without any plotting layers. The example
below adds atlas labels and sub-peaks at reporting time. Name the
analysis with `define(regions := cluster_voxels(active))` even when you
only need a table.

``` r

atlas_file <- system.file("extdata", "Schaefer_200_7networks_2009c_pe_grid.nii.gz", package = "ggbrain")
atlas_labs <- read.csv(system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain"))
atlas_labs$value <- atlas_labs$roi_num

pe_spec <- ggbrain() +
  images(
    c(underlay = pe_underlay, pe = pe_corrected, atlas = atlas_file),
    labels = list(atlas = atlas_labs)
  ) +
  define(active := pe[pe != 0]) +
  define(regions := cluster_voxels(active, min_clust_size = 40))

pe_clusters <- cluster_table(
  pe_spec,
  stat = "regions",
  atlas = "atlas",
  label_column = "schaefer_region",
  subpeaks = TRUE,
  min_peak_dist = 16,
  max_subpeaks = 2
)

knitr::kable(format_cluster_table(pe_clusters, stat_name = "z", coord_digits = 0))
```

| Cluster | Region | Hemi | Side | k | Volume (mm^3) | Peak x | Peak y | Peak z | z | Atlas Overlap |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|
| 1 | 9 | Bilateral | positive | 34163 | 415661 | -35 | -93 | -7 | 13.28 |  |
|  | 3 | L |  |  |  | -42 | -70 | -14 | 12.74 |  |
|  | Post1 | R |  |  |  | 41 | -61 | -11 | 12.44 |  |
| 2 | FEF2 | R | positive | 184 | 2239 | 29 | 1 | 65 | 5.86 | FEF2 (34.2%), PFCl7 (26.1%), PFCm6 (17.9%) |
|  | PFCm6 | R |  |  |  | 32 | 11 | 51 | 5.45 |  |
| 3 | PFC12 | L | positive | 73 | 888 | -26 | 13 | 60 | 5.56 | PFC12 (72.6%), PFC9 (17.8%), PFC13 (8.2%) |
|  | PFC9 | L |  |  |  | -19 | 31 | 55 | 5.47 |  |
| 4 | 9 | L | negative | 60 | 730 | -14 | -102 | 16 | -6.26 | 14 (48.3%), 9 (28.3%), 13 (21.7%) |

Notice that
[`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
also attaches a concise methods footnote in
`attr(pe_clusters, "table_note")` summarizing the connectivity,
sidedness, extent threshold, coordinate space, sub-peak separation, and
atlas.

To format the table in APA / booktabs style with coordinate spanner
headers (`Peak (mm)`) and export directly to Microsoft Word (`.docx`),
HTML (`.html`), or CSV (`.csv`), use
`format_cluster_table(..., output = "flextable")` and
[`save_cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/save_cluster_table.md)
(which use the optional `flextable` and `officer` packages):

``` r

# APA / booktabs flextable with Peak (mm) spanner header and Note. footer
ft <- format_cluster_table(
  pe_clusters,
  stat_name = "z",
  coord_digits = 0,
  output = "flextable"
)

# Export directly to a Word document, HTML file, or CSV
save_cluster_table(
  pe_clusters,
  path = "Table1_PE_clusters.docx",
  title = "Table 1. Reward Prediction Error Activation Clusters",
  stat_name = "z",
  coord_digits = 0
)
save_cluster_table(pe_clusters, path = "Table1_PE_clusters.csv", stat_name = "z")
```

## Next steps

Now that you understand the basics of `ggbrain` plots, I encourage you
to read the [ggbrain
aesthetics](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_aesthetics.md)
vignette, which provides more detailed guidance about how to clean up
the appearance of brain displays and to add more complex annotations.
