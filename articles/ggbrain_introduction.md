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

At this point, trying to plot the `ggbrain` yields a warning given that
no data or geometric layers have been added.

``` r

plot(gg_obj)
```

    ## Warning in self$render(guides): No brain layers added to this object yet. Use +
    ## geom_brain() or + geom_outline() to add.

Consistent with the `ggplot2` approach, additional elements can be added
using the `+` operator, as we elaborate below. The main thing to know at
this point is that **you need to add all ggbrain-specific elements
before adding typical ggplot components such as `theme()`**.

You can add
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
and
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
in either order. Drawing order matters for image layers, so add the
anatomical underlay before the statistical overlay.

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
`mapping = aes(fill = ..., alpha = ...)` still run at the draw stage
after resampling, so put nonlinear transforms such as `abs(pe)` in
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
  geom_brain("regions", mapping = aes(fill = cluster_id)) +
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

Now that we have defined the images to read and the slices to render, we
need to map the numeric values in the slices to the points on the plot.
This is achieved by
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md),
which is essentially an extension of `geom_raster()` from `ggplot2`. The
numeric values in the slices fill squares on the plot, essentially
forming ‘pixels’.

As with standard `ggplot2` objects, the fill color of these pixels is
determined by a `scale_fill_*` scale, allowing you to have fine control
over the coloration.

Extending `geom_raster()`, the
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
layer supports the following standards:

- `interpolate`: if TRUE, `geom_raster` smooths the layer, rather than
  rendering discrete squares.
- `alpha`: A number between 0 and 1 controlling the alpha transparency
  of the layer
- `show_legend`: If TRUE (default), a legend mapping the numeric values
  to a color scale is included in the panel
- `fill`: A color to be used to fill all non-NA pixels. In ggplot2
  terms, this is ‘setting’ the color of all pixels, as opposed to
  ‘mapping’ the color to the numeric value via a scale.
- `mapping`: The aesthetic mapping between the data and the raster
  layer. In general, the default of `aes(fill=value)` should be retained
  for parametric layers (i.e., where the color of pixels should map to a
  continuous scale). But as detailed in a subsequent section, the fill
  can mapped to label columns in a categorical image (e.g., atlas).

Relative to standard ggplot2 conventions, the use of
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
requires that you specify details about the fill color scale when the
layer is added. This results from the fact that `ggbrain` objects re-use
the ‘fill’ geometry when layers are overlaid. For example, if you have
an anatomical underlay with a grayscale fill and a statistical overlay
with a color fill, each layer needs to have its own fill scale (with a
`scale_fill_*` object). This is achieved internally using the
`ggnewscale` package.

The ‘take-home message’ is that you need to specify fill scale
information as part of the
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
call. Here are the key arguments:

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

Now that we have `geom_*` layers in our `ggbrain` object, we can finally
plot our figure to see the result.

``` r

plot(gg_obj)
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
  geom_brain("effect", mapping = aes(fill = value, alpha = z), alpha_cutoff = 3, alpha_power = 2,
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
  geom_brain("top3", mapping = aes(fill = cluster_label), name = "PE clusters")
plot(categorical)
```

![](ggbrain_introduction_files/figure-html/cluster_labels-1.png)

### Converting to a ggplot object and displaying the plot

For reasons that are somewhat boring (having to do with how R handles S3
operators like `+`), the brain-related addition steps for `ggbrain`
object must come before generic `ggplot2` modifications of the plot. For
your `ggbrain` object to be a `ggplot` object, it must be *rendered*
using the
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
function. This function compiles the images, layers, and slices into the
requested plot and returns it as a `patchwork` object. The patchwork
package is extremely useful for combining ggplot objects in different
layouts. More details can be found here:
<https://patchwork.data-imaginist.com>.

In `ggbrain`, each panel is `ggplot` object and the panels are
composited using `wrap_plots` in patchwork.

The key message here is: place ggbrain-specific additions *before*
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
and ggplot-specific additions *afterwards*.

``` r

# without a render step
gg_obj <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "pe[abs(pe) > 3]", size=1, color="cyan")

class(gg_obj)
```

    ## [1] "ggb" "R6"

``` r

# note the different class after render
gg_obj <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "pe[abs(pe) > 3]", size=1, color="cyan") +
  render()

class(gg_obj)
```

    ## [1] "ggbrain_patchwork" "patchwork"         "ggplot2::ggplot"  
    ## [4] "ggplot"            "ggplot2::gg"       "S7_object"        
    ## [7] "gg"

Using the general approach provided by patchwork, we can add annotations
and aesthetic modifications to the overall plot using the
[`plot_annotation`](https://patchwork.data-imaginist.com/articles/guides/annotation.html).
Likewise, you can modify the overall theme information using the
`theme()` function, as articulated
[here](https://patchwork.data-imaginist.com/articles/guides/assembly.html#modifying-patches).

``` r

# add a different theme to all panels and add an overall title
gg_obj + plot_annotation(title="Overall title") & theme_minimal()
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-23-1.png)

Note that you don’t necessarily need to use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
at all. When you call
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a ggbrain
object, the render happens automatically behind the scenes, as you’ve
seen above. But if you want to modify the plot using ggplot or patchwork
functions such as `plot_annotation` or `theme`, you need to first
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
the plot so that the object is converted to a `patchwork`.

``` r

brain_plot <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = pe_underlay, pe = pe_unthresholded)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "pe[abs(pe) > 3]", size=1, color="cyan")

# display the rendered plot with an overall title
render(brain_plot) + plot_annotation(title = "Overall")
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-24-1.png)

``` r

# or you can also simply store the rendered plot into a separate object
rendered_gg <- render(brain_plot) + plot_annotation(title = "Overall")
```

Another point is that by keeping your plots as `ggbrain` objects – that
is not adding
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
– you can continue to add brain-related calls like
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
or
[`annotate_coordinates()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_coordinates.md)
to them. Thus, you may wish to use the
`render(brain_plot) + [ggplot2 stuff here]` approach above so that the
`ggbrain` object remains in its original form and can be modified prior
to display.

## Saving ggbrain plots to file

After you see your brain plot on the screen, you may soon wish to have
it as an image file for publications or presentation. As with standard
ggplot objects, you can use `ggsave()` or the usual graphics device
(e.g., `pdf`) and [`dev.off()`](https://rdrr.io/r/grDevices/dev.html)
approach from base R.

Note that if you pass a `ggbrain` object directly to `ggsave`, it will
complain that the plot is not a ggplot object. We can just pass a
rendered version like so:

``` r

td <- tempdir()
ggsave(filename=file.path(td, "my_brain_plot.pdf"), render(brain_plot), width=15, height=10)
```

``` r

pdf(file.path(td, "my_brain_plot_2.pdf"), width=10, height=10)
plot(brain_plot)
invisible(dev.off())
```

At present, the overall size of the plot may be different from the size
of the graphical output device. For example, if you specify a size such
as 9 x 6 inches, but the plot has an aspect ratio closer to 1:1, you’ll
have a lot of ‘white space’ around the plot. Intuitively, the `bg_color`
argument to the overall `ggbrain` call should capture this, but for
boring technical reasons that are not directly related to `ggbrain`, it
is not so simple. At present, to ensure that the entire background of
your plot uses the same color as the `ggplot` object, add the `bg`
argument to your output device, or use the `ggsave` command (as above),
which automatically uses the background color of the plot to extend to
the output device/file.

``` r

pdf(file.path(td, "my_brain_plot_2.pdf"), width=10, height=10, bg="gray80")
plot(gg_obj)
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
