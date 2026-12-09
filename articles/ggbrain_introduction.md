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

print(c(underlay_2mm, feedback_onset_2mm, echange_overlay_2mm, pe_overlay_2mm, abspe_overlay_2mm))
```

    ## [1] "/home/runner/work/_temp/Library/ggbrain/extdata/mni_template_2009c_2mm.nii.gz"     
    ## [2] "/home/runner/work/_temp/Library/ggbrain/extdata/feedback_onset_2mm.nii.gz"         
    ## [3] "/home/runner/work/_temp/Library/ggbrain/extdata/echange_ptfce_fwep_0.05_2mm.nii.gz"
    ## [4] "/home/runner/work/_temp/Library/ggbrain/extdata/pe_ptfce_fwep_0.05_2mm.nii.gz"     
    ## [5] "/home/runner/work/_temp/Library/ggbrain/extdata/abspe_ptfce_fwep_0.05_2mm.nii.gz"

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
Evaluate contrasts on native voxels  define() or inline expressions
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

gg_obj <- gg_obj + images(c(underlay = underlay_2mm))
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
  images(c(underlay = underlay_2mm, echange = echange_overlay_2mm))
```

Or you can add many images in independent `images` steps. Note that the
order of addition is not important.

``` r

gg_obj <- ggbrain() +
  images(c(underlay = underlay_2mm)) +
  images(c(echange = echange_overlay_2mm))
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
overlay. The default, `slice_at = "center_of_mass"`, places the slice at
the cluster’s center of mass. Use `slice_at = "peak"` to show the voxel
with the strongest absolute statistic, or `slice_at = "nearest"` to show
the cluster voxel nearest its center of mass in millimeters. The
nearest-voxel option is useful when the center of an irregular cluster
lies in the surrounding background.

There are two supported ways to supply a contrast to
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md):

1.  Put the complete expression directly in `definition`. This inline
    pathway works both inside a
    [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
    pipeline and in an immediate call that supplies `images` directly.
2.  Create a reusable named contrast upstream with
    [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md),
    then reference that name in `cluster_slices(definition = ...)`.
    Because
    [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
    belongs to the parent plot specification, the same contrast can also
    be used by
    [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
    and other downstream layers.

The following example uses the first pathway, an inline masking
expression:

``` r

t1      <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
overlay <- system.file("extdata", "pe_ptfce_fwep_0.05_2mm.nii.gz", package = "ggbrain")

gg <- ggbrain() +
  images(c(underlay = t1, overlay = overlay)) +
  slices(cluster_slices(
    definition     = "overlay[abs(overlay) > 3]",
    nclusters      = 4,
    min_clust_size = 40,
    plane          = "axial",
    outline        = TRUE,              # auto-add outline layer for clusters
    outline_size   = 2L,
    outline_scale  = scale_fill_manual( # optional: supply your own palette/limits
      values = c("1" = "gold", "2" = "cyan", "3" = "magenta", "4" = "limegreen"),
      limits = c("1", "2", "3", "4")
    )
  )) +
  geom_brain("underlay") +
  geom_brain(definition = "overlay[abs(overlay) > 3]", name = "Activation")

plot(gg)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-14-1.png)

For the second pathway, move the expression into
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
and refer to its name from both
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
and
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md):

``` r

gg <- ggbrain() +
  images(c(underlay = t1, overlay = overlay)) +
  define(active := overlay[abs(overlay) > 3]) +
  slices(cluster_slices(
    definition     = "active",
    nclusters      = 4,
    min_clust_size = 40,
    plane          = "axial",
    outline        = TRUE
  )) +
  geom_brain("underlay") +
  geom_brain("active", name = "Activation")

plot(gg)
```

Key points:

- With the inline pathway, `definition` contains the complete image or
  contrast expression, such as `"overlay[abs(overlay) > 3]"` or
  `"(a - b)[abs(a - b) > 2]"`.
- With the named pathway, call
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  upstream and pass that contrast name to
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md).
- Every source image referenced by either pathway must be added using
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md).
- `outline = TRUE` adds a
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  layer using the cluster IDs as categorical values. Provide
  `outline_scale` for a custom palette/legend, or `outline_color`
  (single value) for a fixed outline. Set `outline_show_legend` to force
  or suppress the outline legend.

For a table of the clusters used in a rendered figure, call
`gg$get_cluster_data()` after `render(gg)` or `plot(gg)`. To inspect
clusters before building a plot, supply the image paths directly. The
result contains both a table and a character vector of coordinates.

``` r

selected <- cluster_slices(
  images = c(overlay = pe_overlay_2mm), definition = "overlay[abs(overlay) > 3]",
  nclusters = 4, min_clust_size = 40, slice_at = "peak"
)
selected$cluster_data[, c("size", "side", "slice_coord", "slice_value")]
```

    ##    size     side slice_coord slice_value
    ## 1 41494 positive      k = 37   12.994832
    ## 2   779 positive      k = 50    7.056568
    ## 3   667 positive      k = 53    9.541517
    ## 4    44 negative      k = 48   -6.201405

Use `slices(selected$coordinates)` to reuse those locations. For
automatic outlines, use the deferred form
`slices(cluster_slices(..., outline = TRUE))` shown above.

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
  images(c(underlay = underlay_2mm, overlay = echange_overlay_2mm)) +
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

![](ggbrain_introduction_files/figure-html/unnamed-chunk-19-1.png)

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

![](ggbrain_introduction_files/figure-html/unnamed-chunk-20-1.png)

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

![](ggbrain_introduction_files/figure-html/unnamed-chunk-21-1.png)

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

![](ggbrain_introduction_files/figure-html/unnamed-chunk-22-1.png)

#### Transparent thresholding

An unthresholded map lets the reader see whether a cluster sits in a
broader pattern of positive or negative responses. Here the
feedback-onset z statistic controls both color and opacity. At
`|z| = 1.5` the overlay is 25% opaque. At `|z| >= 3` it is fully opaque.
The black outline marks this illustrative voxelwise cutoff. The same
opacity rule applies across slices. Start with the full statistic image
because a thresholded file has already lost the values needed for the
fade. [Taylor et al. (2026)](https://doi.org/10.1038/s41592-026-03206-7)

``` r

onset_plot <- ggbrain(bg_color = "white") +
  images(c(underlay = underlay_2mm, z = feedback_onset_2mm)) +
  slices(c("z = 15", "z = 35")) +
  geom_brain("underlay") +
  geom_brain("z", alpha_cutoff = 3, fill_scale = scale_fill_gradient2("z")) +
  geom_outline("z[abs(z) >= 3]", outline = "black", size = 1)
plot(onset_plot)
```

![](ggbrain_introduction_files/figure-html/transparent-onset-1.png)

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
  geom_outline("fdr[fdr > 0]", outline = "black", size = 1)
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

#### Defining a contrast layer

Named and inline contrasts use the full native voxel grid. For example,
`define(active := pe[abs(pe) > 3])` thresholds the original voxels
before slice extraction. With `target_resolution(1)`, ggbrain
interpolates the thresholded image for display. Pixels along its edges
may have magnitudes below 3. Cluster membership, peak locations, and
counts still refer to the native voxels. Use a logical contrast such as
`define(mask := abs(pe) > 3)` for a binary mask that stays discrete when
resized.

The `ggbrain` package also supports full contrasts in which images can
be added, subtracted, multiplied, or divided. For example, one might
wish to see the difference between one activation map and another. Of
course, many such contrasts can be computed in the GLM estimation, but
it is often useful to compute certain contrasts after the fact.

For example, what if we have signed and absolute reward prediction error
maps from a simple reinforcement learning paradigm? We might be
interested to look at areas that are more strongly modulated by signed
than absolute PEs.

These contrasts can either be defined inline within the `definition`
field of `geom_brain` or `geom_outline`. Or, they can be added to the
`ggbrain` object in advance using the
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
function.

``` r

gg_obj <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = underlay_2mm, pe = pe_overlay_2mm, abspe = abspe_overlay_2mm)) +
  slices(c("x = 10", "y = 50", "z = 15")) +
  define(diff := pe - abspe) +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "diff", fill_scale = scale_fill_bisided(symmetric = FALSE), show_legend = TRUE)

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-23-1.png)

An equivalent plot would be achieved by including the definition inline:

``` r

gg_obj <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = underlay_2mm, pe = pe_overlay_2mm, abspe = abspe_overlay_2mm)) +
  slices(c("x = 10", "y = 50", "z = 15")) +
  geom_brain(definition = "diff := pe - abspe", fill_scale = scale_fill_bisided(symmetric = FALSE), show_legend = TRUE)
```

The advantage of
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
is that you can re-use and modify contrasts in multiple layers. Here, we
subset the difference to only voxels where the PE - abs(PE) contrast is
strongly in favor of signed PEs (i.e., positive difference in the
z-statistic \> 3).

``` r

gg_obj <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = underlay_2mm, pe = pe_overlay_2mm, abspe = abspe_overlay_2mm)) +
  slices(c("x = 10", "y = 50", "z = 15")) +
  define(diff := pe - abspe) +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "diff[diff > 3]", fill_scale = scale_fill_distiller("PE > absPE", palette="Reds"), show_legend = TRUE)

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-25-1.png)

#### Conjunction analysis

Use `case_when()` to define a categorical conjunction map. Each clause
has the form `logical expression ~ "category"`. As with
[`dplyr::case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html),
clauses are evaluated from left to right and the first matching category
takes precedence. Quoted category names can contain spaces and
punctuation. Voxels that do not match any clause remain `NA`; use a
final `TRUE ~ "Other"` clause to assign a fallback category.

``` r

gg_obj <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = underlay_2mm, pe = pe_overlay_2mm, abspe = abspe_overlay_2mm)) +
  slices(c("x = 10", "y = 50", "z = 15")) +
  define(pe_conjunction := case_when(
    pe > 3 & abspe > 3 ~ "Both",
    pe > 3 ~ "Signed PE",
    abspe > 3 ~ "Absolute PE"
  )) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "pe_conjunction",
    fill_scale = scale_fill_brewer("Threshold category", palette = "Set2")
  )

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-26-1.png)

Internally, the conjunction retains integer codes in its `value` column
so that image-processing operations continue to work. The category names
(`Both`, `Signed PE`, and `Absolute PE` above) are stored as factor
levels and are used automatically for the fill mapping. Consequently,
discrete scales such as `scale_fill_brewer()` and `scale_fill_manual()`
can be supplied directly. If no fill scale is supplied, `ggbrain`
chooses its default categorical palette.

The original semicolon syntax remains supported:

``` r

define(paste(
  "pe_conjunction :=",
  "both = pe > 3 & abspe > 3;",
  "signed_pe = pe > 3;",
  "absolute_pe = abspe > 3"
))
```

The semicolon form follows the same first-match precedence as
`case_when()`. Place more specific conditions before broader conditions
when categories can overlap.

### Add outlines

In addition to filling in regions with colors, brain plots often benefit
from being able to outline, rather than fill, regions. This is
accomplished using
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).
This geometry finds the boundaries of distinct clusters in the
image/contrast and traces the boundaries with a line of some thickness
(controlled by `size`).

For continuous images (e.g., z-statistics), one typically *sets* the
outline color using `geom_outline(outline="cyan")` or whatever color is
desired. This draws the outlines for non-NA voxels in a single color.
For categorical images (e.g., anatomical or functional atlases), it may
be useful to map the color of the outlines to a categorical label such
as network or region. This is accomplished with
`geom_outline(mapping=aes(outline=roi_name))` or whatever column in the
data corresponds to the categories one wishes to draw with different
colors.

Here, we might wish to outline voxels whose z-statistics exceed \\\|z\|
\> 3\\ for the feedback onset regressor. These voxels represent areas
that are sensitive to the onset of the feedback phase of the
reinforcement learning trial.

``` r

gg_obj <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = underlay_2mm, onset = feedback_onset_2mm)) +
  geom_brain(definition = "underlay") +
  geom_outline(definition = "onset[abs(onset) > 3]", size = 1, outline = "cyan")

plot(gg_obj)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-28-1.png)

### Clusterized categorical layers

If you want to clusterize an image (i.e., find clusters of contiguous
voxels) and display the clusters themselves as a categorical fill
(rather than a continuous overlay), use
[`geom_brain_clusterized()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain_clusterized.md).
It clusters a definition into the top N clusters, adds a labeled image,
and draws it as a categorical layer; it does *not* add slices
automatically (that is done with
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md),
as noted above)

``` r

gg <- ggbrain() +
  images(c(underlay = underlay_2mm, overlay = pe_overlay_2mm)) +
  slices("z = 0") +
  geom_brain("underlay") +
  geom_brain_clusterized(
    definition     = "overlay[abs(overlay) > 3]",
    name           = "PE clusters",
    nclusters      = 3,
    min_clust_size = 40,
    fill_scale     = scale_fill_manual(values = c("1" = "red", "2" = "blue", "3" = "green")),
    cluster_info   = c("number", "voxels") # legend labels: e.g., "1: 1312 voxels"
  )

plot(gg)
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-29-1.png)

Tips:

- Combine with
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  to choose where to view the clusters.
- `cluster_info` controls legend labels (`"number"`, `"voxels"`,
  `"size"` in mm^3).
- `show_legend` toggles the cluster legend; `fill_scale` lets you set
  your own palette/limits.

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
  images(c(underlay = underlay_2mm, onset = feedback_onset_2mm)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "onset[abs(onset) > 3]", size=1, outline="cyan")

class(gg_obj)
```

    ## [1] "ggb" "R6"

``` r

# note the different class after render
gg_obj <- ggbrain() +
  slices(c("x = -2", "x=2", "y = 40", "z = 15")) +
  images(c(underlay = underlay_2mm, onset = feedback_onset_2mm)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "onset[abs(onset) > 3]", size=1, outline="cyan") +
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

![](ggbrain_introduction_files/figure-html/unnamed-chunk-31-1.png)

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
  images(c(underlay = underlay_2mm, onset = feedback_onset_2mm)) +
  geom_brain(definition="underlay") +
  geom_outline(definition = "onset[abs(onset) > 3]", size=1, outline="cyan")

# display the rendered plot with an overall title
render(brain_plot) + plot_annotation(title = "Overall")
```

![](ggbrain_introduction_files/figure-html/unnamed-chunk-32-1.png)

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

You can call `cluster_table(brain)` on an existing plot specification
(inheriting its
[`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
or
[`geom_brain_clusterized()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain_clusterized.md)
settings), or build a lightweight no-plot specification with the same
`+` grammar (omitting
[`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
and
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)):

``` r

atlas_file <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")
atlas_labs <- read.csv(system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain"))
atlas_labs$value <- atlas_labs$roi_num

pe_spec <- ggbrain() +
  images(
    c(underlay = underlay_2mm, pe = pe_overlay_2mm, atlas = atlas_file),
    labels = list(atlas = atlas_labs)
  ) +
  define(active := pe[abs(pe) > 3])

pe_clusters <- cluster_table(
  pe_spec,
  definition = "active",
  min_clust_size = 40,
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
| 1 | 9 | Bilateral | positive | 41494 | 331952 | -34 | -94 | -6 | 12.99 |  |
|  | 3 | L |  |  |  | -42 | -70 | -14 | 12.64 |  |
|  | Post1 | R |  |  |  | 42 | -60 | -12 | 12.32 |  |
| 2 | PFCl4 | R | positive | 779 | 6232 | 44 | 34 | 20 | 7.06 | PFCl4 (45.8%), PFCl3 (37.7%), PFCl5 (10.7%) |
|  | PFCl3 | R |  |  |  | 40 | 46 | 6 | 6.39 |  |
|  | PFCl5 | R |  |  |  | 38 | 42 | 34 | 5.67 |  |
| 3 | PrCv1 | R | positive | 667 | 5336 | 46 | 8 | 26 | 9.54 | PrCv1 (74.2%), PFCl7 (10.2%), PFCl4 (6.7%) |
| 4 | 9 | L | negative | 44 | 352 | -14 | -102 | 16 | -6.20 | 14 (38.6%), 9 (36.4%), 13 (22.7%) |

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
