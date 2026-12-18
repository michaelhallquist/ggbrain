# Working with annotations and labels in ggbrain

## Categorical images in ggbrain

Many visualizations of brain data rely on continuous-valued images
containing intensities or statistics. For example, we might wish to
visualize the *z*-statistics of a general linear model. These are
classic “statistical parametric maps.”

Yet, many images contain integers whose values represent a priori
regions of interest or clusters identified using familywise error
correction methods. Brain atlases are a common example of integer-valued
images. Here, we demonstrate the visualization of a cortical
parcellation developed by Schaefer and colleagues (2018).

Schaefer, A., Kong, R., Gordon, E. M., Laumann, T. O., Zuo, X.-N.,
Holmes, A. J., Eickhoff, S. B., & Yeo, B. T. T. (2018). Local-global
parcellation of the human cerebral cortex from intrinsic functional
connectivity MRI. *Cerebral Cortex, 28*, 3095-3114.

This version of the atlas contains 200 cortical parcels (in the paper,
they show 100-1000 parcels).

``` r

schaefer_img <- readNifti(schaefer200_atlas_file)
length(unique(as.vector(schaefer_img)))
```

    ## [1] 201

At a basic level, we can visualize this image in the same way as
continuous images, as described in the [ggbrain
introduction](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_introduction.md)
document.

``` r

gg_obj <- ggbrain() +
  images(c(underlay = underlay_file, atlas = schaefer200_atlas_file)) +
  slices(c("z = 30", "z=40")) +
  geom_brain(definition = "underlay", show_legend = TRUE, name="Anatomical") +
  geom_brain(definition = "atlas", name = "Parcel number")

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-2-1.png)

As we can see, however, the continuous values represent discrete parcels
in the atlas. Thus, we may wish to use a categorical/discrete color
scale to visualize things. As with base `ggplot2`, we can wrap the fill
column in `factor` to force conversion to a discrete data type.

Note that the numeric value of any image in a `ggbrain` object is always
called `value`. Thus, for `geom_brain` layers, the default aesthetic
mapping is `aes(fill = value)` (whereas `geom_outline` defaults to an
unmapped fixed stroke color and accepts
`aes(group = ..., color = ...)`).

``` r

gg_obj <- ggbrain() +
  images(c(underlay = underlay_file, atlas = schaefer200_atlas_file)) +
  slices(c("z = 30", "z=40")) +
  geom_brain(definition = "underlay") +
  geom_brain("atlas", aes(fill = factor(value)), name = "Parcel number",
             fill_scale = scale_fill_hue())

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-3-1.png)

This is a lot to take in! It’s not especially easy to resolve 70+
parcels by their color…

We could use use subsetting syntax in the layer definition to reduce the
number of parcels. For example, perhaps we’re interested in just the
first 20.

``` r

gg_obj <- ggbrain() +
  images(c(underlay = underlay_file, atlas = schaefer200_atlas_file)) +
  slices(c("z = 30", "z=40")) +
  geom_brain(definition = "underlay") +
  geom_brain("atlas[atlas < 20]", aes(fill = factor(value)), name = "Parcel number",
             fill_scale = scale_fill_hue())

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-4-1.png)

This is more manageable, though uninspiring.

## Mapping image values to labels

Categorical images typically contain one integer value at each voxel.
The values could be the cluster number from a clusterization procedure
(e.g., AFNI’s 3dClusterize), a region of interest from a
meta-analytically derived mask (e.g., NeuroSynth), or an atlas value
from a stereotaxic atlas (e.g., the Schaefer atlas used here).

Regardless, the conceptual view is that each integer in the image
represents a category of interest. Moreover, we may wish to label these
categories with more descriptive labels, not simply the integer value.
Thus, integers in an image give us the locations of regions to be
labeled, while a separate data table provides the integers \<-\> labels
mapping.

Our labels could be region names, intrinsic networks, or other features
we wish to highlight on the display. Regardless, there are two major
ways in which labels can be displayed on a `ggbrain` plot: mapping the
labels to colors displayed in the legend or adding text annotations at
the locations of the regions. We will review these two approaches in
turn.

First, however, let’s see how we tell `ggbrain` to merge labels with an
integer-valued NIfTI image. Above, we read in a CSV file containing
labels for regions in the Schaefer 200 parcellation. These were
generated in part using AFNI’s whereami command with the centroids of
each region serving as an input. This gives us automated labels that we
may wish to display on the plot. The CSV also contains a columns called
`network` that refers to the network mapping to the Yeo 2011 7-network
parcellation.

| roi_num | hemi |   x |   y |   z | network | MNI_Glasser_HCP_v1.0         |
|--------:|:-----|----:|----:|----:|:--------|:-----------------------------|
|       1 | L    | -24 | -53 |  -9 | Vis     | L_VentroMedial_Visual_Area_2 |
|       2 | L    | -24 | -76 | -13 | Vis     | L_Eighth_Visual_Area         |
|       3 | L    | -43 | -70 |  -9 | Vis     | L_Area_PH                    |
|       4 | L    | -10 | -66 |  -5 | Vis     | L_Third_Visual_Area          |
|       5 | L    | -25 | -94 | -11 | Vis     | L_Third_Visual_Area          |
|       6 | L    | -14 | -44 |  -3 | Vis     | L_PreSubiculum               |

The structure of this `data.frame` is relatively flexible. The primary
requirement is that it contain a column called `value` that maps to the
numeric value of the corresponding NIfTI image of interest. Here, we
have a column called `roi_num` that maps to the integer values in the
mask. So, we need to rename it to `value` for `ggbrain` to accept it as
a lookup table for labeling.

``` r

schaefer200_atlas_labels <- schaefer200_atlas_labels %>%
  dplyr::rename(value = roi_num)
```

Now that we have this, we can add the labels to the corresponding NIfTI
image. This step does not necessarily change the plot, but instead gives
us access to additional columns that we can use for labeling.

We use the `labels` argument with the `images` function.

``` r

gg_base <- ggbrain() +
  images(c(underlay = underlay_file)) +
  images(c(atlas = schaefer200_atlas_file), labels=schaefer200_atlas_labels) +
  slices(c("z = 30", "z=40")) +
  geom_brain(definition = "underlay")

gg_obj <- gg_base +
  geom_brain("atlas[atlas < 20]", aes(fill = factor(value)), name = "Parcel number",
             fill_scale = scale_fill_hue())

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-7-1.png)

Notice that I have broken up the addition of images to the object into
two `images` steps. This allows for an unambiguous mapping of the labels
to the singular NIfTI. An alternative is to use a named list of the
sort: `images(c(im1=file1, im2=file2), labels=list(im2=im2labels))`.

Also, the plot above is identical to our earlier plot. This is because
we have mapped the fill to the numeric value, not another column in the
labels file.

How about we use the labels from the Eickhoff-Zilles macro labels from
N27?

``` r

gg_obj <- gg_base +
  geom_brain("atlas[atlas < 20]", aes(fill = CA_ML_18_MNI), name = "Eickhoff-Zilles Label",
             fill_scale = scale_fill_hue())

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-8-1.png)

Notice how we went from four colors (one per number) in the previous
plot to three labels here. Why did this happen? The labels for the four
regions were not unique in the lookup atlas.

``` r

schaefer200_atlas_labels %>% filter(value %in% c(12, 13, 14, 18)) %>% select(value, CA_ML_18_MNI)
```

    ##   value                  CA_ML_18_MNI
    ## 1    12                   Left Cuneus
    ## 2    13                   Left Cuneus
    ## 3    14 Left Superior Occipital Gyrus
    ## 4    18       Left Rolandic Operculum

This highlights a useful point: there can be a one-to-many mapping
between labels and unique integer values in the NIfTI image. Indeed,
this is often an explicit goal. For example, what if we want to see the
Yeo 7 networks assignments for the nodes on these two slices?

(Note that I’m removing the filter `atlas < 20` here to let all of the
parcels on these slices get to play.)

``` r

gg_obj <- gg_base +
  geom_brain("atlas", aes(fill = network), name = "Yeo 7 Assignment")

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-10-1.png)

For up to 12 categories, the default fill palette is [ColorBrewer’s
“Set3”](https://colorbrewer2.org/#type=qualitative&scheme=Set3&n=12),
`scale_fill_brewer(palette = "Set3")`. Larger sets use an HCL palette
that supplies a color for every level.

What if we wanted to use the same coloration as in the original Yeo et
al. 2011 paper? These colors are provided in the
`Yeo2011_7Networks_ColorLUT.txt` file from
[FreeSurfer](https://surfer.nmr.mgh.harvard.edu/fswiki/CorticalParcellation_Yeo2011).

`ggbrain` provides
[`read_lut()`](https://michaelhallquist.github.io/ggbrain/reference/read_lut.md)
to parse standard FreeSurfer, ITK-SNAP, and FSL/FSLeyes color lookup
tables directly into a tidy `tibble` (`value`, `label`, `r`, `g`, `b`,
`color`)—automatically dropping background `value == 0` entries by
default—along with
[`scale_fill_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md)
for brain fills and
[`scale_color_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md)
for outline strokes. When an atlas NIfTI uses the same integer codes as
the LUT, you can pass the returned `tibble` straight to
`images(..., labels = lut)` and use `scale_fill_lut(lut)`. Here, we
attach the short network names used in our Schaefer lookup table
(`network`) and pass `by = "network"` to
[`scale_fill_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md):

``` r

yeo_lut <- read_lut(system.file("extdata", "Yeo2011_7Networks_ColorLUT.txt", package = "ggbrain"))
yeo_lut$network <- c("Vis", "SomMot", "DorsAttn", "SalVentAttn", "Limbic", "Cont", "Default")
yeo_lut
```

    ## # A tibble: 7 × 7
    ##   value label           r     g     b color   network    
    ##   <int> <chr>       <int> <int> <int> <chr>   <chr>      
    ## 1     1 7Networks_1   120    18   134 #781286 Vis        
    ## 2     2 7Networks_2    70   130   180 #4682B4 SomMot     
    ## 3     3 7Networks_3     0   118    14 #00760E DorsAttn   
    ## 4     4 7Networks_4   196    58   250 #C43AFA SalVentAttn
    ## 5     5 7Networks_5   220   248   164 #DCF8A4 Limbic     
    ## 6     6 7Networks_6   230   148    34 #E69422 Cont       
    ## 7     7 7Networks_7   205    62    78 #CD3E4E Default

``` r

gg_obj <- gg_base +
  geom_brain("atlas", aes(fill = network), name = "Yeo 7 Assignment",
             fill_scale = scale_fill_lut(yeo_lut, by = "network"))

plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-11-1.png)

## Combining filled areas with outlines

It may be useful to map some labels to the fill of an area and to draw
outlines around areas using another label. For example, if regions are
nested within networks, we might want to outline the networks with a
certain color while having separate colors for regions. This can be
achieved by adding a `geom_outline` layer for networks alongside a
`geom_brain` layer for regions.

``` r

gg_obj <- gg_base +
  geom_brain("DAN Region := atlas[atlas.network == 'DorsAttn']",
             aes(fill = CA_ML_18_MNI), show_legend = TRUE) +

  geom_outline("atlas", aes(color = network), name = "Yeo 7 Assignment",
               color_scale = scale_color_lut(yeo_lut, by = "network"), show_legend = TRUE)
  
plot(gg_obj)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-12-1.png)

The outline groups adjacent parcels by network, so the shared edge
between two parcels in the same network disappears. To retain every
parcel boundary and use the same network colors, replace the outline
layer with the following.

``` r

geom_outline("atlas", aes(group = value, color = network),
             color_scale = scale_color_lut(yeo_lut, by = "network"))
```

Here `value` is the atlas parcel ID. Using
`aes(group = value), color = "white"` traces the same pixels in white. A
continuous stroke color also works when each parcel has one value, for
example `aes(group = value, color = mean_z)`.

## Combining quantitative layers with labels

Another common use of atlases (and other categorical images) is to
contextualize a pattern of activity from a voxelwise analysis in terms
of its overlap with atlas parcels/regions. This can be achieved by
combining a quantitative layer in ggbrain with a categorical one. Here,
we plot the pattern of activity associated with absolute prediction
errors from [Hallquist et
al. (2024)](https://doi.org/10.1126/sciadv.adj2219) and overlay major
regions of the Dorsal Attention Network, namely posterior parietal
cortex (PPC), premotor (including frontal eye fields), and middle
temporal visual area (MT+).

``` r

# first, divide relevant DAN parcels into groups
dan_labels <- schaefer200_atlas_labels %>%
  filter(network=="DorsAttn") %>%
  mutate(
    dan_group=case_when(
      value %in% c(31, 32, 135, 136) ~ "MT+",
      value %in% c(33:40, 137:144) ~ "PPC",
      value %in% c(41:43, 145:147) ~ "Premotor"
    )
  )

dan_scale <- scale_color_brewer("DAN", palette = "Dark2", limits = c("MT+", "PPC", "Premotor"))
abspe_gg <- ggbrain(bg_color = "gray90", text_color = "black", 
                    base_size = 16) +
  images(c(underlay = pe_underlay, overlay = abspe_corrected)) +
  images(c(atlas = pe_atlas), labels = dan_labels) +
  slices(c("x = -42", "z = 48.5")) +
  geom_brain(definition = "underlay") +
  geom_brain("overlay", unify_scales = FALSE,
             fill_scale = scale_fill_gradient2("Group z", low = "#20629C", mid = "#F7F3E9",
                                              high = "#9D350B", limits = c(-14, 14))) +
  geom_outline("atlas", aes(color = dan_group),
               color_scale = dan_scale, show_legend = TRUE, size = 2) +
  annotate_coordinates(hjust = 1, color = "black", x = "right", y = "bottom")
  
abspe_gg +
  labs(title = "Absolute reward prediction error", subtitle = "Feedback phase") +
  plot_layout(ncol = 2)
```

![](ggbrain_labels_files/figure-html/dan_overlay-1.png)

The title and subtitle describe both panels. The two legend titles come
from the scales on
[`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
and
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).
Each layer can have its own scale, so `labs(fill = ...)` and
`labs(color = ...)` would leave the choice of layer ambiguous. Set the
title on the relevant scale.

## Mapping numeric ROI statistics onto an atlas

Often, an analysis yields one summary statistic per brain parcel or
region of interest (ROI)—for example, parcel-level regression slopes,
cortical thickness estimates, or regional *t*-statistics stored in a
`data.frame`. Rather than converting that table into a new NIfTI file on
disk, you can attach numeric columns directly to an integer atlas image
through the `labels` argument of
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
and map them onto volumetric slices with `aes(fill = <column>)`.

To illustrate, we summarize the original unthresholded signed reward
prediction-error map within the 200 Schaefer parcels on the same 2.3 mm
grid to produce two numeric parcel-level variables: the parcel mean
*z*-statistic (`mean_z`) and the percentage of voxels in the parcel
exceeding `|z| > 2` (`pct_gt2`).

``` r

signed_pe_img <- readNifti(system.file("extdata", "signed_pe_unthresholded.nii.gz", package = "ggbrain"))

parcel_stats <- data.frame(
  value = as.integer(readNifti(pe_atlas)),
  z = as.numeric(signed_pe_img)
) %>%
  filter(value > 0) %>%
  group_by(value) %>%
  summarize(
    mean_z = mean(z),
    pct_gt2 = 100 * mean(abs(z) > 2),
    .groups = "drop"
  )

schaefer_with_stats <- schaefer200_atlas_labels %>%
  left_join(parcel_stats, by = "value")
```

These summaries use every voxel inside each parcel. Zeros contribute to
both denominators and count below the `|z| > 2` cutoff. For example,
parcel 5 contains 262 zeros among its 379 voxels. Its mean is 1.57
across the parcel and 5.10 among its nonzero voxels. The two summaries
answer different questions and can select different parcels for display.

For your own data, use the analysis mask to identify measured voxels,
including those with a measured *z* of zero. With a binary `mask_img` on
the same voxel grid as the atlas and statistic image, add
`in_mask = as.logical(mask_img)` to the voxel data frame and use
`filter(value > 0, in_mask, is.finite(z))` before grouping. Both
summaries then use the number of covered voxels in each parcel as their
denominator. The `left_join()` leaves both statistics as `NA` for any
parcel with no covered voxels.

### Continuous parcel fills with unified scales

When a numeric table column is mapped to `fill`, `ggbrain` computes
unified color scale limits and chooses an appropriate default scale
(including bisided positive/negative scales when the mapped column
contains both signs) from that column rather than from the integer
parcel IDs in `value`. Lookup tables containing only `value` and numeric
columns (with no text label columns) are also supported.

``` r

roi_base <- ggbrain(bg_color = "gray95", text_color = "black", base_size = 12) +
  images(c(underlay = pe_underlay)) +
  images(c(atlas = pe_atlas), labels = schaefer_with_stats) +
  slices(c("x = -36", "z = 12", "z = 44")) +
  geom_brain("underlay")

p_roi_bisided <- roi_base +
  geom_brain("atlas", aes(fill = mean_z), name = "Mean z") +
  annotate_coordinates(placement = "caption")

plot(p_roi_bisided)
```

![](ggbrain_labels_files/figure-html/parcel_stats_bisided-1.png)

### Pair a map with a ggplot

A regular ggplot can go on either side of a brain figure. Here the
histogram summarizes the same 200 parcel means used to color the atlas.
The title on each plot stays with that plot. The outer layout gives the
map more space.

``` r

distribution <- ggplot(parcel_stats, aes(x = mean_z)) +
  geom_histogram(bins = 24, fill = "steelblue", color = "white") +
  labs(title = "Distribution", x = "Mean z", y = "Parcels") +
  theme_minimal()
parcel_map <- p_roi_bisided + labs(title = "Parcel means")
(parcel_map | distribution) + plot_layout(widths = c(3, 1))
```

![](ggbrain_labels_files/figure-html/parcel-distribution-1.png)

### Combine parcel columns in a fill mapping

To show direction only in parcels where at least 25% of voxels exceed
`|z| = 2`, combine both lookup columns in `aes()`. Returning `NA` hides
the other parcels. The scale uses the resulting categories across all
three slices. Changing `min_percent` affects this layer alone. Use
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
when a selection should also affect a native-space calculation such as
cluster membership.

``` r

min_percent <- 25
direction <- roi_base +
  geom_brain(
    "atlas",
    aes(fill = case_when(
      pct_gt2 >= min_percent & mean_z > 0 ~ "Positive",
      pct_gt2 >= min_percent & mean_z < 0 ~ "Negative"
    )),
    fill_scale = scale_fill_manual("Mean z", values = c(Negative = "#2166AC", Positive = "#B2182B"))
  )
plot(direction)
```

![](ggbrain_labels_files/figure-html/parcel_direction-1.png)

### Thresholding and outlining parcels using numeric table columns

Numeric columns attached to an atlas are also available inside
[`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
and layer contrast expressions via `<image>.<column>` syntax. For
example, `atlas[abs(atlas.mean_z) > 3]` selects parcels whose mean voxel
*z* exceeds 3 in magnitude. A parcel with a missing mean is excluded.
Here 3 is an illustrative display cutoff. To select parcels by
statistical significance, supply a parcel-level test result such as an
adjusted *p*-value and filter on that column.

Both layers use the same subset. The fill shows the signed mean *z* of
the selected parcels, and the dark outline traces the boundary of the
selected area. Elsewhere, only the anatomical underlay is visible.

``` r

p_roi_thr <- roi_base +
  geom_brain(
    "atlas[abs(atlas.mean_z) > 3]",
    aes(fill = mean_z),
    name = "Mean z\n(|mean z| > 3)",
    fill_scale = scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0)
  ) +
  geom_outline("atlas[abs(atlas.mean_z) > 3]", color = "gray15", size = 1) +
  annotate_coordinates(placement = "caption")

plot(p_roi_thr)
```

![](ggbrain_labels_files/figure-html/parcel_stats_threshold-1.png)

### Combining parcel effect size with opacity and contours

The fill shows the mean z statistic in each parcel. Opacity shows the
percentage of voxels above the threshold (`pct_gt2`). Setting
`limits = c(0, 100)` gives percentages the same meaning across figures,
even when the displayed parcels cover only part of that range. A parcel
at 0% retains 20% opacity, one at 50% has 60% opacity, and missing
parcels are transparent. The outline marks parcels with an absolute mean
z above 3.

``` r

p_roi_alpha <- roi_base +
  geom_brain(
    "atlas", aes(fill = mean_z, alpha = pct_gt2),
    name = "Mean z",
    fill_scale = scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0),
    alpha_scale = scale_alpha_continuous(
      "Voxels above threshold", limits = c(0, 100), range = c(0.2, 1),
      breaks = c(0, 50, 100), labels = c("0%", "50%", "100%")
    )
  ) +
  geom_outline("atlas[abs(atlas.mean_z) > 3]", color = "black", size = 1) +
  annotate_coordinates(placement = "caption")

plot(p_roi_alpha)
```

![](ggbrain_labels_files/figure-html/parcel_stats_opacity-1.png)

## Adding annotations

In addition to plotting categorical images, we often wish to annotate
our plots with custom text in the margin or labels overlaid on certain
areas. ggbrain provides the `annotate_slice` function, which allows you
to add a custom annotation to one or more panels. This function attaches
to
[`ggplot2::annotate`](https://ggplot2.tidyverse.org/reference/annotate.html)
such that any of its settings apply to `annotate_slice` as well.
Relative to typical annotations in ggplot2, with `ggbrain`, we provide x
and y positions on the panel and target slices by positional
`slice_index`, anatomical `plane` (e.g., `"sagittal"`, `"axial"`, or
`"x"`, `"z"`), or slice `coord` (e.g., `coord = "x = -35.1"`). Targeting
by `coord` or `plane` keeps annotations attached to the intended slices
even if you reorder or prepend slices; omitting all three selectors
applies the annotation to every slice.

``` r

ann <- abspe_gg +
  annotate_slice(x=20, y=20, slice_index=1, geom="text", label="slice1", color="gray40", size=11, hjust=0) +
  annotate_slice(x=20, y=40, slice_index=2, geom="text", label="slice2", color="gray40", size=11, hjust=0)

plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-14-1.png)

If numbers are provided for the x and y positions, these specify that
the annotation should be placed at those coordinates in the pixel/voxel
matrix. This may not be especially intuitive since we often don’t think
about things in the matrix (aka “ijk” space) of the NIfTI. The source
images in this example have dimensions of 83 × 99 × 83 voxels on the 2.3
mm grid.

Alternatively, we can use the shorthand of “left” and “right” for x
coordinates and “top” and “bottom” for y coordinates. The shorthand of
“middle” also works in x and y.

``` r

ann <- abspe_gg +
  annotate_slice(x="left", y="top", slice_index=1, geom="text", label="slice1", color="gray40", size=11, hjust=0, vjust=1) +
  annotate_slice(x="right", y="bottom", slice_index=2, geom="text", label="slice2", color="gray40", size=11, hjust=1, vjust=0)

plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-15-1.png)

Finally, we can use quantiles/percentiles along each axis to position
things in relative space.

``` r

ann <- abspe_gg +
  annotate_slice(x="q30", y="q60", slice_index=1, geom="text", label="slice1", color="gray40", size=11, hjust=0, vjust=1) +
  annotate_slice(x="q35", y="q70", slice_index=2, geom="text", label="slice2", color="gray40", size=11, hjust=0.5, vjust=0)

plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-16-1.png)

As with `annotate` in ggplot2, the `annotate_slice` function can also be
used to add other geometric shapes such as rectangles or points. For
example, we could highlight the occipital region here.

``` r

ann <- abspe_gg +
  annotate_slice(xmin="q0", xmax="q38", ymin="q25", ymax="q59", slice_index=1, geom="rect", 
                 color="blue", fill="transparent", linewidth=1.5)
plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-17-1.png)

The rectangle above draws over the existing atlas outline. Add a label
after the rectangle to keep the text on top. To put the rectangle behind
the outline, insert it before
[`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
in the original specification. All four region text and label geoms
follow this rule, including repelled labels.

For example, you can place a vector outline between two text layers.
With `geom_outline(method = "contour")`, the outline has its own color
scale. Text layers using the default color scale still share colors and
a legend across that outline.

``` r

marked <- ann +
  geom_region_text("atlas", aes(label = custom_label), min_px = 10)
inspection <- ggbrain_build(marked)
inspection$layers[c("index", "geom", "name")]
```

    ## # A tibble: 6 × 3
    ##   index geom                 name                
    ##   <int> <chr>                <chr>               
    ## 1     1 brain                layer               
    ## 2     2 brain                layer.1             
    ## 3     3 outline              layer.2             
    ## 4     4 annotate_coordinates annotate_coordinates
    ## 5     5 annotate_slice       annotate_slice      
    ## 6     6 region_text          region_text

``` r

vapply(1:2, function(i) nrow(ggbrain_layer_data(inspection, "annotate_slice", i)), integer(1))
```

    ## [1] 1 0

The rectangle has one row on the first slice and zero on the second. Its
position in the layer sequence stays the same on both slices.

## Adding labels systematically

Finally, we may wish to label points more systematically based on a
labeling `data.frame`, akin to how `geom_text` can be used to label many
points.

For example, we may want to add region labels to several regions on the
plot. To do this, `ggbrain` provides `geom_region_text`,
`geom_region_text_repel`, `geom_region_label`, and
`geom_region_label_repel`.

All four functions take an image name followed by `aes()`. For example,
`aes(label = custom_label, color = dan_group)` prints each parcel’s
custom name in the color of its group. Parcels with the same name or
color keep separate positions. Missing and empty labels are omitted.
Only regions with visible labels that meet `min_px` contribute to the
shared text color scale. To give every label the same color, set
`color = "black"` outside `aes()`. For a boxed label, `fill = "white"`
sets its background.

When a montage is crowded, keep the outlines on every view and label
only one plane. For example, add
`geom_region_label_repel("atlas", aes(label = custom_label), plane = "axial", seed = 42)`
to `abspe_gg` to label the axial view alone. All four region geoms also
accept `coord` and `slice_index`. A skipped view contributes no text
colors to the shared scale.

The `text` versus `label` distinction matches ggplot2, such that “label”
annotations have a rectangle behind them while “text” annotations do
not.

The `repel` versions of these functions rely on
[`ggrepel`](https://CRAN.R-project.org/package=ggrepel), a useful
package for pushing labels away from their specified coordinates to
avoid overplotting of labels and covering of relevant data points.

Extending our plot above, perhaps we might like to label the Schaefer
parcellation regions comprising the three DAN areas of MT+, PPC, and
Premotor. These labels already exist in our `schaefer200_atlas_labels`
data.frame. Let’s use the MNI_Glasser_HCP_v1.0 labels.

``` r

ann <- abspe_gg +
  geom_region_label("atlas", aes(label = MNI_Glasser_HCP_v1.0), size = 3, color = "black")

plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-18-1.png)

To check why a particular name appears, inspect the rows that passed the
label and `min_px` filters. The coordinates are the label anchors before
any repulsion. The outline and label layers both use the atlas, so
select the text layer by its name in `built$layers`.

``` r

built <- ggbrain_build(ann)
built$layers[c("index", "name", "source", "geom")]
```

    ## # A tibble: 5 × 4
    ##   index name                 source   geom                
    ##   <int> <chr>                <chr>    <chr>               
    ## 1     1 layer                underlay brain               
    ## 2     2 layer.1              overlay  brain               
    ## 3     3 layer.2              atlas    outline             
    ## 4     4 annotate_coordinates NA       annotate_coordinates
    ## 5     5 region_label         atlas    region_label

``` r

labels <- ggbrain_layer_data(built, layer = "region_label", slice = 1)
head(labels[c(".ggbrain_label", "n", "dim1", "dim2")])
```

    ##                          .ggbrain_label  n     dim1     dim2
    ## 17              L_Fusiform_Face_Complex 93 21.76344 21.04301
    ## 18        L_Anterior_IntraParietal_Area 28 28.75000 48.28571
    ## 19  L_Area_Lateral_IntraParietal_dorsal 30 23.80000 50.26667
    ## 20 L_Area_Lateral_IntraParietal_ventral  6 21.16667 55.66667
    ## 21                 L_Frontal_Eye_Fields 20 40.90000 52.45000
    ## 22                     L_Rostral_Area_6 27 45.77778 40.51852

For a mapped text color, `.ggbrain_color` holds the value supplied to
the scale. Fixed colors such as the black text above require no color
scale.

That’s clearly too busy! And those region labels are pretty long. We
might instead use the automated labels alongside domain knowledge to
create custom labels that are both potentially more accurate and also
easier to read. Here, I’ve labeled a few of the regions in the DAN by
looking at relevant literature and comparing it against anatomical
labels. Although these labels are imperfect, they are more useful for
visualization than the long labels.

| MNI_Glasser_HCP_v1.0            | custom_label |
|:--------------------------------|:-------------|
| L_Area_PH                       | MT/MST       |
| L_Medial_Superior_Temporal_Area | TPJ          |
| L_Area_V3A                      | iLIP         |
| L_Frontal_Eye_Fields            | lFEF         |
| L_Area_2                        | AIPa         |
| L_Area_2                        | pAIPa        |

Reuse the outline scale `dan_scale` for the text. Its explicit group
order keeps colors aligned even when a group has no visible text. The
outline legend already identifies the groups, so hide the label legend.

``` r

ann <- abspe_gg +
  geom_region_label_repel(
    "atlas", aes(label = custom_label, color = dan_group),
    color_scale = dan_scale, show_legend = FALSE,
    fill = "white", size = 3, seed = 42, min.segment.length = 0
  )

plot(ann)
```

![](ggbrain_labels_files/figure-html/unnamed-chunk-20-1.png)

### Comparing numeric values across slices

Use a continuous color scale to show a parcel statistic in the text.
Here the number identifies the parcel and its color shows the mean *z*
statistic. A parcel with the same value gets the same color on every
slice, even if one slice contains only positive values. Set explicit
`limits` on the scale when you also want to compare separate figures.

``` r

numeric_labels <- roi_base +
  geom_region_label_repel(
    "atlas", aes(label = value, color = mean_z), min_px = 60,
    fill = "white", size = 3, seed = 42, min.segment.length = 0,
    color_scale = scale_color_gradient2(
      "Mean z", low = "#2166AC", mid = "gray35", high = "#B2182B", midpoint = 0
    )
  )
plot(numeric_labels)
```

![](ggbrain_labels_files/figure-html/numeric_label_colors-1.png)

All four region geoms accept `color_scale` and `show_legend`. An
explicit scale belongs to its layer. Layers without one share the
default text scale. If your table already contains literal colors, use
`aes(color = I(hex))` without a scale.

### When a label hides another region’s leader line

On this sagittal slice, follow the line from **Area IntraParietal 1** to
its purple parcel. With the default placement, part of the line
disappears behind the **Area Lateral IntraParietal ventral** label.
Setting `avoid_leader_lines = TRUE` lets ggbrain try nearby positions
for labels that obscure a straight leader. The same option works with
[`geom_region_text_repel()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_text_repel.md).

``` r

parcel_labels <- dan_labels %>%
  mutate(label = gsub("_", " ", sub("^(L|R)_", "", MNI_Glasser_HCP_v1.0)))

dan_slice <- ggbrain(bg_color = "white", text_color = "black") +
  images(c(underlay = underlay_file)) +
  images(c(atlas = schaefer200_atlas_file), labels = parcel_labels) +
  slices("x = -30") +
  geom_brain("underlay", fill_scale = scale_fill_gradient(low = "grey25", high = "grey90"),
             show_legend = FALSE) +
  geom_brain("atlas", aes(fill = label), show_legend = FALSE)

labeled_slice <- function(avoid_leader_lines) {
  dan_slice +
    geom_region_label_repel("atlas", size = 3, min_px = 10, seed = 42,
                            min.segment.length = 0, avoid_leader_lines = avoid_leader_lines)
}

before <- labeled_slice(FALSE) + ggtitle("Default placement")
after <- labeled_slice(TRUE) + ggtitle("Avoid leader lines")
before | after
```

![Two views of the same sagittal slice. On the left the ventral label
covers part of the line to Area IntraParietal 1. On the right the
ventral label has moved and the whole line is
visible.](ggbrain_labels_files/figure-html/leader-line-comparison-1.png)

In the right panel, the line to Area IntraParietal 1 is visible from
label to parcel. The dorsal and ventral labels now sit farther from
their parcels. The option is off by default. Compare the layouts at your
intended export size, since a narrower panel can bring labels back into
contact.
