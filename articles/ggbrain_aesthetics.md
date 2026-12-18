# Aesthetic refinements of ggbrain plots

This vignette covers the advanced aesthetic refinement capabilities of
`ggbrain`, allowing you to create publication-quality brain
visualizations. We’ll cover image cleaning operations, custom color
scales, combining multiple layers, adding region labels, and combining
plots using `patchwork`.

## Images used in this demo

The package includes several images for demonstration purposes:

``` r

# MNI 2009c anatomical underlay
underlay_2mm <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

# Anatomy and pTFCE-corrected PE maps on the original 2.3 mm grid
pe_underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
pe_corrected <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
abspe_corrected <- system.file("extdata", "absolute_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

# Schaefer 200-parcel atlas of cortex
schaefer200_atlas_2mm <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")

# Labels for the Schaefer atlas
schaefer_labels <- read.csv(
  system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain"), 
  na.strings = c("", "NA")
) %>%
  rename(value = roi_num) # ggbrain requires a 'value' column for merging
```

## Adjustments to the appearance of image layers

When rendering brain slices, particularly functional activation maps,
the raw data often contains visual artifacts that can be distracting or
aesthetically unappealing. `ggbrain` provides several tools for cleaning
up the appearance of image layers.

### Removing small specks (`remove_specks`)

At times, when slicing a given image (especially functional
activations), it is possible that some clusters are very small, yielding
small ‘specks’ on some rendered slices. These are visually unappealing
and may merit removal. The `remove_specks` argument specifies the pixel
threshold used to remove clusters smaller than a certain size. For
example, `remove_specks = 20` would remove any clusters smaller than 20
pixels in size from each slice on the rendered image.

``` r

base_plot <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 4", "z = 20")) +
  geom_brain(definition = "underlay")

# Without removing specks
p1 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds")) +
  labs(title = "Without remove_specks")

# With remove_specks = 20
p2 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds"), 
             remove_specks = 20) +
  labs(title = "With remove_specks = 20")

p1 / p2
```

![](ggbrain_aesthetics_files/figure-html/remove_specks_comparison-1.png)

Note that removing specks can, at the extreme, misrepresent the data, so
use this feature judiciously.

#### Check which pixels were removed

Compare the same slice before and after cleanup.
[`ggbrain_slice_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
returns the extracted image on the display grid.
[`ggbrain_layer_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
shows the values after the layer’s cleanup and aesthetic mappings. The
color scale uses the remaining values across both slices.

``` r

cleaned <- ggbrain_build(p2)
before <- ggbrain_slice_data(cleaned, "overlay", slice_index = 1)[[1]]
after <- ggbrain_layer_data(cleaned, layer = "overlay", slice = 1)
c(before = sum(!is.na(before$value)), after = sum(!is.na(after$.ggbrain_fill)))
```

    ## before  after 
    ##    806    792

``` r

cleaned$scales$limits[cleaned$scales$layer == cleaned$layers$name[2]]
```

    ## [[1]]
    ## [1]  5.207372 12.043956
    ## 
    ## [[2]]
    ## [1]  5.207372 12.043956

Use `.ggbrain_alpha` to check opacity. A missing mapped value has zero
opacity. Signed layers have separate negative and positive limits in
`cleaned$scales`, while the layer extractor keeps the original signed
values together.

#### Inspect an opacity scale

Here color shows the signed statistic and opacity depends on its
magnitude. A square-root transformation gives more of the available
opacity range to smaller magnitudes. After cleanup, ggbrain trains the
scale on the remaining pixels from both slices. The smallest magnitude
gets 20% opacity, while missing pixels stay transparent.

``` r

faded <- base_plot +
  geom_brain("overlay", aes(alpha = abs(value)), remove_specks = 20,
             alpha_scale = scale_alpha_continuous("Absolute z", transform = "sqrt",
                                                  range = c(0.2, 1)))
built <- ggbrain_build(faded)
pixels <- ggbrain_layer_data(built, "overlay", 1)
head(unique(na.omit(pixels[c(".ggbrain_alpha_input", ".ggbrain_alpha")])))
```

    ##     .ggbrain_alpha_input .ggbrain_alpha
    ## 271             9.007186      0.6841374
    ## 273             5.370830      0.2239220
    ## 333            10.286569      0.8228503
    ## 334             9.530812      0.7420295
    ## 336             7.362998      0.4904686
    ## 396            10.503377      0.8454832

``` r

built$scales$limits[built$scales$aesthetic == "alpha"]
```

    ## [[1]]
    ## [1] 2.281967 3.470440
    ## 
    ## [[2]]
    ## [1] 2.281967 3.470440

`.ggbrain_alpha_input` is the absolute z statistic. The limits above are
in square-root units, and `.ggbrain_alpha` is the final opacity. Use
`unify_scales = FALSE` for a separate range on each slice if you only
need within-slice comparisons. Set `guide = "none"` in the alpha scale
to keep just the fill legend, or `show_legend = FALSE` in the geom to
hide both.

### Filling small holes (`fill_holes`)

Another common aesthetic issue is small holes inside clusters. These may
reflect voxels that fall slightly below a statistical threshold. The
`fill_holes` argument specifies the size of holes (in pixels) that
should be filled on the rendered slices using nearest neighbor
imputation.

``` r

# Without filling holes
p1 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds")) +
  labs(title = "Without fill_holes")

# With fill_holes = 100
p2 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds"), 
             fill_holes = 100) +
  labs(title = "With fill_holes = 100")

p1 / p2
```

![](ggbrain_aesthetics_files/figure-html/fill_holes_comparison-1.png)

For integer-valued or categorical images, the mode of the neighboring
voxels is used for imputation rather than the mean.

### Trimming threads (`trim_threads`)

The `trim_threads` argument iteratively removes pixels that have fewer
than the specified number of neighboring pixels (including diagonals).
This helps clean up thin “threads” or isolated pixels that can occur at
the edges of clusters.

``` r

# Without trimming
p1 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds")) +
  labs(title = "Without trim_threads")

# With trim_threads = TRUE (uses default of 3 neighbors)
p2 <- base_plot +
  geom_brain(definition = "overlay", fill_scale = scale_fill_distiller("z", palette = "Reds"), 
             trim_threads = TRUE) +
  labs(title = "With trim_threads = TRUE")

p1 / p2
```

![](ggbrain_aesthetics_files/figure-html/trim_threads_comparison-1.png)

### Combining image cleaning operations

For the best visual results, you can combine all three cleaning
operations:

``` r

gg_clean <- base_plot +
  geom_brain(
    definition = "overlay", 
    fill_scale = scale_fill_distiller("z-stat", palette = "Reds"),
    remove_specks = 20,
    fill_holes = 100,
    trim_threads = TRUE
  )

plot(gg_clean)
```

![](ggbrain_aesthetics_files/figure-html/combined_cleaning-1.png)

## Working with color scales

### Custom color scales

You can use any ggplot2 `scale_fill_*` function to customize the color
mapping:

``` r

gg_viridis <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = abspe_corrected)) +
  slices(c("x = 0", "y = 0", "z = 30")) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay[overlay > 0]",
    fill_scale = scale_fill_viridis_c("Absolute PE z", option = "magma"),
    remove_specks = 15
  )

plot(gg_viridis)
```

![](ggbrain_aesthetics_files/figure-html/custom_scales-1.png)

### Bisided color scales

Both prediction-error maps from [Hallquist et
al. (2024)](https://doi.org/10.1126/sciadv.adj2219) can have positive
and negative group *z* statistics. The sign reflects the direction of
the BOLD association. Use
[`scale_fill_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md)
to style the two tails of the signed map.

``` r

gg_bisided <- ggbrain(bg_color = "gray80", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("x = 0", "y = 0", "z = 30")) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay",
    fill_scale = scale_fill_bisided(
      name = "Signed PE",
      neg_scale = scale_fill_distiller(palette = "Blues", direction = 1),
      pos_scale = scale_fill_distiller(palette = "Reds"),
      symmetric = TRUE
    ),
    remove_specks = 20
  )

plot(gg_bisided)
```

![](ggbrain_aesthetics_files/figure-html/bisided_scale-1.png)

## Working with categorical images and labels

### Mapping fills to label columns

When working with labeled images (e.g., atlases), you can map the fill
color to label columns rather than numeric values. This requires adding
labels to your image and specifying the appropriate aesthetic mapping:

``` r

# Create a subset of labels for Dorsal Attention Network
dan_labels <- schaefer_labels %>%
  filter(network == "DorsAttn") %>%
  mutate(
    dan_group = case_when(
      value %in% c(31, 32, 135, 136) ~ "MT+",
      value %in% c(33:40, 137:144) ~ "PPC",
      value %in% c(41:43, 145:147) ~ "Premotor"
    ),
    dan_group = ordered(dan_group, levels = c("MT+", "PPC", "Premotor"))
  )

# Define colors for DAN groups
dan_colors <- c("MT+" = "#E41A1C", "PPC" = "#377EB8", "Premotor" = "#4DAF4A")

gg_dan <- ggbrain(bg_color = "gray90", text_color = "black") +
  images(c(underlay = underlay_2mm)) +
  images(c(dan_atlas = schaefer200_atlas_2mm), labels = dan_labels) +
  slices(c("x = -30", "z = 50")) +
  geom_brain(
    definition = "underlay", 
    fill_scale = scale_fill_gradient(low = "grey30", high = "grey80"), 
    show_legend = FALSE
  ) +
  geom_brain(
    "dan_atlas", aes(fill = dan_group),
    fill_scale = scale_fill_manual("DAN Region", values = dan_colors),
    show_legend = TRUE,
    remove_specks = 10,
    fill_holes = 20
  )

plot(gg_dan)
```

![](ggbrain_aesthetics_files/figure-html/categorical_labels-1.png)

### Combining fills with outlines

A powerful technique is to combine filled regions with outlines to
highlight different groupings. For example, you might fill regions by
network and outline individual parcels:

``` r

gg_outlined <- ggbrain(bg_color = "gray90", text_color = "black") +
  images(c(underlay = underlay_2mm)) +
  images(c(dan_atlas = schaefer200_atlas_2mm), labels = dan_labels) +
  slices(c("x = -30", "z = 50")) +
  geom_brain(
    definition = "underlay", 
    fill_scale = scale_fill_gradient(low = "grey30", high = "grey80"), 
    show_legend = FALSE
  ) +
  geom_brain(
    "dan_atlas", aes(fill = dan_group),
    fill_scale = scale_fill_manual("DAN Region", values = dan_colors),
    show_legend = TRUE,
    remove_specks = 10,
    fill_holes = 20,
    unify_scales = TRUE
  ) +
  # Add outlines for individual Schaefer regions
  geom_outline(
    definition = "dan_atlas", 
    size = 1, 
    mapping = aes(group = MNI_Glasser_HCP_v1.0),
    color = "cyan",
    remove_specks = 10
  )

plot(gg_outlined)
```

![](ggbrain_aesthetics_files/figure-html/fills_with_outlines-1.png)

Just as in `ggplot2`, setting a fixed `color = "cyan"` outside `aes()`
draws the contour without adding a legend entry. When you want a single
constant-colored outline to appear as a hollow key in the legend, map a
label string inside `aes(color = ...)` and supply a one-entry
`scale_color_manual()` (for example,
`geom_outline("dan_atlas", aes(group = value, color = "Parcel boundary"), color_scale = scale_color_manual(NULL, values = "cyan"))`),
or map a literal color with
`scale_color_identity(NULL, labels = "Parcel boundary", guide = "legend")`.
For literal per-group colors without a scale or legend, use
`aes(color = I(...))`.

## Adding region labels

### Using geom_region_label_repel

Both
[`geom_region_label_repel()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_label_repel.md)
and
[`geom_region_text_repel()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_text_repel.md)
look for nearby space clear of the named regions on each slice. They
reserve space for neighboring labels and let `ggrepel` adjust the final
layout. A leader line points back into each ROI. In a crowded panel,
increase `min_px` to label fewer regions or reduce `size` to fit more
labels. Set `seed` for a repeatable layout at a given figure size.

If a straight leader passes behind another label, try
`avoid_leader_lines = TRUE`. Compare the two layouts at your intended
export size, since moving a label can lengthen its leader or crowd a
smaller panel.

Map parcel fill and label text to the same group. Reusing the named
palette `dan_colors` in both scales keeps each group’s color consistent
even when the labels cover only a subset of the parcels. The parcel
legend explains both layers, so `show_legend = FALSE` hides the
redundant text key. Only parcels with a `custom_label` receive text.

``` r

gg_labeled <- ggbrain(bg_color = "gray90", text_color = "black") +
  images(c(underlay = underlay_2mm)) +
  images(c(dan_atlas = schaefer200_atlas_2mm), labels = dan_labels) +
  slices(c("x = -30", "z = 50")) +
  geom_brain(
    definition = "underlay", 
    fill_scale = scale_fill_gradient(low = "grey30", high = "grey80"), 
    show_legend = FALSE
  ) +
  geom_brain(
    "dan_atlas", aes(fill = dan_group),
    fill_scale = scale_fill_manual("DAN Region", values = dan_colors),
    show_legend = TRUE,
    remove_specks = 10,
    fill_holes = 20
  ) +
  geom_region_label_repel(
    "dan_atlas", aes(label = custom_label, color = dan_group),
    color_scale = scale_color_manual(values = dan_colors),
    show_legend = FALSE,
    min.segment.length = 0,
    size = 3,
    seed = 42,
    box.padding = 0.5,
    label.padding = 0.15,
    min_px = 10  # Only label regions with at least 10 pixels on the slice
  )

plot(gg_labeled)
```

![](ggbrain_aesthetics_files/figure-html/region_labels-1.png)

## Adding annotations

### Coordinate annotations

Use `annotate_coordinates(placement = "caption")` to put slice
coordinates below each image. Captions are useful in compact montages
because they have their own row. The default, `placement = "panel"`,
keeps labels in the panel and reserves space for them at the top or
bottom when you use `y = "top"` or `y = "bottom"`.

``` r

gg_coords <- ggbrain(bg_color = "gray90", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("x = 0", "y = 0", "z = 30")) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay",
    fill_scale = scale_fill_bisided(),
    remove_specks = 15
  ) +
  annotate_coordinates(placement = "caption", size = 3)

plot(gg_coords)
```

![](ggbrain_aesthetics_files/figure-html/coordinate_annotations-1.png)

### Orientation annotations

Use
[`annotate_orientation()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_orientation.md)
to add neurological orientation labels (L/R, A/P, S/I):

``` r

gg_orient <- ggbrain(bg_color = "gray90", text_color = "black") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("x = 0", "y = 0", "z = 30")) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay",
    fill_scale = scale_fill_bisided(),
    remove_specks = 15
  ) +
  annotate_orientation(size = 4, color = "gray20")

plot(gg_orient)
```

![](ggbrain_aesthetics_files/figure-html/orientation_annotations-1.png)

### Crosshair annotations

Use
[`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md)
to drop crosshairs at specific world (xyz) coordinates. If the
coordinate along the slicing axis is `NA`, the crosshair is shown on
every slice for which the remaining axes match (within the nearest
in-plane voxel). The `tol` argument (in mm) controls how closely a
coordinate must match a slice along the slicing axis (default: 1 mm).

By default, four solid arms stop 6 mm from the focus, leaving a 12 mm
opening. For a tight crop, reduce `gap` or set `gap = 0` to draw
intersecting lines. The lines are 70% opaque (`alpha = 0.7`) and inherit
the panel’s text color. Unless you set `text_color` or a crosshair
`color`, ggbrain selects dark gray on light panel backgrounds and light
gray on dark ones. The default line (`linewidth = 0.65`) has a thin
border on each side (`outline_width = 0.15`). The border is white on
dark lines and black on light lines to keep the crosshair visible across
the anatomy. Set `outline_width = 0` to remove it.

``` r

gg_cross <- ggbrain(bg_color = "gray90") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 20", "z = 40")) +
  geom_brain(definition = "underlay") +
  geom_brain(
    definition = "overlay",
    fill_scale = scale_fill_bisided(),
    remove_specks = 15
  ) +
  annotate_crosshairs(data.frame(x = 0, y = 0, z = NA))

plot(gg_cross)
```

![](ggbrain_aesthetics_files/figure-html/crosshair_annotations-1.png)

In `gg_cross`, the crosshairs draw above the statistical map. To keep
the colors of the activation map visible where the lines pass through
it, draw the crosshairs between the anatomy and the overlay. Both halves
of the signed scale draw together. The legend order follows the layers,
with opacity keys next to their parent layer. An explicit `order` in a
scale’s guide takes precedence.

``` r

behind <- ggbrain(bg_color = "gray90") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 20", "z = 40")) +
  geom_brain("underlay") +
  annotate_crosshairs(c(x = 0, y = 0, z = NA)) +
  geom_brain("overlay", fill_scale = scale_fill_bisided(), remove_specks = 15)

ggbrain_build(behind)$layers[c("index", "geom", "source")]
```

    ## # A tibble: 3 × 3
    ##   index geom                source  
    ##   <int> <chr>               <chr>   
    ## 1     1 brain               underlay
    ## 2     2 annotate_crosshairs NA      
    ## 3     3 brain               overlay

Targeting a geom keeps its position in the drawing order. This example
adds a contour only on the second slice. The layer still keeps its row
in `layers`, with zero rows and no scale on the first slice.

``` r

targeted <- ggbrain_build(behind + geom_outline("overlay", name = "edge",
                                               coord = "z = 40", method = "contour"))
vapply(1:2, function(i) nrow(ggbrain_layer_data(targeted, "edge", i)), integer(1))
```

    ## [1]   0 552

Select slices and mark locations independently. The selector below uses
the two largest clusters. Crosshairs mark every retained peak on the
displayed slices, including any smaller clusters whose peaks share those
planes. Both functions accept `at = "peak"`, `"center_of_mass"` or
`"nearest"`. The selector defaults to the center of mass and crosshairs
default to the peak.

``` r

gg_peaks <- ggbrain() +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  define(regions := cluster_voxels(overlay[overlay != 0], min_clust_size = 40)) +
  slices(cluster_slices("regions", n = 2, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("overlay") +
  annotate_crosshairs(stat = "regions", at = "peak", color = "white", linewidth = 0.6)

plot(gg_peaks)
```

![](ggbrain_aesthetics_files/figure-html/peak_crosshairs-1.png)

To mark peaks on manually chosen slices, use a named statistic. Here the
coronal planes are fixed. Each crosshair appears only where a plane
passes through a retained peak. The same named result supplies the
cluster labels.

``` r

marked <- ggbrain() +
  images(c(underlay = pe_underlay, z = pe_corrected)) +
  define(regions := cluster_voxels(z[z != 0], nn = 1, min_clust_size = 40)) +
  slices(c("j = 59", "j = 62", "j = 64")) +
  geom_brain("underlay") +
  geom_brain("regions", aes(fill = side)) +
  geom_region_label_repel("regions", aes(label = cluster_label)) +
  annotate_crosshairs(stat = "regions", at = "peak", color = "white")

plot(marked)
```

![](ggbrain_aesthetics_files/figure-html/named_peak_crosshairs-1.png)

## Creating reusable plot components

When creating multiple related plots, it’s efficient to define common
components that can be reused. This is similar to creating a ‘theme’ for
your brain plots:

``` r

# Define common plot elements
common_parts <- 
  images(c(underlay = underlay_2mm)) +
  geom_brain(
    definition = "underlay", 
    fill_scale = scale_fill_gradient(low = "grey30", high = "grey80"), 
    show_legend = FALSE
  ) +
  annotate_coordinates(hjust = 1, color = "black", x = "right", y = "bottom", size = 3)
```

Now you can use `common_parts` across multiple plots with different
overlays or slice selections.

## Combining ggbrain plots with patchwork

### Shared themes and slice overrides

Use `theme()` on the specification to style every slice and the figure
together. Because `theme()` applies to both slice panels and the figure
annotation, use
[`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
(or `plot_annotation(theme = ...)`) when you want to style only the
montage-level title, subtitle, caption, or background without
overwriting per-slice titles, and use
[`theme_slices()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
to style all slice panels without altering the figure annotation. Below,
slice titles are styled with
[`theme_slices()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
(overridden in blue on the first slice by `theme_custom`), while the
figure title is styled independently with
[`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md).

``` r

views <- ggbrain(bg_color = "white") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices("z = 20", title = "Inferior",
         theme_custom = theme(plot.title = element_text(color = "navy"))) +
  slices("z = 40", title = "Superior") +
  geom_brain("underlay") +
  geom_brain("overlay", name = "Group z") +
  labs(title = "Signed prediction error") +
  theme(legend.position = "bottom") +
  theme_slices(plot.title = element_text(face = "bold", color = "gray20")) +
  theme_figure(plot.title = element_text(size = 16, face = "bold")) +
  plot_layout(ncol = 2) +
  plot_annotation(tag_levels = "A")

views
```

![](ggbrain_aesthetics_files/figure-html/shared_theme-1.png)

Themes apply in order. A complete theme such as `theme_minimal()`
replaces earlier settings, including the default brain backgrounds. Put
any further adjustments after it. By default, the figure collects
duplicate legends. Use `views + plot_layout(guides = "keep")` for
separate legends, or `render(views, guides = "keep")` for a one-time
override.

### Arrange complete montages

Stack figures with `/` or arrange them side by side with `|`. The result
stores the specifications until you print, save or render it. Each
montage keeps its own slice order, titles and legends. Tags on the
combined figure label the two views here. Tags added before composition
would label individual slices within a view.

When mixing operators, use parentheses to make the grouping explicit.
For example, `((a | b) / c) + labs(title = "Comparison")` puts two
figures above a third and gives the entire group one title. Apply a
theme to the outer figure with `+`, or to all figures with `&`.

``` r

# Create two different brain plots
gg_axial <- ggbrain(bg_color = "gray90", text_color = "black", title = "Axial View") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 20", "z = 40")) +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "overlay", fill_scale = scale_fill_bisided(), remove_specks = 20)

gg_sagittal <- ggbrain(bg_color = "gray90", text_color = "black", title = "Sagittal View") +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("x = -40", "x = 40")) +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "overlay", fill_scale = scale_fill_bisided(), remove_specks = 20)

combined <- (gg_axial / gg_sagittal) +
  plot_annotation(
    title = "Reward Prediction Error Activation",
    tag_levels = "A",
    tag_suffix = ")",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  ) &
  theme(plot.tag = element_text(face = "bold", size = 14))

combined
```

![](ggbrain_aesthetics_files/figure-html/patchwork_basic-1.png)

### Advanced layout with shared legend

Each montage collects its own legends by default. `plot_layout()` on a
composition arranges whole figures. Its `guides` setting cannot extract
a legend from inside a montage. For one shared legend across several
views, render the individual specifications and use `wrap_plots()` on
their panels as shown below.

Fix the scale limits across panels so a given color always represents
the same group *z* statistic. Here, matched axial slices show where the
study’s corrected signed and absolute prediction-error maps differ
spatially. At the ventral slice, the absolute map shows a negative BOLD
association in right posterior cortex.

``` r

pe_scale <- scale_fill_gradient2("Group z", low = "#20629C", mid = "#F7F3E9",
                                 high = "#9D350B", limits = c(-14, 14))

pe_panel <- function(overlay) {
  ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = pe_underlay, overlay = overlay)) +
    slices(c("z = -6.7", "z = 48.5")) +
    geom_brain("underlay", unify_scales = FALSE) +
    geom_brain("overlay", fill_scale = pe_scale, unify_scales = FALSE) +
    annotate_coordinates(placement = "panel", x = "middle", y = "bottom", hjust = 0.5, size = 3) +
    annotate_orientation(show = c("L", "R"), size = 2.8) +
    render()
}

signed <- pe_panel(pe_corrected)
absolute <- pe_panel(abspe_corrected)
wrap_plots(signed[[1]] + labs(title = "Signed PE"),
           absolute[[1]] + labs(title = "Absolute PE"),
           signed[[2]], absolute[[2]], ncol = 2, guides = "collect") &
  theme(legend.position = "bottom", plot.title = element_text(hjust = 0.5))
```

![](ggbrain_aesthetics_files/figure-html/advanced_patchwork-1.png)

## Saving ggbrain plots to file

Pass the plot directly to `ggsave()` to save the same figure you see
when you print it. The figure background fills any space around the
fixed-aspect slices. If you customize the layout after rendering, save
the resulting patchwork to include those changes.

``` r

ggsave("my_brain_plot.png", plot = gg_labeled, width = 10, height = 6, dpi = 300)

figure <- gg_labeled + labs(title = "Dorsal attention network")
ggsave("my_brain_plot.pdf", plot = figure, width = 10, height = 6)
```

## Filtering images for focused displays

You can filter an image to display only certain regions using the
`filter` argument in
[`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md).
This is useful when you want to focus on specific ROIs or networks:

``` r

# Get specific parcel values for Premotor regions
premotor_parcels <- dan_labels %>%
  filter(dan_group == "Premotor") %>%
  pull(value)

# Create focused display of just Premotor regions
gg_premotor <- ggbrain(bg_color = "gray90", text_color = "black", title = "Premotor Regions") +
  images(c(underlay = underlay_2mm)) +
  images(
    c(premotor_atlas = schaefer200_atlas_2mm), 
    labels = dan_labels, 
    filter = premotor_parcels  # Only include Premotor parcels
  ) +
  slices(c("x = -45", "z = 50", "x = 50")) +
  geom_brain(
    definition = "underlay", 
    fill_scale = scale_fill_gradient(low = "grey30", high = "grey80"), 
    show_legend = FALSE
  ) +
  geom_brain(
    "premotor_atlas",
    aes(fill = dan_group),
    fill_scale = scale_fill_manual("Region", values = c("Premotor" = "#4DAF4A")),
    show_legend = TRUE,
    remove_specks = 10
  ) +
  annotate_coordinates(hjust = 1, color = "black", x = "right", y = "bottom", size = 3)

plot(gg_premotor)
```

![](ggbrain_aesthetics_files/figure-html/filtered_display-1.png)

## Target resolution for higher quality displays

Use
[`target_resolution()`](https://michaelhallquist.github.io/ggbrain/reference/target_resolution.md)
to upsample your display for smoother, higher-resolution figures:

``` r

# Without upsampling (native 2.3 mm resolution)
p1 <- ggbrain(bg_color = "gray90", text_color = "black", base_size = 11) +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 30")) +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "overlay", fill_scale = scale_fill_bisided()) +
  labs(title = "Native (2.3 mm)")

# With upsampling to 1 mm
p2 <- ggbrain(bg_color = "gray90", text_color = "black", base_size = 11) +
  images(c(underlay = pe_underlay, overlay = pe_corrected)) +
  slices(c("z = 30")) +
  target_resolution(1.0, interpolation = "cubic") +
  geom_brain(definition = "underlay") +
  geom_brain(definition = "overlay", fill_scale = scale_fill_bisided()) +
  labs(title = "Cubic interpolation (1 mm)")

p1 | p2
```

![](ggbrain_aesthetics_files/figure-html/target_resolution-1.png)

## Other considerations

### Resampling images externally

For images already registered to the same space, use a reference image
to put them on a common voxel grid before loading them. This AFNI
example uses nearest-neighbor interpolation to preserve integer atlas
IDs.

``` bash
3dresample -input atlas_3mm.nii.gz \
  -prefix atlas_1mm.nii.gz \
  -master anatomical_template_1mm.nii.gz \
  -rmode NN
```

### The hierarchy of a ggbrain plot

Every ggbrain plot is composed of:

- **Plot**: The overall container for the visualization
  - **Panels (Slices)**: Each showing a 2D slice along one axis
    (x/sagittal, y/coronal, z/axial)
    - **Layers**: Raster data mapped to fill colors (underlays,
      overlays, atlas regions)
    - **Outlines**: Boundaries of clusters or regions
    - **Annotations**: Text or geometric marks (coordinates, orientation
      labels)
    - **Region Labels**: Text labels positioned at region centroids

Understanding this hierarchy helps when building complex, multi-layered
visualizations.

### Tips for publication-quality figures

1.  **Use consistent background colors** across all panels and in your
    output device
2.  **Clean up specks and fill holes** to improve visual appearance
3.  **Choose appropriate color scales** - consider colorblind-friendly
    palettes
4.  **Add orientation and coordinate labels** for interpretability
5.  **Use `patchwork` tags** (A, B, C…) for multi-panel figures
6.  **Save as vector formats** (PDF, SVG) for maximum quality and
    editability
7.  **Consider upsampling** for smoother appearance in final figures
