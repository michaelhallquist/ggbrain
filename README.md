# ggbrain

ggbrain draws slices of NIfTI brain images with ggplot2. Layer statistical maps or atlas regions over an anatomical image, choose slice locations in millimeters or by voxel index, and save the figure directly with `ggsave()`.

## Installation

The development version requires R 4.3.0 or later and patchwork 1.3.0 or later.

```r
install.packages("ggbrain")
```

To install the development version from GitHub, use `remotes::install_github("michaelhallquist/ggbrain")`.

## Draw and save a slice montage

This example uses two aligned images included with the package. The name `underlay` selects the default grayscale anatomical layer. The second layer shows the pTFCE-corrected signed prediction-error map in color.

```r
library(ggbrain)

anatomy <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
activation <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

brain <- ggbrain(base_size = 11) +
  images(c(underlay = anatomy, activation = activation)) +
  slices(c("z = 0", "z = 20", "z = 40")) +
  geom_brain("underlay") +
  geom_brain("activation", name = "PE z") +
  annotate_coordinates()

brain
ggplot2::ggsave("brain-montage.png", plot = brain, width = 8, height = 4, dpi = 300)
```

![Three axial slices with a signed prediction-error overlay and MNI slice coordinates.](man/figures/README-montage.png)

Typing `brain` at the console or in a notebook displays the figure. Inside a loop or function, use `print(brain)`. Add figure settings directly to the plot, then keep working with the result.

```r
styled <- brain +
  ggplot2::labs(title = "Signed prediction error", subtitle = "Axial slices") +
  ggplot2::theme(legend.position = "bottom") +
  patchwork::plot_layout(ncol = 3) +
  patchwork::plot_annotation(tag_levels = "A")

ggplot2::ggsave("brain.pdf", plot = styled, width = 8, height = 4)
```

`labs()` labels the whole figure. Use `slices(title = ...)` to name individual panels. Shared themes apply to all slices and the figure, with `slices(theme_custom = ...)` taking precedence; use `theme_figure()` or `theme_slices()` to style the figure and slice panels separately. Use `render(styled)` to edit individual ggplots.

The signed and absolute prediction-error maps share a 2.3 mm grid. Pair them with the anatomy and atlas whose filenames end in `_pe_grid.nii.gz`. The separate 2 mm anatomy and atlas still work together. See the [data notes](inst/extdata/prediction-error-maps.txt) for the source and preparation details.

Supply images on the same voxel grid. ggbrain checks their dimensions, voxel sizes, and voxel-to-world transforms. For a 4D NIfTI file, select a single 1-based volume with `images(c(activation = path), volumes = 3)`.

## Map opacity independently of color

To keep weak responses visible, map the absolute z statistic to an opacity range starting at 20%. The signed value still determines color. All displayed slices share the same opacity scale by default.

```r
faded <- geom_brain("activation", ggplot2::aes(alpha = abs(value)),
                    alpha_scale = ggplot2::scale_alpha_continuous("Absolute z", range = c(0.2, 1)))
```

Use this layer in place of `geom_brain("activation", name = "PE z")` above. Without a scale or cutoff, `aes(alpha = ...)` expects opacity values from 0 to 1.

## Draw a layer on selected slices

Keep the anatomy on every slice and show the activation map on just the two superior slices.

```r
ggbrain() +
  images(c(underlay = anatomy, activation = activation)) +
  slices(c("z = 0", "z = 20", "z = 40")) +
  geom_brain("underlay") +
  geom_brain("activation", coord = c("z = 20", "z = 40"))
```

All geoms accept `coord`, `plane` and `slice_index`. Use `plane = "axial"` for every axial slice or `slice_index = 1` for the first panel. When you combine selectors, a slice must match all of them.

## Color label backgrounds by region

For an atlas with `parcel` and `network` columns in its label table, keep the text black and use a light background to identify each network.

```r
boxes <- geom_region_label_repel(
  "atlas", ggplot2::aes(label = parcel, fill = network), color = "black",
  fill_scale = ggplot2::scale_fill_brewer("Network", palette = "Pastel1"),
  seed = 42
)
```

Add `boxes` to a plot containing the labeled atlas. Both `geom_region_label()` and `geom_region_label_repel()` keep the palette consistent across slices and independent of the underlying brain image.

## Choose what appears on top

Each geom and annotation draws in the order you add it. Here the activation map covers the crosshair lines wherever the map is opaque. To keep the lines visible over the activation, move `annotate_crosshairs()` to the end.

```r
marked <- ggbrain() +
  images(c(underlay = anatomy, activation = activation)) +
  slices("z = 20") +
  geom_brain("underlay") +
  annotate_crosshairs(c(x = 0, y = 0, z = 20)) +
  geom_brain("activation", name = "PE z")

ggbrain_build(marked)$layers[c("index", "geom", "name")]
```

Default legends follow the same order. Numeric layer indices include annotations, so use an explicit layer name when you plan to rearrange the plot.

## Inspect a montage before drawing

Use `ggbrain_build()` to check the data behind a figure. For example, look up the second panel by its display position, check the mapped values and inspect the limits of the signed color scales.

```r
built <- ggbrain_build(styled)
built$slices[c("slice_index", "coord_label")]
built$layers[c("index", "name", "source", "geom")]
pixels <- ggbrain_layer_data(built, layer = "PE z", slice = 2)
range(pixels$.ggbrain_fill, na.rm = TRUE)
built$scales$limits[built$scales$layer == "PE z" & built$scales$slice == 2]
figure <- render(built)
```

A build keeps the native volumes and prepared panels in memory for reuse. If you need only the extracted image, `ggbrain_slice_data(styled, "activation", 2, as_matrix = TRUE)[[1]]` skips layer preparation. Both approaches leave the current plot unchanged.

## Compare complete figures

Use `|` for side-by-side views and `/` to stack figures. Each montage keeps its slice arrangement, title and legends. A regular ggplot can go on either side.

```r
anatomical <- ggbrain(base_size = 11) +
  images(c(underlay = anatomy)) +
  slices(c("z = 0", "z = 20", "z = 40")) +
  geom_brain("underlay") +
  ggplot2::labs(title = "Anatomy")

comparison <- (anatomical / styled) +
  ggplot2::labs(title = "Anatomy and activation") +
  patchwork::plot_annotation(tag_levels = "I")

ggplot2::ggsave("comparison.pdf", plot = comparison, width = 9, height = 8)
```

Add layers to the individual plots before arranging them. Use `comparison + ggplot2::theme(...)` to style the outer figure and `comparison & ggplot2::theme(...)` to apply a theme throughout.

## Use the same clusters for a figure and table

`define()` names the 3D result of `cluster_voxels()` for other plot components to use. Here the figure selects slices through the peaks of the three largest clusters, while the table includes every cluster of at least 40 voxels.

```r
analysis <- ggbrain() +
  images(c(underlay = anatomy, z = activation)) +
  define(regions := cluster_voxels(z[z != 0], min_clust_size = 40, nn = 1))

cluster_table(analysis, stat = "regions")
montage <- analysis +
  slices(cluster_slices("regions", n = 3, at = "peak")) +
  geom_brain("underlay") +
  geom_brain("regions")
plot(montage)
```

The package vignettes cover [slice selection and contrasts](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_introduction.html), [atlas labels](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_labels.html), and [plot aesthetics](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_aesthetics.html). Open the installed guides with `browseVignettes("ggbrain")`.
