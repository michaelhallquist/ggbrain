# ggbrain

ggbrain draws slices of NIfTI brain images with ggplot2. Layer statistical maps or atlas regions over an anatomical image, choose slice locations in millimeters or by voxel index, and save the rendered panels with `ggsave()`.

## Installation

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

figure <- render(brain)
plot(figure)
ggplot2::ggsave("brain-montage.png", plot = figure, width = 8, height = 4, dpi = 300)
```

![Three axial slices with a signed prediction-error overlay and MNI slice coordinates.](man/figures/README-montage.png)

The signed and absolute prediction-error maps share a 2.3 mm grid. Pair them with the anatomy and atlas whose filenames end in `_pe_grid.nii.gz`. The separate 2 mm anatomy and atlas still work together. See the [data notes](inst/extdata/prediction-error-maps.txt) for the source and preparation details.

Supply images on the same voxel grid. ggbrain checks their dimensions, voxel sizes, and voxel-to-world transforms. For a 4D NIfTI file, select a single 1-based volume with `images(c(activation = path), volumes = 3)`.

## Use the same clusters for a figure and table

`stat_clusters()` names a 3D result for other plot components to use. Here the figure selects slices through the peaks of the three largest clusters, while the table includes every cluster of at least 40 voxels.

```r
analysis <- ggbrain() +
  images(c(underlay = anatomy, z = activation)) +
  stat_clusters("z[z != 0]", name = "clusters", min_clust_size = 40, nn = 1)

cluster_table(analysis, stat = "clusters")
montage <- analysis +
  slices(cluster_slices(stat = "clusters", nclusters = 3, slice_at = "peak")) +
  geom_brain("underlay") +
  geom_brain("clusters", mapping = ggplot2::aes(fill = cluster_id))
plot(montage)
```

The package vignettes cover [slice selection and contrasts](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_introduction.html), [atlas labels](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_labels.html), and [plot aesthetics](https://michaelhallquist.github.io/ggbrain/articles/ggbrain_aesthetics.html). Open the installed guides with `browseVignettes("ggbrain")`.
