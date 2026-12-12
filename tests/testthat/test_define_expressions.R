test_that("define captures unquoted arithmetic expressions", {
  definition <- define(zdiff := img1 - img2)

  expect_named(definition$ggb_contrasts, "zdiff")
  expect_identical(definition$ggb_contrasts$zdiff, "img1 - img2")
})

test_that("define preserves existing character inputs", {
  from_string <- define("zdiff := img1 - img2")
  from_named <- define(c(zdiff = "img1 - img2"))

  expect_identical(from_string$ggb_contrasts, from_named$ggb_contrasts)
})

test_that("define requires a simple name for unquoted definitions", {
  expect_error(
    define("not a name" := img1 - img2),
    "simple name"
  )
})

test_that("cluster definitions capture volume expressions and evaluate clustering options in the caller", {
  active <- 99
  connectivity <- 1L
  extent <- 2L
  component <- define(regions := ggbrain::cluster_voxels(active[active > 2],
    nn = connectivity, min_clust_size = extent))
  spec <- component$ggb_cluster_stats$regions
  expect_s3_class(spec, "ggbrain_cluster_spec")
  expect_identical(spec$definition, "active[active > 2]")
  expect_identical(spec$nn, connectivity)
  expect_identical(spec$min_clust_size, extent)
  expect_null(component$ggb_contrasts)
  expect_identical(spec, define("regions := cluster_voxels(active[active > 2], nn = 1L, min_clust_size = 2L)")$ggb_cluster_stats$regions)
  expect_error(define(regions := cluster_voxels()), "Supply an image")
  expect_error(define(regions := cluster_voxels(active, nn = 4)), "nn")
  expect_error(define(regions := cluster_voxels(active, min_clust_size = 0)), "min_clust_size")
  expect_error(define(regions := cluster_voxels(active, sided = "left")), "bisided")
})

test_that("a batch can combine native contrasts and cluster definitions in dependency order", {
  z <- array(0, c(7, 5, 3))
  z[2:4, 3, 2] <- c(3, 7, 4)
  z[6, 2, 2] <- -5
  sources <- define(c(
    large = "active[regions.voxels >= 3]",
    regions = "ggbrain::cluster_voxels(active, nn = 1)",
    active = "z[z != 0]"
  ))
  brain <- ggbrain() + images(list(z = RNifti::asNifti(z))) + sources
  report <- cluster_table(brain, "regions")
  expect_equal(report$voxels, c(3, 1))
  expect_equal(report$peak_value, c(7, -5))
  view <- brain + slices(cluster_slices("regions", n = 1, at = "peak")) + geom_brain("large")
  pixels <- view$get_slice_data("large")[[1]]$value
  expect_equal(sort(pixels[!is.na(pixels)]), c(3, 4, 7))
  expect_error(cluster_table(brain, "large"), "Unknown cluster statistic")
})
