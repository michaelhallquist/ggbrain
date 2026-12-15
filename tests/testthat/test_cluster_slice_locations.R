crosshair_segments <- function(panel) {
  data <- ggplot2::ggplot_build(panel)$data
  dplyr::bind_rows(Filter(function(layer) all(c("xend", "yend") %in% names(layer)), data))
}

test_that("slices, crosshairs and tables agree on calculated counts and named infinity", {
  values <- array(0, c(5, 5, 3))
  values[1, 1, 1] <- 9
  values[2:3, 3, 2] <- 6
  values[2:4, 5, 3] <- 3
  img <- ggbrain_images$new(list(z = RNifti::asNifti(values)))
  base <- ggbrain(images = img) + define(cl := cluster_voxels(z, nn = 1))

  check_limit <- function(n, expected_planes) {
    expect_equal(cluster_table(base, stat = "cl", n = n)$peak_k, expected_planes)
    p <- base + slices(cluster_slices("cl", n = n, at = "peak")) +
      geom_brain("z") + annotate_crosshairs(stat = "cl", n = n, gap = 0)
    fig <- render(p)
    expect_equal(p$ggb_plot$slices$slice_number, expected_planes)
    for (i in seq_along(p$ggb_plot$slices$slice_number)) {
      expect_equal(nrow(crosshair_segments(fig[[i]])), 2L)
    }
  }

  check_limit(2 - .Machine$double.eps, c(3, 2))
  check_limit(c(limit = Inf), c(3, 2, 1))
  expect_no_error(annotate_crosshairs(c(x = 0, y = 0, z = 0), n = c(limit = Inf)))
})

test_that("peak slices use signed contrast magnitude within size-ranked clusters", {
  values <- array(0, c(8, 7, 5))
  values[2:4, 2, 2] <- c(4, 8, 8)
  values[4:7, 5, 4] <- c(-2, -3, -4, -7)
  values[8, 7, 1] <- 99
  reference <- array(1, dim(values))
  img <- ggbrain_images$new(list(
    observed = RNifti::asNifti(values + reference),
    reference = RNifti::asNifti(reference)
  ))

  p <- ggbrain(images = img) + define(clusters := cluster_voxels((observed - reference)[abs(observed - reference) > 1], min_clust_size = 2, nn = 1)) +
    slices(cluster_slices("clusters", n = 2, plane = "sagittal", at = "peak")) +
    geom_brain("clusters")
  fig <- render(p)
  expect_equal(p$ggb_plot$slices$slice_number, c(7, 3))
  report <- cluster_table(p)
  expect_identical(report$side, c("negative", "positive"))
  expect_identical(report$voxels, c(4L, 3L))
  expect_equal(report$peak_value, c(-7, 8))
  expect_identical(report$peak_i, c(7L, 3L))
})

test_that("nearest cluster voxels are selected by physical distance", {
  values <- array(0, c(5, 5, 5))
  values[2:4, 3, 2:4] <- 5
  values[3, 3, 3] <- 0
  volume <- RNifti::asNifti(values)
  RNifti::sform(volume) <- structure(diag(c(1, 1, 4, 1)), code = 2L)
  img <- ggbrain_images$new(list(map = volume))

  base <- ggbrain(images = img) + define(clusters := cluster_voxels(map, nn = 1)) + geom_brain("map")
  for (at in c("center_of_mass", "nearest")) {
    p <- base + slices(cluster_slices("clusters", n = 1, plane = "x", at = at)) +
      slices("i = 4") + annotate_crosshairs(stat = "clusters", at = at, gap = 0)
    fig <- render(p)
    expect_equal(p$ggb_plot$slices$slice_number, c(if (at == "nearest") 2 else 3, 4))
    expect_equal(nrow(crosshair_segments(fig[[1]])), 2L)
    expect_equal(nrow(crosshair_segments(fig[[2]])), 0L)
  }
})

test_that("peak slices and crosshairs use exact voxels even on a fine grid", {
  values <- array(0, c(7, 7, 4))
  values[2:3, 2:3, 1] <- 3
  values[2:3, 2:3, 2] <- 2
  values[5:6, 5:6, 1] <- -4
  values[5:6, 5:6, 2] <- -2
  volume <- RNifti::asNifti(values)
  affine <- diag(c(1, 1, 0.03, 1))
  affine[3, 4] <- 0.02
  RNifti::sform(volume) <- structure(affine, code = 2L)
  img <- ggbrain_images$new(list(map = volume))

  p <- ggbrain(images = img) +
    define(active := map[abs(map) > 1]) +
    slices(c("k = 2", "i = 2")) +
    define(clusters := cluster_voxels(active)) +
    slices(cluster_slices("clusters", n = 2, at = "peak")) +
    geom_brain("active", name = "Activation") +
    annotate_crosshairs(stat = "clusters", color = "gold", linewidth = 0.8,
                        gap = 0, linetype = "solid", lineend = "round")

  expect_silent(figure <- render(p))
  expect_equal(p$ggb_plot$slices$slice_number, c(2, 2, 1))
  report <- cluster_table(p)
  expect_equal(report$peak_k, c(1, 1))
  expect_equal(report$peak_value, c(3, -4))

  expect_equal(nrow(crosshair_segments(figure[[1]])), 0L)
  expect_equal(nrow(crosshair_segments(figure[[2]])), 2L)
  axial <- crosshair_segments(figure[[3]])
  expect_equal(nrow(axial), 4L)
  expect_equal(axial$x[axial$x == axial$xend], c(1, 4))
  expect_equal(axial$y[axial$y == axial$yend], c(1, 4))
  expect_true(all(axial$colour == "gold" & axial$linewidth == 0.8 & axial$linetype == "solid"))
  expect_equal(crosshair_segments(render(p)[[3]]), axial)
})

test_that("peak selection respects two-sided connectivity", {
  values <- array(0, c(4, 5, 4))
  values[2, 2:3, 2] <- c(5, -6)
  img <- ggbrain_images$new(list(map = RNifti::asNifti(values)))
  p <- ggbrain(images = img) + define(clusters := cluster_voxels(map, nn = 1, sided = "two_sided")) +
    slices(cluster_slices("clusters", n = 1, plane = "coronal", at = "peak")) + geom_brain("map")
  fig <- render(p)
  expect_equal(p$ggb_plot$slices$slice_number, 3)
  expect_equal(cluster_table(p)$peak_value, -6)
  expect_equal(cluster_table(p)$voxels, 2)
})

test_that("peak crosshairs work on nearest-voxel selections and coexist with world coordinates", {
  values <- array(0, c(5, 5, 5))
  values[2:3, 2:3, 2:3] <- 2
  img <- ggbrain_images$new(list(map = RNifti::asNifti(values)))
  p <- ggbrain(images = img) +
    define(clusters := cluster_voxels(map)) +
    slices(cluster_slices("clusters", n = 1, at = "nearest")) +
    geom_brain("map") +
    annotate_crosshairs(stat = "clusters", gap = 0)

  expect_silent(figure <- render(p))
  expect_equal(nrow(crosshair_segments(figure[[1]])), 2L)

  with_xyz <- p + annotate_crosshairs(data.frame(x = 2, y = 2, z = NA), gap = 0)
  manual <- crosshair_segments(render(with_xyz)[[1]])
  expect_equal(nrow(manual), 4L)
  expect_setequal(manual$x[manual$x == manual$xend], c(1, 2))
  expect_setequal(manual$y[manual$y == manual$yend], c(1, 2))
  expect_error(annotate_crosshairs(data.frame(x = 0, y = 0, z = 0), stat = "clusters"),
               "mutually exclusive")
})
