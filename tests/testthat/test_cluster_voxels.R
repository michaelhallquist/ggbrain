cluster_example <- function() {
  z <- array(0, c(8, 7, 5))
  z[2:4, 2, 2] <- c(4, 8, 8)
  z[4:7, 5, 4] <- c(-2, -3, -4, -7)
  z[8, 7, 1] <- 99
  img <- ggbrain_images$new(list(z = RNifti::asNifti(z)))
  ggbrain(images = img) + define(active := z[z != 0]) +
    define(clusters := cluster_voxels(active, nn = 1, min_clust_size = 2))
}

test_that("one native statistic serves multiple slice requests and a complete report", {
  brain <- cluster_example()
  tbl <- cluster_table(brain, stat = "clusters")
  expect_identical(tbl$voxels, c(4L, 3L))
  expect_equal(tbl$peak_value, c(-7, 8))
  expect_equal(tbl$peak_i, c(7, 3))
  expect_identical(tbl$side, c("negative", "positive"))
  expect_match(attr(tbl, "table_note"), "6-connected")
  expect_equal(cluster_table(brain, n = 1)$voxels, 4)
  with_peaks <- cluster_table(brain, subpeaks = TRUE)
  expect_equal(with_peaks$peak_i[!with_peaks$is_subpeak], tbl$peak_i)

  p <- brain +
    slices(cluster_slices(stat = "clusters", n = 1, at = "peak")) +
    slices(cluster_slices(stat = "clusters", n = 1, plane = "x", at = "nearest")) +
    geom_brain("clusters")
  expect_silent(fig <- render(p))
  expect_true(inherits(fig[[1]]$scales$scales[[1]], "ScaleDiscrete"))
  expect_equal(p$ggb_plot$slices$slice_number, c(4, 5))
  expect_equal(cluster_table(p), tbl)
  expect_identical(p$ggb_images$get_image_names(), "z")
})

test_that("filtered membership retains IDs and metadata through display resampling", {
  p <- cluster_example() + define(small := clusters[clusters.rank == 2]) +
    slices(c("k = 2", "k = 4")) + target_resolution(0.5, "cubic") +
    geom_brain("small", mapping = ggplot2::aes(fill = cluster_id)) +
    geom_brain("clusters", mapping = ggplot2::aes(fill = voxels)) +
    geom_region_label_repel("clusters", ggplot2::aes(label = cluster_id))
  expect_silent(fig <- render(p))
  d <- p$get_slice_data("small")[[1]]
  expect_true(is.factor(d$cluster_id))
  keep <- !is.na(d$value)
  expect_equal(unique(d$value[keep]), 2)
  expect_equal(unique(as.character(d$cluster_id[keep])), "2")
  expect_equal(unique(d$voxels[keep]), 3)
  expect_equal(unique(d$peak_value[keep]), 8)
  expect_true(all(is.na(p$get_slice_data("small")[[2]]$value)))
})

test_that("statistic peaks are available on independently selected slices", {
  p <- cluster_example() + slices(c("k = 2", "k = 3", "k = 4")) +
    geom_brain("clusters", mapping = ggplot2::aes(fill = side, alpha = voxels), alpha_cutoff = 4) +
    annotate_crosshairs(stat = "clusters", at = "peak", gap = 0)
  fig <- render(p)
  segments <- function(i) {
    layers <- ggplot2::ggplot_build(fig[[i]])$data
    sum(vapply(layers, function(d) if ("xend" %in% names(d)) nrow(d) else 0L, integer(1)))
  }
  expect_equal(vapply(1:3, segments, integer(1)), c(2, 0, 2))
})

test_that("statistics and contrasts are resolved in dependency order", {
  p <- cluster_example() + define(second := cluster_voxels(large)) +
    define(large := z[clusters.voxels >= 4])
  expect_equal(cluster_table(p, stat = "second")$peak_value, -7)
  expect_equal(cluster_table(p)$cluster_source, c("clusters", "clusters", "second"))
  expect_equal(cluster_table(p, "second")$voxels, 4)
  empty <- p + define(empty := cluster_voxels(z[z > 100]))
  expect_equal(nrow(cluster_table(empty, stat = "empty")), 0L)
  expect_silent(fig <- render(empty + slices("k = 2") + geom_brain("empty")))
})

test_that("ambiguous names, cycles and inconsistent cluster parameters fail clearly", {
  p <- cluster_example()
  expect_error(p + define(clusters := cluster_voxels(z)), "Duplicate")
  expect_error(cluster_table(p + define(z := cluster_voxels(active))), "already used")
  expect_error(cluster_table(p + define(active := cluster_voxels(z))), "already used")
  expect_error(cluster_table(p + define(loop := cluster_voxels(loop))), "Circular")
  cycle <- p + define(mask := z[other.rank == 1]) + define(other := cluster_voxels(mask))
  expect_error(cluster_table(cycle), "Circular")
  expect_error(cluster_table(p, stat = "unknown"), "Unknown cluster statistic")
  expect_named(formals(cluster_slices), c("stat", "n", "plane", "at"))
  expect_false(any(c("definition", "nn", "sided", "layer", "min_clust_size") %in% names(formals(cluster_table))))
  expect_error(cluster_slices("clusters", n = 0))
  expect_error(cluster_slices("clusters", plane = "unknown"))
  expect_error(cluster_slices("clusters", at = "unknown"))
  expect_error(annotate_crosshairs(at = "peak"), "stat")
  expect_error(annotate_crosshairs(c(x = 1, y = 1, z = 1), stat = "clusters"), "mutually exclusive")
})

test_that("one render computes membership once across consumers", {
  skip_if_not_installed("testthat", "3.2.0")
  compute <- compute_clusters_3d
  calls <- 0L
  testthat::local_mocked_bindings(compute_clusters_3d = function(...) {
    calls <<- calls + 1L
    compute(...)
  })
  p <- cluster_example() +
    slices(cluster_slices(stat = "clusters", n = 1, at = "peak")) +
    slices(cluster_slices(stat = "clusters", n = 2, plane = "x")) +
    geom_brain("clusters") + annotate_crosshairs(stat = "clusters")
  fig <- render(p)
  expect_equal(calls, 1L)
  tbl <- cluster_table(p)
  expect_equal(calls, 2L)
  expect_equal(nrow(tbl), 2L)
})

test_that("named statistics respect connectivity, sidedness and atlas reporting", {
  z <- atlas <- array(0, c(5, 5, 5))
  z[2:3, 2:3, 2] <- 3
  z[2:3, 2:3, 3] <- -5
  atlas[z != 0] <- 7
  img <- ggbrain_images$new(list(z = RNifti::asNifti(z), atlas = RNifti::asNifti(atlas)))
  p <- ggbrain(images = img) +
    define(split := cluster_voxels(z, nn = 1)) +
    define(joined := cluster_voxels(z, nn = 1, sided = "two_sided"))
  expect_equal(cluster_table(p, stat = "split")$voxels, c(4, 4))
  report <- cluster_table(p, stat = "joined", atlas = "atlas", return_overlap = TRUE)
  expect_equal(report$clusters$voxels, 8)
  expect_equal(report$clusters$peak_value, -5)
  expect_equal(report$overlap$pct_cluster, 100)
  view <- p + slices("k = 2") + geom_brain("z") +
    geom_outline("split[split.rank <= 2]", mapping = ggplot2::aes(group = cluster_id), colour = "white")
  expect_silent(fig <- render(view))
})

test_that("cluster_slices accepts n = Inf and empty cluster_table retains spatial transform note", {
  a <- array(0, c(8, 8, 4))
  a[2:4, 2:4, 2] <- 5
  a[5:6, 5:6, 3] <- -4
  nii <- RNifti::asNifti(a)
  RNifti::sform(nii) <- structure(diag(c(2, 2, 2, 1)), code = 4L)

  base <- ggbrain() + images(list(a = nii)) +
    define(clusters := cluster_voxels(a)) +
    define(empty := cluster_voxels(a[a > 100]))

  # n = Inf selects all surviving clusters without spurious warnings
  p_all <- base + slices(cluster_slices("clusters", n = Inf)) + geom_brain("clusters")
  expect_silent(fig <- render(p_all))
  expect_equal(p_all$ggb_plot$slices$slice_number, c(2, 3))

  # n = Inf still warns when 0 clusters exist
  p_empty <- base + slices("k = 2") + slices(cluster_slices("empty", n = Inf)) + geom_brain("a")
  expect_warning(render(p_empty), "Only 0 cluster")

  # Empty cluster table preserves MNI152 coordinate space note
  empty_tbl <- cluster_table(base, stat = "empty")
  expect_equal(nrow(empty_tbl), 0L)
  expect_match(attr(empty_tbl, "table_note"), "MNI152 world space")
})

test_that("cluster_table validates unknown stat names before running 3D clustering", {
  skip_if_not_installed("testthat", "3.2.0")
  calls <- 0L
  testthat::local_mocked_bindings(compute_clusters_3d = function(...) {
    calls <<- calls + 1L
    stop("should not be called")
  })
  p <- cluster_example()
  expect_error(cluster_table(p, stat = "unknown"), "Unknown cluster statistic")
  expect_equal(calls, 0L)
})
