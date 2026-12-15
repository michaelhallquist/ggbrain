watershed_spec <- function(z, spacing = 1) {
  a <- array(0, c(length(z), 3, 3))
  a[, 2, 2] <- z
  vol <- RNifti::asNifti(a)
  RNifti::sform(vol) <- structure(diag(c(spacing, 1, 1, 1)), code = 4L)
  ggbrain() + images(list(z = vol, atlas = RNifti::asNifti(1 * (a != 0), reference = vol))) +
    define(parent := cluster_voxels(z, nn = 1))
}

test_that("prominence uses the saddle, spacing uses mm and thresholds are inclusive", {
  p <- watershed_spec(c(9, 6, 8, 1, 7), spacing = 2) +
    define(all_peaks := subcluster_voxels(parent, min_peak_dist = 4, min_prominence = 2)) +
    define(prominent := subcluster_voxels(parent, min_peak_dist = 0, min_prominence = 2.01)) +
    define(distant := subcluster_voxels(parent, min_peak_dist = 4.01)) +
    define(merged := subcluster_voxels(parent, min_peak_dist = 0, min_size = 3))
  tbl <- cluster_table(p)
  peaks <- function(name) sort(tbl$peak_value[tbl$cluster_source == name])
  expect_equal(peaks("all_peaks"), c(7, 8, 9))
  expect_equal(peaks("prominent"), c(7, 9))
  expect_equal(peaks("distant"), c(7, 9))
  expect_equal(peaks("merged"), 9)
  expect_equal(unname(as.vector(tapply(tbl$voxels, tbl$cluster_source, sum))), rep(5, 5))
})

test_that("a small basin merges across the higher saddle even if the other peak is taller", {
  p <- watershed_spec(c(9, 8, 8, 1, 6, 3, 7, 7, 7)) +
    define(kids := subcluster_voxels(parent, min_peak_dist = 0, min_size = 3))
  regions <- cluster_table(p, "kids")
  expect_equal(regions$peak_value, c(7, 9))
  expect_identical(regions$voxels, c(5L, 4L))
})

test_that("coordinate sums larger than the integer limit give finite centroids", {
  dims <- c(65536L, 1L, 1L)
  parent <- list(labels = array(1L, dims), values = array(1, dims), affine_mm = diag(4),
                 info = data.frame(cluster_id = 1L, side = "positive"), reference_image = "z")
  kids <- compute_subclusters_3d(NULL, subcluster_voxels(par), parent, NULL, 1L)
  expect_equal(kids$info$com_i, 32768.5)
})

test_that("invalid statistics are rejected only inside the selected parents", {
  p <- watershed_spec(c(7, 2, 6, 0, 4)) +
    define(kids := subcluster_voxels(parent, stat = 1 / (z - 2), parents = 2))
  region <- cluster_table(p, "kids")
  expect_equal(region$peak_value, 0.5)
  expect_identical(region$subcluster_id, "2a")
  bad <- p + define(invalid := subcluster_voxels(parent, stat = 1 / (z - 2)))
  expect_error(cluster_table(bad, "invalid"), "numeric and finite")

  mask <- array(0, c(5, 3, 3))
  mask[, 2, 2] <- c(1, 1, 1, 0, 1)
  raw <- array(NaN, c(5, 3, 3))
  raw[, 2, 2] <- c(8, NaN, 7, NaN, 4)
  mask_vol <- RNifti::asNifti(mask)
  raw_vol <- RNifti::asNifti(raw, reference = mask_vol)
  q <- ggbrain() + images(list(mask = mask_vol, raw = raw_vol)) +
    define(par := cluster_voxels(mask, nn = 1)) +
    define(ok := subcluster_voxels(par, stat = raw, parents = 2))
  expect_equal(cluster_table(q, "ok")$peak_value, 4)
  bad_raw <- q + define(nan_in_parent := subcluster_voxels(par, stat = raw, parents = 1))
  expect_error(cluster_table(bad_raw, "nan_in_parent"), "numeric and finite")
})

test_that("plateaus, equal-height peaks, empty and tiny parents are deterministic", {
  p <- watershed_spec(c(4, 4, 2, 4, 4, 0, 1)) +
    define(kids := subcluster_voxels(parent, min_peak_dist = 0)) +
    define(tiny := subcluster_voxels(parent, min_size = 20)) +
    define(empty := cluster_voxels(z[z > 10])) +
    define(none := subcluster_voxels(empty))
  kids <- cluster_table(p, "kids")
  expect_identical(kids$voxels, c(3L, 2L, 1L))
  expect_identical(kids$subcluster_id, c("1a", "1b", "2a"))
  expect_equal(kids$peak_i, c(1, 4, 7))
  expect_identical(cluster_table(p, "tiny")$voxels, c(5L, 1L))
  blank <- cluster_table(p, "none", atlas = "atlas", return_overlap = TRUE)
  expect_identical(blank$clusters$subcluster_id, character())
  expect_identical(blank$overlap$parent_index, integer())
  expect_identical(subcluster_suffix(c(1, 26, 27, 52, 53, 703)), c("a", "z", "aa", "az", "ba", "aaa"))
})

test_that("opposite tails stay separate, atlas and formatted reports preserve hierarchy", {
  p <- watershed_spec(c(-6, -1, -5, 3, 3, 3, 3)) +
    define(kids := subcluster_voxels(parent, min_peak_dist = 0))
  report <- cluster_table(p, "kids", atlas = "atlas", return_overlap = TRUE, subpeaks = TRUE)
  expect_identical(report$clusters$subcluster_id, c("1a", "2a", "2b"))
  expect_identical(report$clusters$parent_index, c(1L, 2L, 2L))
  expect_identical(report$clusters$side, c("positive", "negative", "negative"))
  expect_equal(report$clusters$peak_value, c(3, -6, -5))
  expect_identical(report$overlap$subcluster_id, report$clusters$subcluster_id)
  expect_equal(report$overlap$pct_cluster, rep(100, 3))
  expect_identical(format_cluster_table(report)$Cluster, report$clusters$subcluster_id)
  expect_match(attr(report$clusters, "table_note"), "watershed")
  expect_match(attr(report$clusters, "table_note"), "6-connected")
  expect_identical(format_cluster_table(cluster_table(p))$Cluster, c("1", "2", "1a", "2a", "2b"))
})

test_that("native stat expressions, parent selection and downstream labels resolve in order", {
  p <- watershed_spec(c(1, 2, 3, 4, 5, 0, 6)) +
    define(children := subcluster_voxels(flat, stat = terrain, parents = 1, min_peak_dist = 0)) +
    define(terrain := (z - 3) * 2) +
    define(flat := cluster_voxels(z != 0, nn = 1)) +
    define(first := children[children.subcluster_id == "1a"])
  tbl <- cluster_table(p, "children")
  expect_identical(tbl$voxels, c(3L, 2L))
  expect_equal(tbl$peak_value, c(-4, 4))
  expect_equal(tbl$mean_value, c(-2, 3))
  view <- p + slices(cluster_slices("children", n = 2, plane = "x", at = "peak")) +
    target_resolution(0.5, "cubic") +
    geom_brain("first", ggplot2::aes(fill = subcluster_id)) +
    geom_outline("children", ggplot2::aes(group = subcluster_id), color = "white") +
    annotate_crosshairs(stat = "children", at = "peak")
  built <- ggbrain_build(view)
  expect_equal(built$slices$slice_number, c(1, 5))
  expect_identical(built$clusters$children$labels[, 2, 2], c(1L, 1L, 1L, 2L, 2L, NA, NA))
  expect_identical(built$clusters$children$report$clusters$subcluster_id, tbl$subcluster_id)
  expect_silent(render(built))
})

test_that("subpeaks inherit the region id and remain indented in formatted reports", {
  p <- watershed_spec(c(7, 2, 6)) + define(kids := subcluster_voxels(parent, min_peak_dist = 4))
  t <- cluster_table(p, "kids", subpeaks = TRUE, min_peak_dist = 0)
  expect_identical(t$subcluster_id, c("1a", "1a"))
  expect_identical(t$is_subpeak, c(FALSE, TRUE))
  expect_identical(format_cluster_table(t)$Cluster, c("1a", ""))
})

test_that("connectivity follows the parent and indexed edges never wrap around", {
  # End of one row and start of the next are joined only by a low path.
  z <- array(0, c(4, 3, 2))
  z[, 1, 1] <- c(1, 1, 1, 7)
  z[1, 2, 1] <- 6
  p <- ggbrain() + images(list(z = RNifti::asNifti(z))) +
    define(par := cluster_voxels(z, nn = 1)) +
    define(kids := subcluster_voxels(par, min_peak_dist = 0, min_prominence = 5))
  expect_equal(nrow(cluster_table(p, "kids")), 2L)

  for (nn in 1:3) {
    a <- array(0, c(4, 4, 4))
    a[1, 1, 1] <- 5
    a[2, 2, 1] <- 3
    a[3, 3, 2] <- 6
    p <- ggbrain() + images(list(z = RNifti::asNifti(a))) +
      define(par := cluster_voxels(z, nn = nn)) +
      define(kids := subcluster_voxels(par, min_peak_dist = 0, min_prominence = 10))
    expect_identical(cluster_table(p, "kids")$voxels, cluster_table(p, "par")$voxels)
  }
})

test_that("one define call can register parent and watershed with caller options", {
  threshold <- 2
  p <- watershed_spec(c(7, 2, 4)) + define(
    base := cluster_voxels(z, nn = 1),
    kids := subcluster_voxels(base, stat = z, method = "watershed",
                             min_prominence = threshold, min_peak_dist = 0)
  )
  expect_equal(cluster_table(p, "kids")$voxels, c(2, 1))
  expect_error(define(r := z, r := z + 1), "Duplicate")
})

test_that("quoted parent vectors retain mixed-sign components and original ranks", {
  p <- watershed_spec(c(-7, -2, 6, 0, 3, 3, 0, 4)) +
    define(both := cluster_voxels(z, sided = "two_sided")) +
    define("kids := subcluster_voxels(both, parents = c(1, 3), min_peak_dist = 0)") +
    define("range_kids := subcluster_voxels(both, parents = 1:2, min_peak_dist = 0)")
  tbl <- cluster_table(p, "kids")
  expect_identical(tbl$subcluster_id, c("1a", "1b", "3a"))
  expect_true(all(tbl$side == "two_sided"))
  expect_equal(tbl$peak_value, c(-7, 6, 4))
  expect_match(attr(tbl, "table_note"), "parent indices 1, 3")
  expect_match(attr(tbl, "table_note"), "minimum region size 1 voxel ")
  expect_identical(cluster_table(p, "range_kids")$subcluster_id, c("1a", "2a", "1b"))
  ranks <- c(1, 3)
  expect_error(define("kids := subcluster_voxels(both, parents = ranks)"), "ranks")
})

test_that("invalid parents and controls fail clearly, quoted definitions work", {
  p <- watershed_spec(c(4, 1, 4))
  txt <- p + define("kids := ggbrain::subcluster_voxels('parent', stat = 'z', min_peak_dist = 0)")
  expect_equal(nrow(cluster_table(txt, "kids")), 2)
  expect_error(subcluster_voxels(parent, stat = "   "))
  expect_error(subcluster_voxels(parent, min_size = 0))
  expect_error(subcluster_voxels(parent, min_peak_dist = -1))
  expect_error(subcluster_voxels(parent, min_prominence = Inf))
  expect_error(subcluster_voxels(parent, method = "unknown"))
  expect_error(cluster_table(p + define(kids := subcluster_voxels(z))), "must name")
  expect_error(cluster_table(p + define(kids := subcluster_voxels(parent, parents = 3))), "parent cluster")
  expect_error(cluster_table(p + define(kids := subcluster_voxels(parent, stat = kids))), "Circular")
  expect_match(attr(cluster_table(p + define(one := subcluster_voxels(parent, parents = 1, min_size = 2)), "one"),
                    "table_note"),
               "parent index 1.*minimum region size 2 voxels")
  disconnected <- array(c(1L, NA_integer_, 1L), c(3, 1, 1))
  xyz <- matrix(c(0, 2, 0, 0, 0, 0), ncol = 3)
  expect_error(watershed_3d_cpp(disconnected, c(5, 4), xyz, 1L, 0, 5, 1L), "connected")
})

test_that("the manuscript watershed partitions all of Component 1 into connected regions", {
  ext <- function(name) system.file("extdata", name, package = "ggbrain", mustWork = TRUE)
  p <- ggbrain() + images(c(mag = ext("absolute_pe_ptfce_fwe_p05.nii.gz"),
                            raw = ext("absolute_pe_unthresholded.nii.gz"))) +
    define(par := cluster_voxels(mag, nn = 1, min_clust_size = 20)) +
    define(kids := subcluster_voxels(par, stat = raw, parents = 1,
                                     min_prominence = 3, min_peak_dist = 12, min_size = 50)) +
    slices("z = -4.4") + geom_brain("kids")
  built <- ggbrain_build(p)
  children <- built$clusters$kids
  expect_identical(which(!is.na(children$labels)), which(built$clusters$par$labels == 1))
  expect_equal(sum(children$info$size), 20760)
  expect_identical(nrow(children$info), 14L)
  for (i in 1:14) {
    mask <- children$labels == i & !is.na(children$labels)
    expect_equal(nrow(find_3d_clusters(mask, nn = 1)), 1L)
  }
  expect_silent(fig <- render(built))
  palette <- fig[[1]]$scales$scales[[1]]$palette
  expect_silent(colors <- palette(14))
  expect_false(anyNA(colors))
  expect_length(unique(colors), 14L)
})
