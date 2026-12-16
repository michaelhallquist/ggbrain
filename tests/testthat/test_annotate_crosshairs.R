crosshair_segment_data <- function(panel_gg) {
  built <- ggplot2::ggplot_build(panel_gg)
  segs <- Filter(function(df) all(c("x", "xend", "y", "yend") %in% names(df)), built$data)
  if (!length(segs)) return(data.frame())
  dplyr::bind_rows(segs)
}

test_that("annotate_crosshairs() defaults to contrasting panel text color", {
  arr <- array(1, dim = c(17, 17, 5))
  img <- ggbrain_images$new(list(underlay = RNifti::asNifti(arr)))

  # White background -> dark contrasting crosshairs
  p_light <- ggbrain(images = img, bg_color = "white") +
    slices("k = 3") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 8, y = 8, z = 2))
  seg_light <- crosshair_segment_data(render(p_light)[[1L]])
  expect_equal(nrow(seg_light), 4L)
  expect_equal(seg_light$colour, rep("gray10", 4))
  expect_equal(seg_light$alpha, rep(0.7, 4))
  expect_equal(seg_light$linetype, rep("solid", 4))
  expect_equal(sort(seg_light$x), c(3, 9, 9, 15))
  expect_equal(sort(seg_light$y), c(3, 9, 9, 15))

  # Dark background -> light contrasting crosshairs
  p_dark <- ggbrain(images = img, bg_color = "gray10") +
    slices("k = 3") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 8, y = 8, z = 2))
  seg_dark <- crosshair_segment_data(render(p_dark)[[1L]])
  expect_equal(nrow(seg_dark), 4L)
  expect_equal(seg_dark$colour, rep("gray90", 4))

  # Explicit text_color on plot is inherited when color = NULL
  p_custom_text <- ggbrain(images = img, bg_color = "white", text_color = "navy") +
    slices("k = 3") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 8, y = 8, z = 2))
  seg_custom <- crosshair_segment_data(render(p_custom_text)[[1L]])
  expect_true(all(seg_custom$colour == "navy"))

  # Per-slice bg_color overrides are reflected automatically
  p_mixed <- ggbrain(images = img, bg_color = "gray10") +
    slices("k = 2", bg_color = "white") +
    slices("k = 3", bg_color = "black") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 8, y = 8, z = NA))
  pw_mixed <- render(p_mixed)
  expect_equal(crosshair_segment_data(pw_mixed[[1L]])$colour, rep("gray10", 4))
  expect_equal(crosshair_segment_data(pw_mixed[[2L]])$colour, rep("gray90", 4))
})

test_that("default outlines contrast with the line and leave the gap and opacity intact", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(1, c(21, 21, 3)))))
  focus <- c(x = 10, y = 10, z = 1)
  p <- ggbrain(images = img) + slices("k=2") + geom_brain("a")
  plain <- render(p + annotate_crosshairs(focus, outline_width = 0))[[1]]
  expect_s3_class(ggplot2::layer_grob(plain, 2)[[1]], "segments")

  for (color in c("gray10", "gray90")) {
    outlined <- render(p + annotate_crosshairs(focus, color = color))[[1]]
    coords <- c("x", "xend", "y", "yend")
    expect_equal(crosshair_segment_data(outlined)[coords], crosshair_segment_data(plain)[coords])
    contrast <- if (color == "gray10") "white" else "black"
    for (i in c(2L, 4L)) {
      strokes <- ggplot2::layer_grob(outlined, i)[[1]]$children
      edge <- strokes[[1]]
      line <- strokes[[2]]
      expect_equal(edge$gp$col, ggplot2::alpha(contrast, 0.7))
      expect_equal(line$gp$col, ggplot2::alpha(color, 0.7))
      expect_equal(edge$gp$lwd, 0.15 * ggplot2::.pt)
      expect_equal(line$gp$lwd, 0.65 * ggplot2::.pt)
      # Only the perpendicular coordinate changes, including at the inner ends.
      fixed <- if (i == 2L) "y0" else "x0"
      offset <- if (i == 2L) "x0" else "y0"
      expect_equal(edge[[fixed]], line[[fixed]])
      expect_equal(length(edge[[offset]]), 2L)
    }
  }
  custom <- render(p + annotate_crosshairs(focus, linewidth = 0.8, outline_width = 0.1))[[1]]
  strokes <- ggplot2::layer_grob(custom, 2L)[[1]]$children
  expect_equal(strokes[[1]]$gp$lwd, 0.1 * ggplot2::.pt)
  expect_equal(strokes[[2]]$gp$lwd, 0.8 * ggplot2::.pt)
})

test_that("annotate_crosshairs() accepts named numeric vectors and validates bad inputs", {
  arr <- array(1, dim = c(5, 5, 5))
  img <- ggbrain_images$new(list(underlay = RNifti::asNifti(arr)))

  p_vec <- ggbrain(images = img) +
    slices("k = 3") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(z = 2, y = 1, x = 3), gap = 0)
  seg_vec <- crosshair_segment_data(render(p_vec)[[1L]])
  expect_equal(nrow(seg_vec), 2L)
  expect_equal(seg_vec$x[seg_vec$x == seg_vec$xend], 4) # world x = 3 -> voxel 4 (0-based sform)
  expect_equal(seg_vec$y[seg_vec$y == seg_vec$yend], 2) # world y = 1 -> voxel 2

  p_na <- ggbrain(images = img) +
    slices(c("k = 2", "k = 4")) +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 2, y = 2, z = NA), gap = 0)
  pw_na <- render(p_na)
  expect_equal(nrow(crosshair_segment_data(pw_na[[1L]])), 2L)
  expect_equal(nrow(crosshair_segment_data(pw_na[[2L]])), 2L)

  expect_error(annotate_crosshairs(c(0, 0, 20)), "must be named")
  expect_error(annotate_crosshairs(c(x = 0, y = 0)), "must be named")
  expect_error(annotate_crosshairs(c(x = "a", y = "b", z = "c")), "numeric coordinates")
  for (bad in list(-1, Inf, NA_real_, c(1, 2))) {
    expect_error(annotate_crosshairs(c(x = 0, y = 0, z = 0), gap = bad), "gap")
    expect_error(annotate_crosshairs(c(x = 0, y = 0, z = 0), outline_width = bad), "outline_width")
  }
})

test_that("annotate_crosshairs() omits out-of-bounds in-plane coordinates rather than clamping", {
  # 4mm isotropic voxels covering world coordinates 0, 4, 8, 12, 16 on each axis
  arr <- array(1, dim = c(5, 5, 5))
  vol <- RNifti::asNifti(arr)
  aff <- diag(c(4, 4, 4, 1))
  RNifti::sform(vol) <- structure(aff, code = 2L)
  img <- ggbrain_images$new(list(underlay = vol))

  # Far out-of-bounds in x should draw nothing (not clamp onto x = 16)
  p_oob <- ggbrain(images = img) +
    slices("z = 8") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 100, y = 8, z = 8))
  expect_equal(nrow(crosshair_segment_data(render(p_oob)[[1L]])), 0L)

  # Just past half a voxel + tol outside the edge (16 + 2 + 1 = 19, test at 25) should draw nothing
  p_oob_near <- ggbrain(images = img) +
    slices("z = 8") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 25, y = 8, z = 8), tol = 1, gap = 0)
  expect_equal(nrow(crosshair_segment_data(render(p_oob_near)[[1L]])), 0L)

  # Interior point halfway between voxels (x = 6 between 4 and 8, dist = 2 = step/2 > tol = 1)
  # must still match and not be falsely rejected!
  p_mid <- ggbrain(images = img) +
    slices("z = 8") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 6, y = 8, z = 8), tol = 1, gap = 0)
  seg_mid <- crosshair_segment_data(render(p_mid)[[1L]])
  expect_equal(nrow(seg_mid), 2L)
  expect_equal(seg_mid$x[seg_mid$x == seg_mid$xend], 2.5)

  # Cropped-out ijk voxel coordinate should also return NULL instead of clamping
  slc <- img$get_slices("k = 3")
  expect_null(
    ggbrain:::crosshair_annotations_for_slice(
      slices_obj = slc,
      slice_index = 1L,
      xyz = NULL,
      ijk = data.frame(slice_i = 99L, slice_j = 3L, slice_k = 3L)
    )
  )
})

test_that("annotate_crosshairs() merges extra args cleanly without bind_cols errors", {
  arr <- array(1, dim = c(5, 5, 5))
  img <- ggbrain_images$new(list(underlay = RNifti::asNifti(arr)))

  # British spelling 'colour' and overriding allow_oob in ...
  p_colour <- ggbrain(images = img, bg_color = "white") +
    slices("k = 3") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(c(x = 2, y = 2, z = 2), colour = "firebrick", allow_oob = FALSE,
                        gap = 0, linetype = "dashed", alpha = 0.9)
  expect_silent(pw_colour <- render(p_colour))
  seg <- crosshair_segment_data(pw_colour[[1L]])
  expect_equal(nrow(seg), 2L)
  expect_true(all(seg$colour == "firebrick"))
  expect_equal(seg$linetype, rep("dashed", 2))
  expect_equal(seg$alpha, rep(0.9, 2))

  # Direct helper call where extra overrides defaults and tries to pass reserved segment coords
  slc <- img$get_slices("k = 3")
  ann <- ggbrain:::crosshair_annotations_for_slice(
    slices_obj = slc,
    slice_index = 1L,
    xyz = data.frame(x = 2, y = 2, z = 2),
    color = "white",
    gap = 0,
    linetype = "dashed",
    extra = list(colour = "steelblue", linetype = "solid", allow_oob = FALSE, x = 999)
  )
  expect_equal(nrow(ann), 2L)
  expect_false("colour" %in% names(ann))
  expect_true(all(ann$color == "steelblue"))
  expect_true(all(ann$linetype == "solid"))
  expect_true(all(ann$allow_oob == FALSE))
  expect_equal(ann$x[ann$x == ann$xend], 3) # reserved 'x' was not overwritten
})

test_that("cluster peak crosshairs follow the displayed voxel grid after resizing", {
  a <- array(0, c(5, 5, 3))
  a[3, 3, 2] <- 7.25
  spec <- ggbrain() + images(list(underlay = RNifti::asNifti(array(1, dim(a))),
                                  a = RNifti::asNifti(a))) +
    define(clusters := cluster_voxels(a)) +
    slices(cluster_slices("clusters", n = 1, at = "peak", plane = "axial")) +
    slices("k=1") + geom_brain("underlay") + annotate_crosshairs(stat = "clusters", gap = 0)
  for (resolution in c(.5, 2, 10)) {
    resized <- spec + target_resolution(resolution)
    p <- render(resized)
    slice_numbers <- resized$ggb_plot$slices$slice_number
    seg <- crosshair_segment_data(p[[match(2L, slice_numbers)]])
    expect_equal(nrow(seg), 2L)
    n <- max(1, round(5 / resolution))
    expect_equal(c(seg$x[1], seg$y[2]), rep((n + 1) / 2, 2))
    expect_equal(nrow(crosshair_segment_data(p[[match(1L, slice_numbers)]])), 0L)
  }
})

test_that("nearest-neighbour crosshairs intersect the displayed cluster peak", {
  a <- array(0, c(5, 5, 3))
  a[3, 3, 2] <- 7.25
  spec <- ggbrain() + images(list(underlay = RNifti::asNifti(array(1, dim(a))),
                                  a = RNifti::asNifti(a))) +
    define(clusters := cluster_voxels(a)) +
    slices(cluster_slices("clusters", n = 1, at = "peak", plane = "axial")) +
    geom_brain("underlay") + geom_brain("a") + annotate_crosshairs(stat = "clusters", gap = 0)
  for (resolution in c(2, .25)) {
    resized <- spec + target_resolution(resolution, interpolation = "nearest")
    seg <- crosshair_segment_data(render(resized)[[1L]])
    displayed <- resized$get_slice_data("a", as_matrix = TRUE)[[1L]]
    expect_equal(nrow(seg), 2L)
    x <- seg$x[seg$x == seg$xend]
    y <- seg$y[seg$y == seg$yend]
    expect_equal(displayed[x, y], 7.25)
    peak_pixels <- which(displayed == 7.25, arr.ind = TRUE)
    expect_equal(c(x, y), unname(colMeans(peak_pixels)))
  }
})

test_that("Figure 1B crosshairs project the original magnitude extrema onto padded 1 mm slices", {
  path <- function(name) system.file("extdata", name, package = "ggbrain", mustWork = TRUE)
  mag <- RNifti::readNifti(path("absolute_pe_ptfce_fwe_p05.nii.gz"))
  peaks <- arrayInd(c(which.max(mag), which.min(mag)), dim(mag))
  xyz <- RNifti::voxelToWorld(peaks, mag)
  spec <- ggbrain() +
    images(c(underlay = path("mni_template_2009c_pe_grid.nii.gz"),
             magnitude = path("absolute_pe_ptfce_fwe_p05.nii.gz"))) +
    define(pos := cluster_voxels(magnitude[magnitude > 0], nn = 1, min_clust_size = 20)) +
    define(neg := cluster_voxels(magnitude[magnitude < 0], nn = 1, min_clust_size = 20)) +
    slices(cluster_slices("pos", n = 1, at = "center_of_mass")) +
    slices(cluster_slices("pos", n = 1, at = "peak")) +
    slices(cluster_slices("neg", n = 1, at = "peak")) +
    geom_brain("underlay") + geom_brain("magnitude") + target_resolution(1) +
    annotate_crosshairs(stat = "pos", n = 1) +
    annotate_crosshairs(stat = "neg", n = 1)
  fig <- render(spec)
  expect_equal(nrow(crosshair_segment_data(fig[[1]])), 0L)
  for (i in 1:2) {
    grid <- spec$ggb_plot$slices$slice_grid[[i + 1]]
    seg <- crosshair_segment_data(fig[[i + 1]])
    expect_equal(nrow(seg), 4L)
    expect_true(all(seg$linetype == "solid"))
    x <- unique(seg$x[seg$x == seg$xend])
    y <- unique(seg$y[seg$y == seg$yend])
    # Read the actual focus back in world space, independent of the cluster report.
    world <- c(stats::approx(grid$dim1_world, xout = x)$y,
               stats::approx(grid$dim2_world, xout = y)$y, grid$slice_coord_world)
    expect_equal(world, unname(xyz[i, ]), tolerance = 1e-6)
    expect_equal(abs(seg$x - x) * grid$pixel_spacing[1] +
                   abs(seg$y - y) * grid$pixel_spacing[2], rep(6, 4))
  }
})

test_that("world-space gaps stay circular on anisotropic, reversed axes in every plane", {
  vol <- RNifti::asNifti(array(1, c(11, 11, 11)))
  RNifti::pixdim(vol) <- c(1, 2, 4)
  RNifti::sform(vol) <- structure(diag(c(-1, 2, -4, 1)), code = 2L)
  p <- ggbrain() + images(list(underlay = vol)) + slices(c("i=5", "j=6", "k=7")) +
    geom_brain("underlay") + annotate_crosshairs(c(x = -4, y = 10, z = -24), gap = 2, linetype = "dashed")
  fig <- render(p)
  for (i in 1:3) {
    seg <- crosshair_segment_data(fig[[i]])
    expect_equal(nrow(seg), 4L)
    expect_true(all(seg$linetype == "dashed"))
    xy <- c(5, 6, 7)[-i]
    step <- c(1, 2, 4)[-i]
    expect_equal(sort(seg$x), xy[1] + c(-2, 0, 0, 2) / step[1])
    expect_equal(sort(seg$y), xy[2] + c(-2, 0, 0, 2) / step[2])
  }
})

test_that("gaps omit short arms without drawing through the focus or extending the panel", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(1, c(9, 9, 2)))))
  p <- ggbrain(images = img) + slices("k=1") + geom_brain("a")
  focus <- c(x = 1, y = 6, z = 0)
  seg <- crosshair_segment_data(render(p + annotate_crosshairs(focus, gap = 2))[[1]])
  expect_equal(nrow(seg), 2L)
  expect_equal(seg$xend, c(2, 9))
  expect_equal(seg$yend, c(1, 7))
  expect_equal(nrow(crosshair_segment_data(render(p + annotate_crosshairs(focus, gap = 10))[[1]])), 0L)
})

test_that("annotate_crosshairs(stat = ..., n = ...) limits crosshairs to the n largest clusters", {
  # Two disjoint clusters peaking on the same axial slice (k = 2):
  # cluster 1 has 4 voxels peaking at (2, 2, 2), cluster 2 has 2 voxels peaking at (5, 5, 2)
  a <- array(0, c(6, 6, 3))
  a[2:3, 2:3, 2] <- 3
  a[2, 2, 2] <- 9
  a[5:6, 5, 2] <- 4
  a[5, 5, 2] <- 8
  img <- ggbrain_images$new(list(
    underlay = RNifti::asNifti(array(1, dim(a))),
    a = RNifti::asNifti(a)
  ))
  base <- ggbrain(images = img) +
    define(clusters := cluster_voxels(a, nn = 1)) +
    slices("k = 2") +
    geom_brain("underlay", show_legend = FALSE)

  # Default n = Inf marks both clusters (4 segments = 2 crosshairs)
  seg_all <- crosshair_segment_data(render(base + annotate_crosshairs(stat = "clusters", gap = 0))[[1L]])
  expect_equal(nrow(seg_all), 4L)
  expect_setequal(seg_all$x[seg_all$x == seg_all$xend], c(2, 5))
  expect_setequal(seg_all$y[seg_all$y == seg_all$yend], c(2, 5))

  # n = 1 marks only the largest cluster (peak at x = 2, y = 2)
  seg_top1 <- crosshair_segment_data(render(base + annotate_crosshairs(stat = "clusters", n = 1, gap = 0))[[1L]])
  expect_equal(nrow(seg_top1), 2L)
  expect_equal(seg_top1$x[seg_top1$x == seg_top1$xend], 2)
  expect_equal(seg_top1$y[seg_top1$y == seg_top1$yend], 2)

  # n = 2 and n > total clusters mark both without warning
  expect_silent(seg_top2 <- crosshair_segment_data(render(base + annotate_crosshairs(stat = "clusters", n = 2, gap = 0))[[1L]]))
  expect_equal(nrow(seg_top2), 4L)
  expect_silent(seg_top5 <- crosshair_segment_data(render(base + annotate_crosshairs(stat = "clusters", n = 5, gap = 0))[[1L]]))
  expect_equal(nrow(seg_top5), 4L)

  # Works with at = "center_of_mass" and empty cluster results
  seg_com <- crosshair_segment_data(render(base + annotate_crosshairs(stat = "clusters", at = "center_of_mass", n = 1, gap = 0))[[1L]])
  expect_equal(nrow(seg_com), 2L)

  empty_spec <- ggbrain(images = img) +
    define(none := cluster_voxels(a, min_clust_size = 50, nn = 1)) +
    slices("k = 2") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_crosshairs(stat = "none", n = 1, gap = 0)
  expect_equal(nrow(crosshair_segment_data(render(empty_spec)[[1L]])), 0L)

  # Input validation
  expect_error(annotate_crosshairs(stat = "clusters", n = 0), "positive integer or Inf")
  expect_error(annotate_crosshairs(stat = "clusters", n = -2), "positive integer or Inf")
  expect_error(annotate_crosshairs(stat = "clusters", n = 1.5), "positive integer or Inf")
  expect_error(annotate_crosshairs(stat = "clusters", n = "1"), "positive integer or Inf")
  expect_error(annotate_crosshairs(stat = "clusters", n = NA), "positive integer or Inf")
  expect_error(annotate_crosshairs(c(x = 1, y = 1, z = 1), n = 1), "Supply a named 'stat'")
  expect_error(annotate_crosshairs(n = 1), "Supply a named 'stat'")
  expect_no_error(annotate_crosshairs(c(x = 1, y = 1, z = 1), n = Inf))
})
