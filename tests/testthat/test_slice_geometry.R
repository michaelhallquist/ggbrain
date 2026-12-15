test_that("slice lookup keeps the first input for each plane and voxel regardless of names", {
  image <- ggbrain_images$new(list(map = RNifti::asNifti(array(1, c(4, 5, 6)))))
  coords <- c(left = " i = 2", middle = "k=50%", left = "i=2", last = "j=2")
  expected <- image$lookup_slices(unname(coords))
  expect_identical(expected$coord_input, unname(coords[c(1, 2, 4)]))
  expect_identical(expected$slice_index, 1:3)
  expect_no_warning(actual <- image$lookup_slices(coords))
  expect_identical(actual, expected)
  names(coords) <- c("4", "3", "2", "1")
  expect_identical(image$lookup_slices(coords), expected)

  # Expansion of the slice specification must also ignore names used by c().
  names(coords) <- c("recursive", "use.names", "third", "last")
  p <- ggbrain(images = image) + slices(coords) + geom_brain("map")
  p$render()
  expect_identical(p$ggb_plot$slices$coord_input, expected$coord_input)
})

test_that("integerish slice selectors retrieve the same pixels and ranges as exact indices", {
  vol <- array(rep(1:4, each = 12), c(3, 4, 4))
  image <- ggbrain_images$new(list(map = RNifti::asNifti(vol)))
  third <- 0.3 / 0.1
  coords <- c("k=2.9999999999999996", "k=3")
  sl <- image$get_slices(coords, make_square = FALSE)
  expect_identical(sl$coord_input, coords[1])
  expect_equal(sl$slice_matrix[[1]]$map, matrix(3, 3, 4))
  expect_equal(image$get_slices_inplane("map", third, "axial"),
               image$get_slices_inplane("map", 3, "axial"))
  expect_error(image$lookup_slices("k=2.5"))

  p <- ggbrain(images = image, slices = paste0("k=", 1:4)) + geom_brain("map")
  expect_identical(p$get_slice_data("map", third), p$get_slice_data("map", 3))
  slices <- p$ggb_plot$slices
  expect_identical(slices$get_ranges(third), slices$get_ranges(3))
  expect_identical(slices$get_column_range("map", slice_indices = third),
                   slices$get_column_range("map", slice_indices = 3))
})

test_that("orientation labels follow increasing voxel indices on reversed axes", {
  volume <- RNifti::asNifti(array(1, c(4, 5, 6)))
  RNifti::sform(volume) <- structure(diag(c(-1, -1, -1, 1)), code = 2L)
  p <- ggbrain(images = ggbrain_images$new(list(underlay = volume))) +
    slices(c(" k=3", "j=3")) + geom_brain("underlay") + annotate_orientation()
  figure <- render(p)

  labels <- lapply(1:2, function(i) {
    data <- ggplot2::ggplot_build(figure[[i]])$data
    do.call(rbind, Filter(function(layer) "label" %in% names(layer), data))
  })
  expect_identical(labels[[1]]$label, c("R", "L", "A", "P"))
  expect_identical(labels[[2]]$label, c("R", "L", "S", "I"))
  expect_lt(labels[[1]]$x[1], labels[[1]]$x[2])
  expect_lt(labels[[1]]$y[3], labels[[1]]$y[4])
})

test_that("trimming sparse slices preserves voxel distances and empty slices", {
  values <- array(0, c(8, 7, 4))
  values[2, 2, 2] <- 4
  values[7, 6, 2] <- 9
  image <- ggbrain_images$new(list(map = RNifti::asNifti(values)))
  sl <- image$get_slices(c("k=2", "i=7", "k=3"), make_square = FALSE)

  axial <- sl$slice_matrix[[1]]$map
  expect_identical(dim(axial), c(6L, 5L))
  expect_equal(axial[cbind(c(1, 6), c(1, 5))], c(4, 9))
  expect_equal(sum(is.na(axial)), 28)
  expect_identical(sl$slice_grid[[1]]$dim1_vox, 2:7)
  expect_equal(sl$slice_matrix[[2]]$map, matrix(9))
  expect_identical(dim(sl$slice_matrix[[3]]$map), c(8L, 7L))
  expect_true(all(is.na(sl$slice_matrix[[3]]$map)))
  tiny <- image$get_slices("i=7", target_resolution = 10)
  expect_equal(tiny$slice_matrix[[1]]$map, matrix(9))
})

test_that("resampling uses in-plane spacing and retains fractional world coordinates", {
  values <- array(rep(1:7, 30), c(7, 6, 5))
  volume <- RNifti::asNifti(values)
  RNifti::pixdim(volume) <- c(1, 2, 3)
  image <- ggbrain_images$new(list(map = volume))
  sl <- image$get_slices(c("i=2", "j=2", "k=2"), make_square = FALSE,
                         target_resolution = 1, resample_interpolation = 3L)
  expect_identical(lapply(sl$slice_matrix, function(slice) dim(slice$map)),
                   list(c(12L, 15L), c(7L, 15L), c(7L, 12L)))
  axial <- sl$slice_grid[[3L]]
  expect_equal(axial$dim2_world, seq(0, 10, length.out = 12))
  expect_equal(sl$slice_matrix[[3L]]$map[, 6], 1:7)

  p <- ggbrain(images = image, slices = "k=2") + geom_brain("map")
  expect_identical(dim(p$get_slice_data("map", as_matrix = TRUE)[[1]]), c(7L, 6L))
  resized <- p + target_resolution(1)
  expect_identical(dim(resized$get_slice_data("map", as_matrix = TRUE)[[1]]), c(7L, 12L))
  expect_identical(dim(p$get_slice_data("map", as_matrix = TRUE)[[1]]), c(7L, 6L))
})

test_that("reduced continuous grids locate crosshairs at the centers of averaged bins", {
  ramp <- RNifti::asNifti(array(rep(1:8, 16), c(8, 8, 2)))
  p <- ggbrain() + images(list(a = ramp)) + slices("k=1") + geom_brain("a") +
    target_resolution(2) + annotate_crosshairs(c(x = 2, y = 4, z = 0), gap = 0)
  fig <- render(p)
  sl <- p$ggb_plot$slices
  expect_equal(sl$slice_grid[[1]]$dim1_vox, c(1.5, 3.5, 5.5, 7.5))
  expect_equal(sl$slice_grid[[1]]$dim1_vox, sl$slice_matrix[[1]]$a[, 1])
  lines <- Filter(function(d) "xend" %in% names(d), ggplot2::ggplot_build(fig[[1]])$data)
  expect_equal(lines[[1]]$x, 1.75)
  expect_equal(lines[[2]]$y, 2.75)
})

test_that("permuted axes are identified before reporting anatomical coordinates", {
  volume <- RNifti::asNifti(array(1, c(4, 5, 6)))
  affine <- diag(4)[c(2, 1, 3, 4), ]
  RNifti::sform(volume) <- structure(affine, code = 2L)
  image <- ggbrain_images$new(list(map = volume))
  expect_warning(sl <- image$get_slices("i=2"), "permuted or oblique")
  expect_identical(sl$slice_number, 2)
})

test_that("target_resolution supports preclinical sub-0.1mm and coarse >10mm voxel sizes", {
  # Preclinical / rodent resolution: 0.1 mm isotropic upsampled to 0.05 mm (2x)
  rodent <- RNifti::asNifti(array(seq_len(64), c(4, 4, 4)))
  RNifti::pixdim(rodent) <- c(0.1, 0.1, 0.1)
  rodent_img <- ggbrain_images$new(list(map = rodent))

  sl_rodent <- rodent_img$get_slices("k = 2", make_square = FALSE, target_resolution = 0.05)
  expect_identical(dim(sl_rodent$slice_matrix[[1L]]$map), c(8L, 8L))

  p_rodent <- ggbrain(images = rodent_img, slices = "k = 2") +
    target_resolution(0.05, interpolation = "nearest") +
    geom_brain("map", show_legend = FALSE)
  expect_no_error(render(p_rodent))
  expect_identical(dim(p_rodent$get_slice_data("map", as_matrix = TRUE)[[1L]]), c(8L, 8L))

  # Coarse > 10 mm grid: 4 mm isotropic downsampled to 16 mm
  coarse <- RNifti::asNifti(array(seq_len(128), c(8, 8, 2)))
  RNifti::pixdim(coarse) <- c(4, 4, 4)
  coarse_img <- ggbrain_images$new(list(map = coarse))
  p_coarse <- ggbrain(images = coarse_img, slices = "k = 1") +
    target_resolution(16, interpolation = "linear") +
    geom_brain("map", show_legend = FALSE)
  expect_no_error(render(p_coarse))
  expect_identical(dim(p_coarse$get_slice_data("map", as_matrix = TRUE)[[1L]]), c(2L, 2L))

  # Non-positive, non-finite, or missing voxel sizes are rejected
  expect_error(target_resolution(0), "not >= 0.0001")
  expect_error(target_resolution(-0.5), "not >= 0.0001")
  expect_error(target_resolution(Inf), "finite")
  expect_error(target_resolution(NA_real_), "May not be NA")
})

test_that("native and resampled panels preserve physical in-plane proportions", {
  v <- RNifti::asNifti(array(1, c(5, 5, 5)))
  RNifti::pixdim(v) <- c(1, 3, 2)
  for (slice in c("i=3", "j=3", "k=3")) {
    spec <- ggbrain() + images(list(a = v)) + slices(slice) + geom_brain("a")
    expected <- switch(slice, "i=3" = 2/3, "j=3" = 2, "k=3" = 3)
    for (p in list(spec, spec + target_resolution(1), spec + target_resolution(2))) {
      b <- ggplot2::ggplot_build(render(p)[[1]])
      expect_equal(b$layout$coord$aspect(b$layout$panel_params[[1]]), expected)
    }
  }
})

test_that("target resolution gives the same grid in equivalent spatial units", {
  a <- array(seq_len(75), c(5, 5, 3))
  image <- function(unit, spacing) {
    v <- RNifti::asNifti(a)
    RNifti::pixdim(v) <- rep(spacing, 3)
    RNifti::pixunits(v) <- unit
    RNifti::sform(v) <- structure(diag(c(rep(spacing, 3), 1)), code = 4L)
    v
  }
  mm <- image("mm", 2)
  metres <- image("m", .002)
  render_slice <- function(v, resolution) {
    p <- ggbrain() + images(list(a = v)) + slices("k=2") + geom_brain("a") +
      target_resolution(resolution, interpolation = "nearest")
    p$get_slice_data("a", as_matrix = TRUE)[[1L]]
  }
  expect_identical(dim(render_slice(metres, 1)), c(10L, 10L))
  expect_equal(render_slice(metres, 1), render_slice(mm, 1))
  # R rounds 2.5 pixels to two in both unit encodings.
  expect_identical(dim(render_slice(metres, 4)), c(2L, 2L))
  expect_equal(render_slice(image("um", 2000), 1000), render_slice(mm, 1000))

  # Both validation and world-coordinate slice selection use the same units.
  mixed <- ggbrain_images$new(list(mm = mm)) + ggbrain_images$new(list(m = metres))
  slice <- mixed$get_slices("z=2", target_resolution = 1)
  expect_equal(slice$slice_number, 2L)
  expect_equal(slice$slice_matrix[[1L]]$mm, slice$slice_matrix[[1L]]$m)
  slice_m <- ggbrain_images$new(list(m = metres))$get_slices("z=2", target_resolution = 1)
  expect_equal(slice_m$slice_grid[[1L]]$slice_coord_world, 2, tolerance = 1e-6)
})

test_that("target_resolution normalizes boundaries on thresholded continuous maps without zero-cliff bleed", {
  # Separated positive and negative thresholded clusters surrounded by zero background
  arr <- array(0, c(12, 12, 3))
  arr[2:5, 2:5, 2] <- 6
  arr[3:4, 3:4, 2] <- 10
  arr[8:11, 8:11, 2] <- -6
  arr[9:10, 9:10, 2] <- -9

  vol <- RNifti::asNifti(arr)
  RNifti::pixdim(vol) <- c(2, 2, 2)
  RNifti::sform(vol) <- structure(diag(c(2, 2, 2, 1)), code = 4L)

  base <- ggbrain() + images(list(stat = vol)) + slices("k = 2") + geom_brain("stat")
  for (interp in c("linear", "cubic", "lanczos")) {
    resized <- (base + target_resolution(0.5, interpolation = interp))$get_slice_data("stat", as_matrix = TRUE)[[1L]]
    vals <- resized[is.finite(resized) & abs(resized) > 1e-6]
    pos_vals <- vals[vals > 0]
    neg_vals <- vals[vals < 0]
    expect_true(length(pos_vals) > 0 && length(neg_vals) > 0, info = interp)
    # Boundary normalization must not pull thresholded clusters below their native floor (|z| >= 6)
    expect_gte(min(pos_vals), 6 - 1e-6, label = paste(interp, "min positive"))
    expect_lte(max(neg_vals), -6 + 1e-6, label = paste(interp, "max negative"))
  }

  # Constant plateau surrounded by zero background stays exact (no ringing or edge darkening)
  flat <- array(0, c(10, 10, 3))
  flat[3:7, 3:7, 2] <- 7.5
  flat_vol <- RNifti::asNifti(flat)
  RNifti::pixdim(flat_vol) <- c(2, 2, 2)
  RNifti::sform(flat_vol) <- structure(diag(c(2, 2, 2, 1)), code = 4L)
  flat_base <- ggbrain() + images(list(stat = flat_vol)) + slices("k = 2") + geom_brain("stat")
  for (interp in c("linear", "cubic", "lanczos")) {
    resized <- (flat_base + target_resolution(0.5, interpolation = interp))$get_slice_data("stat", as_matrix = TRUE)[[1L]]
    nz <- resized[is.finite(resized) & abs(resized) > 1e-6]
    expect_equal(nz, rep(7.5, length(nz)), tolerance = 1e-6, info = interp)
  }

  # All-zero slice stays empty (0/NA) without NaN/Inf
  empty_vol <- RNifti::asNifti(array(0, c(6, 6, 3)))
  RNifti::pixdim(empty_vol) <- c(2, 2, 2)
  RNifti::sform(empty_vol) <- structure(diag(c(2, 2, 2, 1)), code = 4L)
  empty_slc <- ggbrain_images$new(list(stat = empty_vol))$get_slices("k = 2", target_resolution = 0.5)
  empty_mat <- empty_slc$slice_matrix[[1L]]$stat
  expect_false(any(is.nan(empty_mat) | is.infinite(empty_mat)))
  expect_true(all(is.na(empty_mat) | empty_mat == 0))
})
