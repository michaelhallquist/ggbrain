test_that("ggbrain panels default to clip = 'off' without altering aspect ratios or layout", {
  underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  spec_off <- ggbrain(bg_color = "white") +
    images(c(underlay = underlay, overlay = overlay)) +
    slices(c("x = 20", "y = -10", "z = 15")) +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain("overlay[abs(overlay) > 3]") +
    annotate_orientation(offset = "6%", size = 4) +
    annotate_slice(1, x = "q-10", y = "q110", label = "OOB label")

  spec_on <- ggbrain(bg_color = "white") +
    images(c(underlay = underlay, overlay = overlay)) +
    slices(c("x = 20", "y = -10", "z = 15"), clip = "on") +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain("overlay[abs(overlay) > 3]") +
    annotate_orientation(offset = "6%", size = 4) +
    annotate_slice(1, x = "q-10", y = "q110", label = "OOB label")

  pw_off <- render(spec_off)
  pw_on <- render(spec_on)

  expect_true(all(vapply(seq_along(pw_off), function(i) identical(pw_off[[i]]$coordinates$clip, "off"), logical(1))))
  expect_true(all(vapply(seq_along(pw_on), function(i) identical(pw_on[[i]]$coordinates$clip, "on"), logical(1))))

  # Coordinate ranges and aspect ratios must remain identical across panels
  for (i in seq_along(pw_off)) {
    b_off <- ggplot2::ggplot_build(pw_off[[i]])$layout$panel_params[[1L]]
    b_on <- ggplot2::ggplot_build(pw_on[[i]])$layout$panel_params[[1L]]
    expect_equal(b_off$x.range, b_on$x.range)
    expect_equal(b_off$y.range, b_on$y.range)
    expect_equal(diff(b_off$y.range) / diff(b_off$x.range), diff(b_on$y.range) / diff(b_on$x.range))
  }

  # Patchwork gtable layout widths, heights, and respect must be identical
  gt_off <- patchwork::patchworkGrob(pw_off)
  gt_on <- patchwork::patchworkGrob(pw_on)
  expect_identical(as.character(gt_off$widths), as.character(gt_on$widths))
  expect_identical(as.character(gt_off$heights), as.character(gt_on$heights))
  expect_identical(gt_off$respect, gt_on$respect)
})

test_that("slices(clip = ...) works per-slice, with cluster_slices(), and validates values", {
  arr <- array(0, dim = c(6, 6, 6))
  arr[2:4, 2:4, 5:6] <- 4
  img <- ggbrain_images$new(list(underlay = RNifti::asNifti(arr * 0 + 1), stat = RNifti::asNifti(arr)))

  g <- ggbrain(images = img) +
    slices("k = 2") +
    slices("k = 3", clip = "on") +
    define(clusters := cluster_voxels(stat)) +
    slices(cluster_slices("clusters", n = 1, plane = "axial"), clip = "on") +
    geom_brain("underlay", show_legend = FALSE)

  pw <- render(g)
  expect_equal(length(pw), 3L)
  expect_identical(pw[[1L]]$coordinates$clip, "off")
  expect_identical(pw[[2L]]$coordinates$clip, "on")
  expect_identical(pw[[3L]]$coordinates$clip, "on")

  expect_error(slices("k = 1", clip = "invalid"), "Must be element of set")
})
