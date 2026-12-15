orientation_text_data <- function(panel_gg) {
  built <- ggplot2::ggplot_build(panel_gg)
  texts <- Filter(function(df) "label" %in% names(df) && nrow(df) > 0L, built$data)
  if (!length(texts)) return(data.frame(label = character(0), colour = character(0)))
  dplyr::bind_rows(texts)
}

test_that("annotate_orientation() supports horizontal and vertical edge keywords across planes", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices(c("x = 0", "y = 0", "z = 0")) +
    geom_brain("underlay", show_legend = FALSE)

  # Horizontal edges: P/A on sagittal, L/R on coronal and axial
  pw_h <- render(base + annotate_orientation(show = "horizontal"))
  expect_setequal(orientation_text_data(pw_h[[1L]])$label, c("P", "A"))
  expect_setequal(orientation_text_data(pw_h[[2L]])$label, c("L", "R"))
  expect_setequal(orientation_text_data(pw_h[[3L]])$label, c("L", "R"))

  # Vertical edges: I/S on sagittal and coronal, P/A on axial
  pw_v <- render(base + annotate_orientation(show = "VERTICAL"))
  expect_setequal(orientation_text_data(pw_v[[1L]])$label, c("I", "S"))
  expect_setequal(orientation_text_data(pw_v[[2L]])$label, c("I", "S"))
  expect_setequal(orientation_text_data(pw_v[[3L]])$label, c("P", "A"))

  # Combining edge keywords with anatomical letters
  pw_combo <- render(base + annotate_orientation(show = c("horizontal", "s")))
  expect_setequal(orientation_text_data(pw_combo[[1L]])$label, c("P", "A", "S"))
  expect_setequal(orientation_text_data(pw_combo[[2L]])$label, c("L", "R", "S"))
  expect_setequal(orientation_text_data(pw_combo[[3L]])$label, c("L", "R"))

  # Both keywords together show all four edges
  pw_both <- render(base + annotate_orientation(show = c("horizontal", "vertical")))
  expect_setequal(orientation_text_data(pw_both[[1L]])$label, c("P", "A", "I", "S"))
  expect_setequal(orientation_text_data(pw_both[[3L]])$label, c("L", "R", "P", "A"))
})

test_that("annotate_orientation() filters cleanly by plane and composes multiple plane rules", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices(c("x = 0", "y = 0", "z = 0")) +
    geom_brain("underlay", show_legend = FALSE)

  # Separate calls per plane with distinct show and color
  pw <- render(
    base +
      annotate_orientation(plane = "sagittal", show = c("P", "A"), color = "firebrick") +
      annotate_orientation(plane = "z", show = c("L", "R"), color = "steelblue")
  )
  sag <- orientation_text_data(pw[[1L]])
  cor <- orientation_text_data(pw[[2L]])
  ax <- orientation_text_data(pw[[3L]])

  expect_setequal(sag$label, c("P", "A"))
  expect_true(all(sag$colour == "firebrick"))
  expect_equal(nrow(cor), 0L)
  expect_setequal(ax$label, c("L", "R"))
  expect_true(all(ax$colour == "steelblue"))

  # Multiple planes in one call (case-insensitive, mixed word and axis letters)
  pw_multi <- render(base + annotate_orientation(plane = c("X", "coronal"), show = "horizontal"))
  expect_setequal(orientation_text_data(pw_multi[[1L]])$label, c("P", "A"))
  expect_setequal(orientation_text_data(pw_multi[[2L]])$label, c("L", "R"))
  expect_equal(nrow(orientation_text_data(pw_multi[[3L]])), 0L)

  # Voxel-index slices (i/j/k) and cluster_slices() map to sagittal/coronal/axial
  pw_vox <- render(
    ggbrain(bg_color = "white") +
      images(c(underlay = underlay)) +
      slices(c("i = 45", "j = 55", "k = 45")) +
      geom_brain("underlay", show_legend = FALSE) +
      annotate_orientation(plane = "axial", show = "horizontal")
  )
  expect_equal(nrow(orientation_text_data(pw_vox[[1L]])), 0L)
  expect_equal(nrow(orientation_text_data(pw_vox[[2L]])), 0L)
  expect_setequal(orientation_text_data(pw_vox[[3L]])$label, c("L", "R"))

  # Anatomical show that has no labels on a plane renders cleanly with zero text rows
  pw_none <- render(
    ggbrain(bg_color = "white") +
      images(c(underlay = underlay)) +
      slices("x = 0") +
      geom_brain("underlay", show_legend = FALSE) +
      annotate_orientation(show = c("L", "R"))
  )
  expect_equal(nrow(orientation_text_data(pw_none[[1L]])), 0L)
})

test_that("annotate_orientation() supports slice_index targeting and validates inputs", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices(c("z = -10", "z = 10", "z = 30")) +
    geom_brain("underlay", show_legend = FALSE)

  # Label only slice 1 of a montage
  pw_first <- render(base + annotate_orientation(show = "horizontal", slice_index = 1))
  expect_setequal(orientation_text_data(pw_first[[1L]])$label, c("L", "R"))
  expect_equal(nrow(orientation_text_data(pw_first[[2L]])), 0L)
  expect_equal(nrow(orientation_text_data(pw_first[[3L]])), 0L)

  # Multiple slice indices with duplicate deduplicated cleanly
  pw_multi <- render(base + annotate_orientation(show = "horizontal", slice_index = c(1, 3, 1)))
  expect_equal(nrow(orientation_text_data(pw_multi[[1L]])), 2L)
  expect_equal(nrow(orientation_text_data(pw_multi[[2L]])), 0L)
  expect_equal(nrow(orientation_text_data(pw_multi[[3L]])), 2L)

  # Combining slice_index and plane intersects both filters
  mixed <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices(c("x = 0", "z = 0", "x = 20")) +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_orientation(show = "horizontal", plane = "sagittal", slice_index = c(1, 2))
  pw_mixed <- render(mixed)
  expect_setequal(orientation_text_data(pw_mixed[[1L]])$label, c("P", "A"))
  expect_equal(nrow(orientation_text_data(pw_mixed[[2L]])), 0L)
  expect_equal(nrow(orientation_text_data(pw_mixed[[3L]])), 0L)

  # Out-of-range slice_index errors at render time
  expect_error(render(base + annotate_orientation(slice_index = 5)))

  # Multi-hop fragment composition preserves slice_index and plane
  frag <- slices(c("x = 0", "z = 0")) +
    annotate_orientation(show = "horizontal", slice_index = 1)
  pw_frag <- render(
    ggbrain(bg_color = "white") +
      images(c(underlay = underlay)) +
      frag +
      geom_brain("underlay", show_legend = FALSE)
  )
  expect_setequal(orientation_text_data(pw_frag[[1L]])$label, c("P", "A"))
  expect_equal(nrow(orientation_text_data(pw_frag[[2L]])), 0L)

  # Eager input validation
  expect_error(annotate_orientation(show = "bogus"), "Invalid orientation labels")
  expect_error(annotate_orientation(show = 123))
  expect_error(annotate_orientation(plane = "oblique"), "Invalid plane")
  expect_error(annotate_orientation(plane = character(0)))
  expect_error(annotate_orientation(slice_index = 0))
  expect_error(annotate_orientation(slice_index = -1))
  expect_error(annotate_orientation(slice_index = 1.5))
  expect_error(annotate_orientation(slice_index = "1"))
  expect_error(annotate_orientation(slice_index = NA))
})

test_that("named slices keep orientation and panel settings on the resolved plane", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  p <- ggbrain() + images(c(underlay = underlay)) +
    slices(c("2" = "x=0"), title = "Sagittal") +
    slices(c("1" = "z=0"), title = "Axial") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_orientation(plane = "axial", show = "horizontal")

  pw <- render(p)
  expect_identical(pw[[1L]]$labels$title, "Sagittal")
  expect_identical(pw[[2L]]$labels$title, "Axial")
  expect_equal(nrow(orientation_text_data(pw[[1L]])), 0L)
  expect_setequal(orientation_text_data(pw[[2L]])$label, c("L", "R"))
})

test_that("orientation rounds calculated indices before removing duplicates", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  p <- ggbrain() + images(c(underlay = underlay)) +
    slices(montage("axial", 3)) +
    geom_brain("underlay", show_legend = FALSE)

  # The first value is just below 3 in floating-point arithmetic.
  third <- 0.3 / 0.1
  pw <- render(p + annotate_orientation(show = "horizontal", slice_index = c(third, 3)) +
    annotate_coordinates(slice_index = third, placement = "caption"))
  expect_equal(nrow(orientation_text_data(pw[[2L]])), 0L)
  expect_equal(nrow(orientation_text_data(pw[[3L]])), 2L)
  expect_match(pw[[3L]]$labels$caption, "^z = ")
})

test_that("annotate_orientation() anchors to outer pixel boundaries and defaults to 3% outward padding", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices("z = 0") +
    geom_brain("underlay", show_legend = FALSE)

  # Default offset = "3%" places all four markers strictly outside the outer pixel edges
  p_def <- base + annotate_orientation()
  pw_def <- render(p_def)
  dat <- p_def$get_slice_data("underlay")[[1L]]
  x_range <- range(dat$dim1, na.rm = TRUE)
  y_range <- range(dat$dim2, na.rm = TRUE)
  x_edge <- c(x_range[1L] - 0.5, x_range[2L] + 0.5)
  y_edge <- c(y_range[1L] - 0.5, y_range[2L] + 0.5)

  txt_def <- orientation_text_data(pw_def[[1L]])
  expect_equal(txt_def$x[txt_def$label == "L"], x_edge[1L] - 0.03 * diff(x_edge), tolerance = 1e-6)
  expect_equal(txt_def$x[txt_def$label == "R"], x_edge[2L] + 0.03 * diff(x_edge), tolerance = 1e-6)
  expect_equal(txt_def$y[txt_def$label == "P"], y_edge[1L] - 0.03 * diff(y_edge), tolerance = 1e-6)
  expect_equal(txt_def$y[txt_def$label == "A"], y_edge[2L] + 0.03 * diff(y_edge), tolerance = 1e-6)

  # offset = 0 places markers flush at the outer pixel boundary, not 0.5 px inside the voxel
  pw_zero <- render(base + annotate_orientation(offset = 0))
  txt_zero <- orientation_text_data(pw_zero[[1L]])
  expect_equal(txt_zero$x[txt_zero$label == "L"], x_edge[1L], tolerance = 1e-6)
  expect_equal(txt_zero$x[txt_zero$label == "R"], x_edge[2L], tolerance = 1e-6)
  expect_equal(txt_zero$y[txt_zero$label == "P"], y_edge[1L], tolerance = 1e-6)
  expect_equal(txt_zero$y[txt_zero$label == "A"], y_edge[2L], tolerance = 1e-6)

  # Length-4 numeric offsets (including negative inward offset) shift from outer pixel boundaries
  pw_vec <- render(base + annotate_orientation(offset = c(2, -1, 3, 0)))
  txt_vec <- orientation_text_data(pw_vec[[1L]])
  expect_equal(txt_vec$x[txt_vec$label == "L"], x_edge[1L] - 2, tolerance = 1e-6)
  expect_equal(txt_vec$x[txt_vec$label == "R"], x_edge[2L] - 1, tolerance = 1e-6)
  expect_equal(txt_vec$y[txt_vec$label == "P"], y_edge[1L] - 3, tolerance = 1e-6)
  expect_equal(txt_vec$y[txt_vec$label == "A"], y_edge[2L], tolerance = 1e-6)

  # Percentage default scales proportionally with target_resolution()
  p_hi <- base + target_resolution(1) + annotate_orientation(show = "horizontal")
  pw_hi <- render(p_hi)
  dat_hi <- p_hi$get_slice_data("underlay")[[1L]]
  x_edge_hi <- c(min(dat_hi$dim1, na.rm = TRUE) - 0.5, max(dat_hi$dim1, na.rm = TRUE) + 0.5)
  txt_hi <- orientation_text_data(pw_hi[[1L]])
  expect_gt(diff(x_edge_hi), diff(x_edge))
  expect_equal(txt_hi$x[txt_hi$label == "L"], x_edge_hi[1L] - 0.03 * diff(x_edge_hi), tolerance = 1e-6)
  expect_equal(txt_hi$x[txt_hi$label == "R"], x_edge_hi[2L] + 0.03 * diff(x_edge_hi), tolerance = 1e-6)
})

test_that("selective orientation labels keep matching slices aligned", {
  img <- RNifti::asNifti(array(1, c(20, 20, 20)))
  base <- ggbrain() + images(list(underlay = img)) +
    slices(c("k=1", "k=2", "k=3", "i=1")) + geom_brain("underlay")
  ranges <- function(panel) {
    params <- ggplot2::ggplot_build(panel)$layout$panel_params[[1L]]
    c(params$x.range, params$y.range)
  }
  plain <- render(base)
  for (labels in list(
    annotate_orientation(slice_index = 1),
    annotate_orientation(show = "L", slice_index = 1, offset = "7%") +
      annotate_orientation(show = "vertical", slice_index = 2, offset = 2)
  )) {
    pw <- render(base + labels)
    expect_equal(ranges(pw[[1]]), ranges(pw[[3]]))
    expect_equal(ranges(pw[[2]]), ranges(pw[[3]]))
    expect_equal(nrow(orientation_text_data(pw[[3]])), 0L)
    expect_equal(ranges(pw[[4]]), ranges(plain[[4]]))
  }
})
