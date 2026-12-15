slice_annotation_labels <- function(panel_gg) {
  built <- ggplot2::ggplot_build(panel_gg)
  texts <- Filter(function(df) "label" %in% names(df) && nrow(df) > 0L, built$data)
  if (!length(texts)) return(character(0))
  unlist(lapply(texts, `[[`, "label"), use.names = FALSE)
}

slice_annotation_geoms <- function(panel_gg) {
  vapply(panel_gg$layers, function(l) class(l$geom)[1L], character(1L))
}

test_that("annotate_slice() targets slices by plane across mixed-plane plots", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(c(underlay = underlay)) +
    slices(c("x = -20", "y = 0", "z = 20", "x = 20")) +
    geom_brain("underlay", show_legend = FALSE)

  pw <- render(
    base +
      annotate_slice(plane = "sagittal", x = "left", y = "top", label = "SAG", hjust = 0, vjust = 1) +
      annotate_slice(plane = "Z", x = "right", y = "bottom", label = "AX", hjust = 1, vjust = 0)
  )

  expect_identical(slice_annotation_labels(pw[[1L]]), "SAG")
  expect_identical(slice_annotation_labels(pw[[2L]]), character(0))
  expect_identical(slice_annotation_labels(pw[[3L]]), "AX")
  expect_identical(slice_annotation_labels(pw[[4L]]), "SAG")

  # Multiple planes in one call (case-insensitive, axis letter + plane name)
  pw_multi <- render(base + annotate_slice(plane = c("X", "coronal"), x = "middle", y = "middle", label = "M"))
  expect_identical(slice_annotation_labels(pw_multi[[1L]]), "M")
  expect_identical(slice_annotation_labels(pw_multi[[2L]]), "M")
  expect_identical(slice_annotation_labels(pw_multi[[3L]]), character(0))
  expect_identical(slice_annotation_labels(pw_multi[[4L]]), "M")

  # Non-matching plane renders cleanly with zero annotations
  pw_none <- render(
    ggbrain(bg_color = "white") +
      images(c(underlay = underlay)) +
      slices("z = 0") +
      geom_brain("underlay", show_legend = FALSE) +
      annotate_slice(plane = "coronal", x = "middle", y = "middle", label = "COR")
  )
  expect_identical(slice_annotation_labels(pw_none[[1L]]), character(0))
})

test_that("annotate_slice() targets slices by coord regardless of slice ordering or prepending", {
  t1_pe <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  callouts <-
    annotate_slice(
      coord = "x = -35.1", geom = "rect",
      xmin = "q10", xmax = "q40", ymin = "q5", ymax = "q30",
      color = "#334155", fill = "transparent"
    ) +
    annotate_slice(
      coord = "x=-35.10", geom = "text",
      x = "q50", y = "q10", label = "Sagittal callout"
    ) +
    annotate_slice(
      coord = "Z = 48.5", geom = "segment",
      x = "q20", xend = "q45", y = "q90", yend = "q75",
      color = "#005E70"
    ) +
    annotate_slice(
      coord = "z = 48.5", geom = "text",
      x = "q20", y = "q92", label = "Axial callout"
    )

  # Original order: sagittal then axial
  p1 <- ggbrain(bg_color = "white") +
    images(c(underlay = t1_pe)) +
    slices(c("x = -35.1", "z = 48.5")) +
    geom_brain("underlay", show_legend = FALSE) +
    callouts
  pw1 <- render(p1)
  expect_identical(slice_annotation_labels(pw1[[1L]]), "Sagittal callout")
  expect_true("GeomRect" %in% slice_annotation_geoms(pw1[[1L]]))
  expect_false("GeomSegment" %in% slice_annotation_geoms(pw1[[1L]]))
  expect_identical(slice_annotation_labels(pw1[[2L]]), "Axial callout")
  expect_true("GeomSegment" %in% slice_annotation_geoms(pw1[[2L]]))
  expect_false("GeomRect" %in% slice_annotation_geoms(pw1[[2L]]))

  # Reordered + prepended coronal slice: callouts follow their coordinates
  p2 <- ggbrain(bg_color = "white") +
    images(c(underlay = t1_pe)) +
    slices(c("y = 0", "z = 48.5", "x = -35.1")) +
    geom_brain("underlay", show_legend = FALSE) +
    callouts
  pw2 <- render(p2)
  expect_identical(slice_annotation_labels(pw2[[1L]]), character(0))
  expect_identical(slice_annotation_labels(pw2[[2L]]), "Axial callout")
  expect_true("GeomSegment" %in% slice_annotation_geoms(pw2[[2L]]))
  expect_identical(slice_annotation_labels(pw2[[3L]]), "Sagittal callout")
  expect_true("GeomRect" %in% slice_annotation_geoms(pw2[[3L]]))
})

test_that("annotate_slice(coord = ...) matches snapped world coords, voxel indices, percentages, and cluster slices", {
  t1_pe <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  base <- ggbrain(bg_color = "white") +
    images(c(underlay = t1_pe)) +
    geom_brain("underlay", show_legend = FALSE)

  # Requesting "x = -35" snaps to displayed coord_label "x = -35.1" on the 2.3 mm PE grid;
  # both the input string ("x = -35") and resolved label ("x = -35.1") match.
  p_snap <- base +
    slices(c("x = -35", "z = 48.5")) +
    annotate_slice(coord = "x = -35", x = "left", y = "top", label = "by_input") +
    annotate_slice(coord = "x = -35.1", x = "right", y = "top", label = "by_label")
  pw_snap <- render(p_snap)
  expect_setequal(slice_annotation_labels(pw_snap[[1L]]), c("by_input", "by_label"))
  expect_identical(slice_annotation_labels(pw_snap[[2L]]), character(0))

  # Cross-matching voxel and world coordinates
  slc_num <- p_snap$ggb_plot$slices$slice_number[2L]
  lbl_z <- p_snap$ggb_plot$slices$coord_label[2L]
  pw_vox <- render(
    base +
      slices(c("x = -35.1", paste("k =", slc_num))) +
      annotate_slice(coord = paste0("k=", slc_num), x = "left", y = "bottom", label = "by_voxel") +
      annotate_slice(coord = lbl_z, x = "right", y = "bottom", label = "by_world")
  )
  expect_identical(slice_annotation_labels(pw_vox[[1L]]), character(0))
  expect_setequal(slice_annotation_labels(pw_vox[[2L]]), c("by_voxel", "by_world"))

  # Percentage coordinates and multi-coord vectors
  pw_pct <- render(
    base +
      slices(c("x = 25%", "z = 50%")) +
      annotate_slice(coord = "x=25.0%", x = "left", y = "top", label = "pct_hit") +
      annotate_slice(coord = c("x = 25%", "z = 50%"), x = "right", y = "bottom", label = "both_hit")
  )
  expect_setequal(slice_annotation_labels(pw_pct[[1L]]), c("pct_hit", "both_hit"))
  expect_identical(slice_annotation_labels(pw_pct[[2L]]), "both_hit")

  # Non-matching coord omits cleanly
  pw_miss <- render(
    base +
      slices("z = 48.5") +
      annotate_slice(coord = "x = -35.1", x = "middle", y = "middle", label = "miss")
  )
  expect_identical(slice_annotation_labels(pw_miss[[1L]]), character(0))

  # Cluster slices work with plane and voxel coord targeting
  a <- array(0, c(5, 5, 4))
  a[2:3, 2:3, 2] <- 5
  img_c <- ggbrain_images$new(list(stat = RNifti::asNifti(a)))
  pw_cl <- render(
    ggbrain(images = img_c) +
      define(cl := cluster_voxels(stat, nn = 1)) +
      slices(cluster_slices("cl", n = 1, plane = "axial")) +
      slices("i = 2") +
      geom_brain("stat") +
      annotate_slice(coord = "k = 2", x = "middle", y = "middle", label = "cluster_hit") +
      annotate_slice(plane = "sagittal", x = "middle", y = "middle", label = "sag_hit")
  )
  expect_identical(slice_annotation_labels(pw_cl[[1L]]), "cluster_hit")
  expect_identical(slice_annotation_labels(pw_cl[[2L]]), "sag_hit")
})

test_that("annotate_slice() supports multi-index, all-slice default, selector intersection, and vectorized annotations", {
  img <- RNifti::asNifti(array(seq_len(27), c(3, 3, 3)))
  base <- ggbrain(images = list(stat = img)) +
    slices(c("i = 1", "k = 1", "i = 2", "k = 2")) +
    geom_brain("stat", show_legend = FALSE)

  # Omitting all selectors targets every slice
  pw_all <- render(base + annotate_slice(x = "middle", y = "middle", label = "ALL"))
  for (i in 1:4) expect_identical(slice_annotation_labels(pw_all[[i]]), "ALL")

  # Multi-index with duplicate + float tolerance (0.3 / 0.1)
  third <- 0.3 / 0.1
  pw_idx <- render(base + annotate_slice(slice_index = c(1, third, 3), x = "middle", y = "middle", label = "IDX"))
  expect_identical(slice_annotation_labels(pw_idx[[1L]]), "IDX")
  expect_identical(slice_annotation_labels(pw_idx[[2L]]), character(0))
  expect_identical(slice_annotation_labels(pw_idx[[3L]]), "IDX")
  expect_identical(slice_annotation_labels(pw_idx[[4L]]), character(0))

  # Combining plane + slice_index intersects both filters
  pw_int <- render(
    base + annotate_slice(plane = "sagittal", slice_index = c(1, 2), x = "middle", y = "middle", label = "INT")
  )
  expect_identical(slice_annotation_labels(pw_int[[1L]]), "INT")
  expect_identical(slice_annotation_labels(pw_int[[2L]]), character(0))
  expect_identical(slice_annotation_labels(pw_int[[3L]]), character(0))
  expect_identical(slice_annotation_labels(pw_int[[4L]]), character(0))

  # Combining coord + plane intersects both filters
  pw_cp <- render(
    base + annotate_slice(coord = c("i = 1", "k = 2"), plane = "axial", x = "middle", y = "middle", label = "CP")
  )
  expect_identical(slice_annotation_labels(pw_cp[[1L]]), character(0))
  expect_identical(slice_annotation_labels(pw_cp[[2L]]), character(0))
  expect_identical(slice_annotation_labels(pw_cp[[3L]]), character(0))
  expect_identical(slice_annotation_labels(pw_cp[[4L]]), "CP")

  # Vectorized annotations (multiple rows per targeted slice) work with multi-target selectors
  pw_vec <- render(
    base + annotate_slice(
      plane = "axial",
      x = c("left", "right"), y = c("top", "bottom"),
      label = c("TL", "BR")
    )
  )
  expect_identical(slice_annotation_labels(pw_vec[[1L]]), character(0))
  expect_setequal(slice_annotation_labels(pw_vec[[2L]]), c("TL", "BR"))
  expect_identical(slice_annotation_labels(pw_vec[[3L]]), character(0))
  expect_setequal(slice_annotation_labels(pw_vec[[4L]]), c("TL", "BR"))

  # Multi-hop reusable fragment preserves targeting
  frag <- slices(c("i = 1", "k = 2")) +
    annotate_slice(coord = "k = 2", x = "middle", y = "middle", label = "FRAG")
  pw_frag <- render(ggbrain(images = list(stat = img)) + frag + geom_brain("stat", show_legend = FALSE))
  expect_identical(slice_annotation_labels(pw_frag[[1L]]), character(0))
  expect_identical(slice_annotation_labels(pw_frag[[2L]]), "FRAG")
})

test_that("annotate_slice() validates targeting inputs eagerly and at render time", {
  # Helpful error if character coordinate is passed positionally to slice_index
  expect_error(
    annotate_slice("x = -35.1", x = "middle", y = "middle", label = "hi"),
    "coord"
  )
  expect_error(annotate_slice(slice_index = 0, x = 1, y = 1, label = "a"))
  expect_error(annotate_slice(slice_index = -2, x = 1, y = 1, label = "a"))
  expect_error(annotate_slice(slice_index = 1.5, x = 1, y = 1, label = "a"))
  expect_error(annotate_slice(slice_index = NA, x = 1, y = 1, label = "a"))

  # Plane validation
  expect_error(annotate_slice(plane = "oblique", x = 1, y = 1, label = "a"), "Invalid plane")
  expect_error(annotate_slice(plane = character(0), x = 1, y = 1, label = "a"))

  # Coord validation
  expect_error(annotate_slice(coord = "bogus", x = 1, y = 1, label = "a"), "Invalid slice coordinate")
  expect_error(annotate_slice(coord = "w = 10", x = 1, y = 1, label = "a"), "Invalid slice coordinate")
  expect_error(annotate_slice(coord = "x = abc", x = 1, y = 1, label = "a"), "Invalid numeric")
  expect_error(annotate_slice(coord = "x = 150%", x = 1, y = 1, label = "a"), "Invalid percentage")
  expect_error(annotate_slice(coord = "k = 0", x = 1, y = 1, label = "a"), "positive integer")
  expect_error(annotate_slice(coord = "k = 1.5", x = 1, y = 1, label = "a"), "positive integer")
  expect_error(annotate_slice(coord = character(0), x = 1, y = 1, label = "a"))
  expect_error(annotate_slice(coord = NA_character_, x = 1, y = 1, label = "a"))

  # Out-of-range slice_index errors at render time
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  p <- ggbrain(images = list(stat = img)) +
    slices("k = 1") +
    geom_brain("stat") +
    annotate_slice(slice_index = 3, x = "middle", y = "middle", label = "OOB")
  expect_error(render(p))
})

test_that("coordinate annotations match every input for a deduplicated voxel", {
  img <- RNifti::asNifti(array(seq_len(125), c(5, 5, 5)))
  base <- ggbrain(images = list(stat = img)) + geom_brain("stat")
  for (target in c("z=50%", "z=2.1")) {
    for (coords in list(c(target, "k=3"), c("k=3", target))) {
      p <- base + slices(c("i=3", coords)) +
        annotate_slice(coord = target, x = "middle", y = "middle", label = "here")
      r <- render(p)
      expect_length(r, 2L)
      expect_identical(slice_annotation_labels(r[[1L]]), character())
      expect_identical(slice_annotation_labels(r[[2L]]), "here")
    }
  }
})

test_that("an empty vectorized annotation is a no-op alongside other annotations", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  p <- ggbrain(images = list(stat = img)) + slices("k=1") + geom_brain("stat") +
    annotate_slice(1, x = numeric(), y = numeric(), label = character())
  expect_identical(slice_annotation_labels(render(p)[[1L]]), character())
  p <- p + annotate_slice(1, x = 1, y = 1, label = "kept")
  expect_identical(slice_annotation_labels(render(p)[[1L]]), "kept")
})
