ordered_fixture <- function() {
  stat <- RNifti::asNifti(array(1:72, c(6, 6, 2)))
  atlas <- RNifti::asNifti(array(1:2, c(6, 6, 2)))
  ggbrain() +
    images(list(stat = stat, atlas = atlas),
           labels = list(atlas = data.frame(value = 1:2, region = c("A", "B")))) +
    slices(c("k=1", "k=2"))
}

# ggnewscale wraps some geoms. Inspect the underlying ggplot2 classes.
drawn_marks <- function(panel) {
  types <- vapply(panel$layers, function(x) grep("^Geom", class(x$geom), value = TRUE)[1L],
                  character(1), USE.NAMES = FALSE)
  types[types != "GeomBlank"]
}

test_that("fragments preserve interleaved geoms and targeted annotations across builds", {
  fragment <- geom_region_label("atlas", ggplot2::aes(label = region, color = region)) +
    annotate_slice(2, geom = "point", x = "middle", y = "top", color = "blue") +
    geom_brain("stat", name = "signal") +
    annotate_slice(1, geom = "rect", xmin = 1, xmax = 3, ymin = 2, ymax = 4, fill = "navy")
  base <- ordered_fixture() + geom_brain("stat", fill = "gray", name = "base")
  p <- base + fragment + ggplot2::labs(title = "Ordered") +
    geom_outline("atlas", ggplot2::aes(color = region), name = "edges") +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region))
  b <- ggbrain_build(p)
  expect_identical(b$layers$geom, c("brain", "region_label", "annotate_slice", "brain",
                                   "annotate_slice", "outline", "region_text"))
  expect_identical(b$layers$index, 1:7)
  expect_equal(ggbrain_layer_data(b, "annotate_slice", 2)$geom, "point")
  expect_equal(ggbrain_layer_data(b, "annotate_slice.1", 1)$geom, "rect")
  expect_equal(nrow(ggbrain_layer_data(b, 3, 1)), 0L)
  expect_equal(nrow(ggbrain_layer_data(b, 5, 2)), 0L)
  expect_equal(ggbrain_layer_data(b, 4, 2)$.ggbrain_fill, 37:72)
  expect_identical(b$scales$layer, rep(c("region_label", "signal", "edges", "region_text"), 2))
  expect_equal(b$scales$limits[[2]], c(1, 72))
  direct <- render(p)
  saved <- render(b)
  for (i in 1:2) {
    expected <- c("GeomRaster", "GeomLabel", if (i == 2L) "GeomPoint", "GeomRaster",
                  if (i == 1L) "GeomRect", "GeomTile", "GeomText")
    expect_identical(drawn_marks(direct[[i]]), expected)
    expect_identical(drawn_marks(saved[[i]]), expected)
    expect_equal(ggplot2::ggplot_build(direct[[i]])$data, ggplot2::ggplot_build(saved[[i]])$data)
  }
  expect_identical(ggbrain_build(base)$layers$name, "base")
  expect_identical(ggbrain_build(ordered_fixture() + fragment)$layers$geom, b$layers$geom[2:5])
})

test_that("one annotation call stays together and signed rasters keep both halves", {
  focus <- annotate_crosshairs(c(x = 1, y = 1, z = NA), gap = 0)
  signed <- geom_brain("signed", name = "activation")
  base <- ordered_fixture() + geom_brain("stat", fill = "gray")
  p <- base + focus + theme_slices(legend.position = "right") + signed +
    define(signed := stat - 30) + annotate_coordinates(placement = "caption")
  b <- ggbrain_build(p)
  expect_identical(b$layers$geom, c("brain", "annotate_crosshairs", "brain", "annotate_coordinates"))
  expect_equal(nrow(ggbrain_layer_data(b, "annotate_crosshairs", 1)), 2L)
  expect_identical(ggbrain_layer_data(b, 4, 2)$label, b$slices$coord_label[2])
  expect_identical(b$scales$side, rep(c("negative", "positive"), 2))
  arms <- rep("GeomOutlinedCrosshair", 2)
  fig <- render(b)
  expect_identical(drawn_marks(fig[[1]]), c("GeomRaster", arms, "GeomRaster", "GeomRaster"))
  expect_identical(fig[[2]]$labels$caption, b$slices$coord_label[2])
  reversed <- base + signed + focus + define(signed := stat - 30)
  expect_identical(drawn_marks(render(reversed)[[1]]), c(rep("GeomRaster", 3), arms))
})

test_that("selection and orientation padding leave stable annotation indices", {
  p <- ordered_fixture() +
    annotate_orientation(show = c("L", "R"), slice_index = 1) +
    annotate_slice(plane = "sagittal", x = 3, y = 3, label = "absent") +
    geom_brain("stat") +
    annotate_coordinates(placement = "panel", slice_index = 2) +
    geom_region_text_repel("atlas", ggplot2::aes(label = region), seed = 1)
  b <- ggbrain_build(p)
  expect_equal(ggbrain_layer_data(b, 1, 1)$label, c("L", "R"))
  expect_equal(nrow(ggbrain_layer_data(b, 1, 2)), 0L)
  expect_equal(nrow(ggbrain_layer_data(b, 2, 1)), 0L)
  expect_equal(nrow(ggbrain_layer_data(b, 4, 1)), 0L)
  expect_equal(ggbrain_layer_data(b, 4, 2)$label, b$slices$coord_label[2])
  fig <- render(b)
  expect_identical(drawn_marks(fig[[1]]), c("GeomText", "GeomText", "GeomRaster", "GeomTextRepel"))
  expect_identical(drawn_marks(fig[[2]]), c("GeomRaster", "GeomText", "GeomTextRepel"))
})

test_that("repeated fragments and panel edits preserve independent layer positions", {
  frag <- annotate_slice(geom = "point", x = 2, y = 2) + geom_brain("stat", name = "a")
  p <- ordered_fixture() + frag + frag
  b <- ggbrain_build(p)
  expect_identical(b$layers$name, c("annotate_slice", "a", "annotate_slice.1", "a.1"))
  fig <- render(p)
  expect_identical(drawn_marks(fig[[1]]), rep(c("GeomPoint", "GeomRaster"), 2))
  panel <- p$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels[[1]]
  panel$set_layer_order(c("a.1", "a"))
  layer <- panel$get_layers()[["a"]]
  panel$remove_layers("a")
  expect_identical(drawn_marks(panel$gg), c("GeomPoint", "GeomRaster", "GeomPoint"))
  panel$add_layer(layer)
  expect_identical(drawn_marks(panel$gg), rep(c("GeomPoint", "GeomRaster"), 2))
})

test_that("an empty outline still trains the full panel grid with interleaved annotations", {
  a <- array(0, c(6, 6, 2))
  a[2:4, 2:4, 2] <- 1
  base <- ordered_fixture() + images(list(mask = RNifti::asNifti(a)))
  outline <- geom_outline("mask", color = "red")
  point <- annotate_slice(geom = "point", x = 2, y = 3)
  limits <- function(p) {
    panel <- ggplot2::ggplot_build(render(p)[[1]])$layout$panel_params[[1]]
    c(panel$x.range, panel$y.range)
  }
  expect_equal(limits(base + point + outline), limits(base + outline))
  expect_equal(limits(base + outline + point), limits(base + outline))
})

test_that("a nested fragment retains crosshair settings and matching order across re-use", {
  focus <- annotate_crosshairs(c(x = 1, y = 1, z = NA), gap = 0, color = "navy")
  pair <- focus + geom_brain("stat", name = "overlay")
  group <- geom_region_label_repel("atlas", ggplot2::aes(label = region)) + pair
  b <- ggbrain_build(ordered_fixture() + group)
  expect_identical(b$layers$geom, c("region_label_repel", "annotate_crosshairs", "brain"))
  expect_equal(ggbrain_layer_data(b, 2)$color, rep("navy", 2))
  expect_identical(drawn_marks(render(b)[[1]]),
                   c("GeomLabelRepel", "GeomOutlinedCrosshair", "GeomOutlinedCrosshair", "GeomRaster"))
})

test_that("panel$add_layer isolates a mapped contour from an implicit region color scale", {
  stat <- RNifti::asNifti(array(1:72, c(6, 6, 2)))
  atlas <- RNifti::asNifti(array(1:2, c(6, 6, 2)))
  base <- ggbrain() +
    images(list(stat = stat, atlas = atlas),
           labels = list(atlas = data.frame(value = 1:2, region = c("A", "B")))) +
    slices("k=1")
  p <- base +
    geom_brain("stat", name = "Stat") +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region))
  invisible(render(p))
  panel <- p$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels[[1]]

  p_edge <- base +
    geom_outline("atlas", ggplot2::aes(color = "ROI"), method = "contour",
                 color_scale = ggplot2::scale_color_manual("Border", values = "navy"), name = "Edge")
  invisible(render(p_edge))
  edge_layer <- p_edge$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels[[1]]$get_layers()[["Edge"]]

  panel$add_layer(edge_layer)
  marks <- ggplot2::ggplot_build(panel$gg)$data
  text_cols <- unique(marks[[2]][[grep("^colour", names(marks[[2]]), value = TRUE)[1L]]])
  edge_cols <- unique(marks[[3]][[grep("^colour", names(marks[[3]]), value = TRUE)[1L]]])
  expect_false(anyNA(text_cols))
  expect_identical(edge_cols, "navy")
  expect_false(identical(text_cols, "navy"))
})

test_that("built$panels omits NULL placeholders for untargeted annotations", {
  p <- ordered_fixture() +
    geom_brain("stat", name = "Stat") +
    annotate_slice(2, geom = "point", x = 2, y = 2, color = "blue")
  b <- ggbrain_build(p)
  expect_length(b$panels[[1]]$annotations, 0L)
  expect_length(b$panels[[2]]$annotations, 1L)
  expect_equal(nrow(ggbrain_layer_data(b, "annotate_slice", 1)), 0L)
  expect_equal(nrow(ggbrain_layer_data(b, "annotate_slice", 2)), 1L)
  expect_identical(drawn_marks(render(b)[[1]]), "GeomRaster")
  expect_identical(drawn_marks(render(b)[[2]]), c("GeomRaster", "GeomPoint"))
})
