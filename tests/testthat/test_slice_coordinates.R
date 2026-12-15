coordinate_test_plot <- function() {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  ggbrain(bg_color = "white") +
    images(c(underlay = underlay)) +
    slices(c("z=20", "x=-30"), title = "Slice", xlab = "Position") +
    geom_brain("underlay", show_legend = TRUE)
}

coordinate_test_panels <- function(x) {
  x$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels
}

test_that("slice coordinate captions reserve rows outside the image panels", {
  obj <- coordinate_test_plot() +
    annotate_coordinates(placement = "caption", colour = "red", size = 4, fontface = "bold") +
    annotate_orientation(show = "L")
  patch <- obj$render(guides = "collect")
  panels <- coordinate_test_panels(obj)

  expect_equal(vapply(panels, function(p) p$gg$labels$caption, character(1)), obj$ggb_plot$slices$coord_label)
  expect_identical(panels[[1]]$gg$labels$title, "Slice")
  expect_identical(panels[[1]]$gg$labels$x, "Position")
  caption_style <- panels[[1]]$gg$theme$plot.caption
  expect_identical(caption_style$colour, "red")
  expect_equal(caption_style$size, 4 * ggplot2::.pt)
  expect_identical(caption_style$face, "bold")
  expect_true(any(vapply(ggplot2::ggplot_build(panels[[1]]$gg)$data, function(d) any(d$label == "L"), logical(1))))

  layout <- patchwork::patchworkGrob(patch)$layout
  image_rows <- layout[grepl("^panel.*-[12]$", layout$name), ]
  caption_rows <- layout[grepl("^caption-[12]$", layout$name), ]
  expect_equal(nrow(caption_rows), 2L)
  expect_equal(caption_rows$l, image_rows$l)
  expect_true(all(caption_rows$t > image_rows$b))
})

test_that("panel edge coordinate labels get room while explicit positions still work", {
  obj <- coordinate_test_plot() + annotate_coordinates() +
    annotate_coordinates(x = "left", y = "top", vjust = 0.5, slice_index = 1) +
    annotate_coordinates(x = 25, y = "q50", hjust = 0.5, slice_index = 1)
  obj$render()
  panel <- coordinate_test_panels(obj)[[1]]$gg
  built <- ggplot2::ggplot_build(panel)
  rasters <- built$data[vapply(built$data, function(d) "ymin" %in% names(d), logical(1))]
  raster <- rasters[[1]]
  labels <- built$data[vapply(built$data, function(d) "label" %in% names(d), logical(1))]
  bottom <- labels[[1]]
  top <- labels[[2]]
  explicit <- labels[[3]]
  y_limits <- built$layout$panel_params[[1]]$y.range

  expect_lt(bottom$y, min(raster$ymin))
  expect_gt(bottom$y, y_limits[1])
  expect_lt(bottom$x, max(raster$x))
  expect_equal(c(bottom$hjust, bottom$vjust), c(1, 0))
  expect_gt(top$y, max(raster$ymax))
  expect_lt(top$y, y_limits[2])
  expect_gt(top$x, min(raster$x))
  expect_equal(c(top$hjust, top$vjust), c(0, 0.5))
  expect_equal(explicit$x, 25)
  expect_equal(explicit$y, unname(stats::quantile(raster$y, 0.5)))
  expect_equal(explicit$hjust, 0.5)
})

test_that("middle stays at the grid midpoint when a sparse overlay skews the quantiles", {
  obj <- coordinate_test_plot() +
    annotate_coordinates(x = "middle", y = "middle") +
    annotate_coordinates(x = "q50", y = "q50")
  obj$render()
  panel <- coordinate_test_panels(obj)[[1]]
  grid <- panel$get_data()[[1]][c("dim1", "dim2", "value")]
  midpoint <- c(mean(range(grid$dim1)), mean(range(grid$dim2)))
  sparse <- grid[grid$dim1 > midpoint[1] & grid$dim2 > midpoint[2], ]
  panel$add_layer(ggbrain_layer_brain$new(
    name = "sparse", definition = "sparse", data = sparse,
    mapping = NULL, fill = "cyan", show_legend = FALSE
  ))

  built <- ggplot2::ggplot_build(panel$gg)
  labels <- Filter(function(d) "label" %in% names(d), built$data)
  pooled <- rbind(grid, sparse)
  medians <- c(stats::median(pooled$dim1), stats::median(pooled$dim2))
  expect_true(all(medians > midpoint))
  expect_equal(c(labels[[1]]$x, labels[[1]]$y), midpoint)
  expect_equal(c(labels[[2]]$x, labels[[2]]$y), medians)
})

test_that("q1 means the first percentile and q1.0 means the maximum", {
  path <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(path), add = TRUE)
  RNifti::writeNifti(array(1, dim = c(130, 120, 2)), path)
  obj <- ggbrain() + images(c(underlay = path)) + slices("k=1") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_coordinates(x = "q1", y = "q1.0") +
    annotate_slice(1, x = "q1.0", y = "q1", label = "custom")
  obj$render()

  built <- ggplot2::ggplot_build(coordinate_test_panels(obj)[[1]]$gg)
  raster <- built$data[[1]]
  labels <- Filter(function(d) "label" %in% names(d), built$data)
  expect_equal(labels[[1]]$x, stats::quantile(raster$x, 0.01, names = FALSE))
  expect_equal(labels[[1]]$y, max(raster$y))
  expect_equal(labels[[2]]$x, max(raster$x))
  expect_equal(labels[[2]]$y, stats::quantile(raster$y, 0.01, names = FALSE))
})

test_that("q-1 means -1% below minimum and q-1.0 means -100% below minimum", {
  path <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(path), add = TRUE)
  RNifti::writeNifti(array(1, dim = c(130, 120, 2)), path)
  obj <- ggbrain() + images(c(underlay = path)) + slices("k=1") +
    geom_brain("underlay", show_legend = FALSE) +
    annotate_slice(1, x = "q-1", y = "q-1.0", label = "neg_a") +
    annotate_slice(1, x = "q-1.0", y = "q-1", label = "neg_b")
  obj$render()

  built <- ggplot2::ggplot_build(coordinate_test_panels(obj)[[1]]$gg)
  raster <- built$data[[1]]
  labels <- Filter(function(d) "label" %in% names(d), built$data)
  x_rng <- range(raster$x)
  y_rng <- range(raster$y)
  expect_equal(labels[[1]]$x, x_rng[1] - 0.01 * diff(x_rng))
  expect_equal(labels[[1]]$y, y_rng[1] - 1.0 * diff(y_rng))
  expect_equal(labels[[2]]$x, x_rng[1] - 1.0 * diff(x_rng))
  expect_equal(labels[[2]]$y, y_rng[1] - 0.01 * diff(y_rng))
})

test_that("slice coordinate captions sit directly beneath panels above bottom legends", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # 1-row montage with collected bottom legend
  obj <- coordinate_test_plot() +
    annotate_coordinates(placement = "caption", hjust = 0.5) +
    ggplot2::theme(legend.position = "bottom") +
    patchwork::plot_layout(nrow = 1)
  gt <- plot(render(obj))
  lay <- gt$layout
  panels <- lay[grepl("^panel.*-[12]$", lay$name), ]
  captions <- lay[grepl("^caption-[12]$", lay$name), ]
  guide <- lay[lay$name == "guide-box", ]
  expect_equal(nrow(captions), 2L)
  expect_equal(nrow(guide), 1L)
  expect_true(all(captions$t > panels$b))
  expect_true(all(captions$b < guide$t))

  # Multi-row montage keeps bottom-row slice captions above the collected bottom legend
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  grid_obj <- ggbrain(images = list(stat = img), bg_color = "white") +
    slices(c("k=1", "k=2", "i=1", "i=2")) +
    geom_brain("stat") +
    annotate_coordinates(placement = "caption", hjust = 0.5) +
    ggplot2::theme(legend.position = "bottom") +
    patchwork::plot_layout(nrow = 2)
  gt_grid <- plot(render(grid_obj))
  lay_grid <- gt_grid$layout
  bot_caps <- lay_grid[lay_grid$name %in% c("caption-3", "caption-4"), ]
  bot_panels <- lay_grid[grepl("^panel.*-[34]$", lay_grid$name), ]
  guide_grid <- lay_grid[lay_grid$name == "guide-box", ]
  expect_true(all(bot_caps$t > bot_panels$b))
  expect_true(all(bot_caps$b < guide_grid$t))

  # Figure-level caption stays at the very bottom below the collected legend
  with_fig_cap <- obj + ggplot2::labs(caption = "Figure source")
  lay_fc <- plot(render(with_fig_cap))$layout
  slice_caps <- lay_fc[grepl("^caption-[12]$", lay_fc$name), ]
  fig_cap <- lay_fc[lay_fc$name == "caption", ]
  guide_fc <- lay_fc[lay_fc$name == "guide-box", ]
  expect_true(all(slice_caps$b < guide_fc$t))
  expect_gt(fig_cap$t, guide_fc$b)

  # Uncollected (guides = "keep") bottom legends also sit below slice coordinate captions
  lay_keep <- plot(render(obj, guides = "keep"))$layout
  caps_keep <- lay_keep[grepl("^caption-[12]$", lay_keep$name), ]
  guides_keep <- lay_keep[grepl("^guide-box-bottom-[12]$", lay_keep$name), ]
  expect_true(all(caps_keep$b < guides_keep$t))

  # Uncollected right legends do not disturb caption ordering
  obj_right <- coordinate_test_plot() +
    annotate_coordinates(placement = "caption", hjust = 0.5) +
    ggplot2::theme(legend.position = "right") +
    patchwork::plot_layout(nrow = 1)
  lay_right <- plot(render(obj_right, guides = "keep"))$layout
  caps_right <- lay_right[grepl("^caption-[12]$", lay_right$name), ]
  panels_right <- lay_right[grepl("^panel.*-[12]$", lay_right$name), ]
  expect_true(all(caps_right$t > panels_right$b))

  # Inside a composition without outer guide collection, montage captions stay above its bottom legend
  other <- ggbrain(images = list(stat = img), bg_color = "white") +
    slices("k=1") + geom_brain("stat")
  comp_gt <- plot(render(other / obj))
  child_idx <- which(comp_gt$layout$name == "panel-2")
  child_gt <- comp_gt$grobs[[child_idx]]
  expect_s3_class(child_gt, "gtable")
  c_lay <- child_gt$layout
  expect_true(all(c_lay$b[grepl("^caption-[12]$", c_lay$name)] < c_lay$t[c_lay$name == "guide-box"]))
})

test_that("annotate_coordinates() targets slices by plane, coord, and slice_index across panel and caption placements", {
  t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
  base <- ggbrain() +
    images(c(underlay = t1)) +
    slices(c("x = -35", "z = 10", "z = 40")) +
    geom_brain("underlay", show_legend = FALSE)

  panel_coord_labels <- function(panel) {
    built <- ggplot2::ggplot_build(panel)
    out <- character()
    for (i in seq_along(panel$layers)) {
      if (inherits(panel$layers[[i]]$geom, "GeomText") && "label" %in% names(built$data[[i]])) {
        out <- c(out, as.character(built$data[[i]]$label))
      }
    }
    out
  }

  # Target by plane (panel placement on sagittal, caption placement on axial)
  pw_plane <- render(
    base +
      annotate_coordinates(plane = "sagittal", x = "left", y = "top") +
      annotate_coordinates(plane = "Z", placement = "caption", hjust = 0.5)
  )
  expect_match(panel_coord_labels(pw_plane[[1L]]), "^x = ")
  expect_null(pw_plane[[1L]]$labels$caption)
  expect_length(panel_coord_labels(pw_plane[[2L]]), 0L)
  expect_match(pw_plane[[2L]]$labels$caption, "^z = ")
  expect_length(panel_coord_labels(pw_plane[[3L]]), 0L)
  expect_match(pw_plane[[3L]]$labels$caption, "^z = ")

  # Target by coord (world coordinate, snapped label, or voxel/percentage) regardless of slice order
  pw_coord <- render(
    base +
      annotate_coordinates(coord = "x = -35", placement = "caption", hjust = 0.5) +
      annotate_coordinates(coord = "z = 40", x = "middle", y = "bottom")
  )
  expect_match(pw_coord[[1L]]$labels$caption, "^x = ")
  expect_null(pw_coord[[2L]]$labels$caption)
  expect_length(panel_coord_labels(pw_coord[[2L]]), 0L)
  expect_match(panel_coord_labels(pw_coord[[3L]]), "^z = ")
  expect_null(pw_coord[[3L]]$labels$caption)

  # Intersect plane and slice_index; non-matching plane yields no labels without error
  pw_int <- render(
    base +
      annotate_coordinates(plane = "axial", slice_index = c(1, 2), placement = "caption") +
      annotate_coordinates(plane = "coronal", placement = "caption")
  )
  expect_null(pw_int[[1L]]$labels$caption)
  expect_match(pw_int[[2L]]$labels$caption, "^z = ")
  expect_null(pw_int[[3L]]$labels$caption)

  # Eager input validation matches annotate_slice()
  expect_error(annotate_coordinates(slice_index = "x = -35"), "coord = .*plane =")
  expect_error(annotate_coordinates(plane = "oblique"), "Invalid plane")
  expect_error(annotate_coordinates(coord = "w = 10"), "Invalid slice coordinate")
  expect_error(annotate_coordinates(placement = "caption", bogus = 1), "subset")
})
