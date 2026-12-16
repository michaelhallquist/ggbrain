make_contour_fixture <- function() {
  underlay <- array(10, dim = c(12, 12, 5))
  stat <- array(0, dim = c(12, 12, 5))
  # Positive 4x4 block with an interior 1x1 hole on slice z = 3
  stat[2:5, 2:5, 3] <- 3.5
  stat[3, 3, 3] <- 0
  # Negative 3x3 block touching border on slice z = 3
  stat[10:12, 8:10, 3] <- -4.0
  # Second slice z = 4 has only a small positive cluster
  stat[6:8, 6:8, 4] <- 2.5

  atlas <- array(0L, dim = c(12, 12, 5))
  atlas[2:5, 2:5, 3] <- 1L
  atlas[10:12, 8:10, 3] <- 2L
  atlas[6:8, 6:8, 4] <- 1L

  tf_u <- tempfile(fileext = ".nii.gz")
  tf_s <- tempfile(fileext = ".nii.gz")
  tf_a <- tempfile(fileext = ".nii.gz")
  RNifti::writeNifti(underlay, tf_u)
  RNifti::writeNifti(stat, tf_s)
  RNifti::writeNifti(atlas, tf_a)

  labels <- data.frame(
    value = c(1L, 2L),
    network = c("Vis", "DorsAttn"),
    roi_z = c(3.2, -3.8),
    stringsAsFactors = FALSE
  )

  list(
    paths = c(underlay = tf_u, stat = tf_s),
    atlas = tf_a,
    labels = labels,
    files = c(tf_u, tf_s, tf_a)
  )
}

test_that("geom_outline method validation enforces raster vs contour arguments", {
  expect_error(
    geom_outline("mask", method = "invalid"),
    "should be one of"
  )
  expect_error(
    geom_outline("mask", method = "contour", size = 2L),
    "size \\(pixel width\\) applies only when method = 'raster'"
  )
  expect_error(
    geom_outline("mask", method = "contour", blur_edge = 0.8),
    "blur_edge applies only when method = 'raster'"
  )
  expect_error(
    geom_outline("mask", method = "raster", linewidth = 0.4),
    "linewidth and linetype apply only when method = 'contour'"
  )
  expect_error(
    geom_outline("mask", method = "raster", linetype = "dashed"),
    "linewidth and linetype apply only when method = 'contour'"
  )
  expect_error(
    geom_outline("mask", method = "contour", linewidth = 0),
    "strictly positive"
  )
})

test_that("geom_outline(method = 'contour') traces marching-squares vector paths", {
  fx <- make_contour_fixture()
  on.exit(unlink(fx$files), add = TRUE)

  p <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    slices("z = 2") +
    geom_brain("underlay") +
    geom_outline("stat[stat != 0]", color = "black", method = "contour",
                 linewidth = 0.45, linetype = "dashed")

  built <- ggbrain_build(p)
  outline_df <- built$layers$data[[2L]][[1L]]
  expect_true(all(c("dim1", "dim2", ".ggbrain_contour_id", ".ggbrain_color") %in% names(outline_df)))
  # 3 closed loops: outer positive block, its interior hole, and negative border block
  expect_equal(length(unique(outline_df$.ggbrain_contour_id)), 3L)
  expect_true(all(outline_df$.ggbrain_color == "black"))
  # Boundary-touching block closes cleanly on the outer tile edge (12.5)
  expect_equal(max(outline_df$dim1), 12.5)

  rendered <- render(p)
  path_layers <- Filter(function(l) inherits(l$geom, "GeomPath"), rendered$layers)
  expect_length(path_layers, 1L)
  expect_equal(path_layers[[1L]]$aes_params$colour, "black")
  expect_equal(path_layers[[1L]]$aes_params$linewidth, 0.45)
  expect_equal(path_layers[[1L]]$aes_params$linetype, "dashed")

  # Verify ggplot builds grobs without warnings or errors
  expect_no_warning(ggplot2::ggplotGrob(rendered))
})

test_that("geom_outline(method = 'contour') supports discrete color mapping and hollow legend keys", {
  fx <- make_contour_fixture()
  on.exit(unlink(fx$files), add = TRUE)

  p <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    images(c(atlas = fx$atlas), labels = fx$labels) +
    slices(c("z = 2", "z = 3")) +
    geom_brain("underlay") +
    geom_outline(
      "atlas",
      ggplot2::aes(color = network),
      color_scale = ggplot2::scale_color_manual("Network", values = c(Vis = "#1B7837", DorsAttn = "#762A83")),
      method = "contour",
      linewidth = 0.6,
      linetype = "dashed"
    )

  rendered <- render(p)
  expect_no_warning(grob <- patchwork::patchworkGrob(rendered))
  expect_s3_class(grob, "gtable")

  # Both slices share unified discrete colour levels
  panel1 <- rendered[[1L]]
  colour_scales <- Filter(function(s) "colour" %in% s$aesthetics, panel1$scales$scales)
  expect_length(colour_scales, 1L)
  expect_setequal(colour_scales[[1L]]$get_limits(), c("Vis", "DorsAttn"))
})

test_that("geom_outline(method = 'contour') supports continuous bisided, identity I(), and stacked colour scales", {
  fx <- make_contour_fixture()
  on.exit(unlink(fx$files), add = TRUE)

  # Bisided continuous contour color
  p_bisided <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    images(c(atlas = fx$atlas), labels = fx$labels) +
    slices("z = 2") +
    geom_brain("underlay") +
    geom_outline("atlas", ggplot2::aes(group = value, color = roi_z), method = "contour")

  r_bisided <- render(p_bisided)
  path_layers <- Filter(function(l) inherits(l$geom, "GeomPath"), r_bisided$layers)
  expect_length(path_layers, 2L)
  expect_no_warning(ggplot2::ggplotGrob(r_bisided))

  # Literal I() color mapping
  p_lit <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    images(c(atlas = fx$atlas), labels = fx$labels) +
    slices("z = 2") +
    geom_brain("underlay") +
    geom_outline("atlas", ggplot2::aes(group = value, color = I(ifelse(value == 1L, "red", "blue"))),
                 method = "contour")
  expect_no_warning(ggplot2::ggplotGrob(render(p_lit)))

  # Two stacked mapped contour outlines + mapped region labels (all using colour via ggnewscale)
  p_multi <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    images(c(atlas = fx$atlas), labels = fx$labels) +
    slices("z = 2") +
    geom_brain("underlay") +
    geom_outline(
      "stat[stat > 0]",
      ggplot2::aes(color = "Positive"),
      color_scale = ggplot2::scale_color_manual(NULL, values = "firebrick"),
      method = "contour"
    ) +
    geom_outline(
      "stat[stat < 0]",
      ggplot2::aes(color = "Negative"),
      color_scale = ggplot2::scale_color_manual(NULL, values = "navy"),
      method = "contour",
      linetype = "dashed"
    ) +
    geom_region_text(
      "atlas",
      ggplot2::aes(label = network, color = network),
      color_scale = ggplot2::scale_color_manual("Label", values = c(Vis = "#1B7837", DorsAttn = "#762A83"))
    )

  r_multi <- render(p_multi)
  expect_no_warning(ggplot2::ggplotGrob(r_multi))
})

test_that("geom_outline(method = 'contour') handles empty slices, dil_ero, and patchwork composition", {
  fx <- make_contour_fixture()
  on.exit(unlink(fx$files), add = TRUE)

  # Slice z = 0 (index 1) has no nonzero stat voxels; z = 2 (index 3) has clusters
  p1 <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    slices(c("z = 0", "z = 2")) +
    geom_brain("underlay") +
    geom_outline(
      "stat[stat != 0]",
      ggplot2::aes(color = "Active"),
      color_scale = ggplot2::scale_color_manual(NULL, values = "black"),
      method = "contour",
      dil_ero = 1L
    )

  p2 <- ggbrain(bg_color = "white") +
    images(fx$paths) +
    slices("z = 3") +
    geom_brain("underlay") +
    geom_outline(
      "stat[stat != 0]",
      ggplot2::aes(color = "Active"),
      color_scale = ggplot2::scale_color_manual(NULL, values = "black"),
      method = "contour"
    )

  combined <- (p1 | p2) + patchwork::plot_layout(guides = "collect")
  expect_no_warning(grob <- patchwork::patchworkGrob(render(combined)))
  expect_s3_class(grob, "gtable")
})

trace_contour_mask <- function(mask, ...) {
  d <- expand.grid(dim1 = seq_len(nrow(mask)), dim2 = seq_len(ncol(mask)))
  d$value <- ifelse(as.vector(mask), 1, NA_real_)
  layer <- ggbrain_layer_outline$new(definition = "mask", data = d, method = "contour", ...)
  layer$prepare_data()$df
}

test_that("corner contacts stay separate in both orientations on a rectangular grid", {
  mask <- matrix(FALSE, 4, 7)
  mask[2, 5] <- mask[3, 6] <- TRUE
  for (m in list(mask, mask[4:1, ])) {
    d <- trace_contour_mask(m)
    paths <- split(d[c("dim1", "dim2")], d$.ggbrain_contour_id)
    expect_length(paths, 2L)
    for (path in paths) {
      expect_equal(nrow(path), 5L)
      expect_equal(unlist(path[1, ]), unlist(path[nrow(path), ]))
      expect_true(m[mean(range(path$dim1)), mean(range(path$dim2))])
    }
  }
  # A face contact should still join, and erosion can remove all paths.
  mask[2, 6] <- TRUE
  expect_length(unique(trace_contour_mask(mask)$.ggbrain_contour_id), 1L)
  expect_equal(nrow(trace_contour_mask(mask, dil_ero = -1L)), 0L)
})

test_that("a long comb boundary closes without losing any edge crossings", {
  mask <- matrix(FALSE, 240, 240)
  mask[seq(2, 238, 2), 2:239] <- TRUE
  mask[2:238, 2] <- TRUE
  # Each change between horizontal or vertical neighbours contributes one vertex.
  edges <- sum(abs(diff(mask))) + sum(abs(diff(t(mask))))
  expect_gt(edges, 25000L)
  expect_no_warning(d <- trace_contour_mask(mask))
  expect_length(unique(d$.ggbrain_contour_id), 1L)
  expect_equal(nrow(d), edges + 1L)
  expect_equal(unlist(d[1, ]), unlist(d[nrow(d), ]))
})

test_that("stacked contours draw only their own legend keys", {
  fx <- make_contour_fixture()
  on.exit(unlink(fx$files), add = TRUE)
  p <- ggbrain() + images(fx$paths) +
    images(c(atlas = fx$atlas), labels = fx$labels) + slices("z = 2") +
    geom_brain("atlas", ggplot2::aes(fill = network)) +
    geom_outline("stat[stat > 0]", ggplot2::aes(color = "Positive"), method = "contour",
                 color_scale = ggplot2::scale_color_manual(NULL, values = "red")) +
    geom_outline("stat[stat < 0]", ggplot2::aes(color = "Negative"), method = "contour",
                 color_scale = ggplot2::scale_color_manual(NULL, values = "blue"), linetype = "dashed") +
    geom_region_text("atlas", ggplot2::aes(label = network, color = network),
                     color_scale = ggplot2::scale_color_manual("Label", values = c("green", "purple")))
  gt <- ggplot2::ggplotGrob(render(p) + ggplot2::theme(legend.key = ggplot2::element_blank()))
  box <- gt$grobs[[which(gt$layout$name == "guide-box-right")]]
  guides <- box$grobs[box$layout$name == "guides"]
  expect_length(guides, 4L)
  for (guide in guides) {
    labels <- unlist(extract_grob_labels(guide))
    # ggplot2 4.x groups glyphs into a gTree, 3.5.x lists them individually.
    keys <- guide$grobs[startsWith(guide$layout$name, "key-")]
    children <- unlist(lapply(keys, function(g) {
      if (inherits(g, "gTree")) as.list(g$children) else list(g)
    }), recursive = FALSE)
    strokes <- Filter(function(g) inherits(g, "rect") && isTRUE(is.na(g$gp$fill)), children)
    if (any(c("Positive", "Negative") %in% labels)) {
      positive <- "Positive" %in% labels
      expect_length(strokes, 1L)
      expect_equal(strokes[[1]]$gp$col, if (positive) "#FF0000FF" else "#0000FFFF")
      expect_equal(strokes[[1]]$gp$lty, if (positive) "solid" else "dashed")
    } else {
      expect_length(strokes, 0L)
    }
  }
})
