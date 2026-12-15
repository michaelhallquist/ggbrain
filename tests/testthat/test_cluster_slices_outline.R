test_that("underlay keeps grayscale scale when selected slices contain tiny negative values", {
  arr <- array(1, dim = c(5, 5, 5))
  arr[1, 1, 5] <- -0.001

  tf <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(tf), add = TRUE)
  RNifti::writeNifti(arr, tf)

  gg_obj <- ggbrain() +
    images(c(underlay = tf)) +
    slices("z = 100%") +
    geom_brain("underlay")

  patch <- gg_obj$render()
  fill_scales <- patch$scales$scales

  expect_false(any(vapply(fill_scales, inherits, logical(1), "ScaleBisided")))
  expect_equal(fill_scales[[1]]$palette(c(0, 1)), c("#141414", "#EBEBEB"))
})

test_that("cluster slicing supports cross-image conditions", {
  base_arr <- array(1, dim = c(3, 3, 3))
  overlay_arr <- array(rep(c(-2, 2), length.out = 27), dim = c(3, 3, 3))

  tf_base <- tempfile(fileext = ".nii.gz")
  tf_overlay <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(c(tf_base, tf_overlay)), add = TRUE)
  RNifti::writeNifti(base_arr, tf_base)
  RNifti::writeNifti(overlay_arr, tf_overlay)

  p <- ggbrain() + images(c(feedback = tf_base, overlay = tf_overlay)) +
    define(clusters := cluster_voxels(feedback[overlay > 0])) +
    slices(cluster_slices("clusters", n = 2)) + geom_brain("clusters")
  expect_warning(render(p), "Only 1 cluster")
  expect_equal(cluster_table(p)$voxels, 13)
})

test_that("slice_to_outline preserves group key columns", {
  layer <- ggbrain_layer_outline$new(
    definition = "test_outline",
    mapping = ggplot2::aes(colour = network),
    size = 1L
  )

  df <- data.frame(
    dim1 = c(1L, 1L, 2L, 2L),
    dim2 = c(1L, 2L, 1L, 2L),
    value = c(1L, 1L, 1L, NA_integer_),
    network = c("netA", "netA", "netA", "netA")
  )

  res <- layer$.__enclos_env__$private$slice_to_outline(df, blur_sigma = NULL, dil_ero = 0L)
  expect_true(".ggbrain_colour" %in% names(res))
  expect_true(all(na.omit(res$.ggbrain_colour) == "netA"))
})

test_that("sparse outlines preserve coordinates and mapped columns when groups disappear", {
  mask <- matrix(NA_real_, 5, 7)
  mask[2:4, 3:5] <- 1
  mask[1, 1] <- 2
  df <- mat2df(mask)
  layer <- ggbrain_layer_outline$new(
    definition = "atlas", alpha = 0.25,
    mapping = ggplot2::aes(group = value, colour = factor(value))
  )
  trace_outline <- layer$.__enclos_env__$private$slice_to_outline

  edges <- trace_outline(df, blur_sigma = NULL)
  expect_identical(edges$dim1, c(2, 3, 4, 2, 4, 2, 3, 4, 1))
  expect_identical(edges$dim2, c(3, 3, 3, 4, 4, 5, 5, 5, 1))
  expect_identical(edges$.ggbrain_group, c(rep(1, 8), 2))
  expect_identical(edges$alpha, I(rep(0.25, 9)))

  eroded <- trace_outline(df, blur_sigma = NULL, dil_ero = -1L)
  expect_equal(eroded$dim1, 3)
  expect_equal(eroded$dim2, 4)
  expect_identical(eroded$.ggbrain_colour, factor("1", levels = c("1", "2")))

  layer$alpha <- 0
  empty <- trace_outline(df, blur_sigma = 0.8)
  expect_identical(nrow(empty), 0L)
  expect_identical(names(empty), names(edges))
  expect_identical(levels(empty$.ggbrain_colour), levels(edges$.ggbrain_colour))
})

test_that("outline blurring applies its cutoff before scaling opacity", {
  mask <- matrix(NA_real_, 9, 11)
  mask[5, 6] <- 1
  df <- mat2df(mask)
  layer <- ggbrain_layer_outline$new(definition = "region", colour = "red")
  trace_outline <- layer$.__enclos_env__$private$slice_to_outline
  full <- trace_outline(df, blur_sigma = 0.8)
  expect_true(any(full$value < 1))
  expect_true(all(full$value >= 0.05))

  layer$alpha <- 0.01
  faint <- trace_outline(df, blur_sigma = 0.8)
  expect_identical(faint$dim1, full$dim1)
  expect_identical(faint$dim2, full$dim2)
  expect_equal(faint$value, full$value * 0.01)
  expect_identical(faint$alpha, I(faint$value))

  layer$alpha <- 1e-6
  boundary <- trace_outline(df, blur_sigma = 0.8)
  expect_equal(boundary$dim1, 5)
  expect_equal(boundary$dim2, 6)
  expect_equal(boundary$value, 1e-6)
})

test_that("outline layer errors when requested grouping column is missing", {
  layer <- ggbrain_layer_outline$new(
    definition = "test_outline",
    mapping = ggplot2::aes(colour = value, group = roi),
    size = 1L
  )

  df <- data.frame(
    dim1 = c(1L, 2L, 2L),
    dim2 = c(1L, 1L, 2L),
    value = c(1L, 1L, 2L)
  )

  suppressWarnings(layer$data <- df)
  expect_error(
    suppressWarnings(layer$.__enclos_env__$private$get_plot_data()),
    "roi"
  )
})

test_that("empty cluster selections preserve explicit panels in either sidedness mode", {
  image <- ggbrain_images$new(list(underlay = RNifti::asNifti(array(1, c(4, 4, 4)))))
  base <- ggbrain(images = image) + geom_brain("underlay")

  for (side in c("bisided", "two_sided")) {
    empty <- base + define(clusters := cluster_voxels(underlay[underlay > 2], sided = side)) +
      slices(cluster_slices("clusters", at = "nearest")) + geom_brain("clusters") +
      annotate_crosshairs(stat = "clusters")
    p <- empty + slices("k=2")
    expect_warning(figure <- render(p), "Only 0 cluster")
    expect_s3_class(figure, "ggbrain_patchwork")
    expect_equal(nrow(cluster_table(p)), 0L)
    expect_identical(p$ggb_plot$slices$coord_input, "k=2")
    expect_true(all(is.na(p$get_slice_data("clusters")[[1]]$value)))
    expect_warning(expect_error(render(empty), "Add slices"), "Only 0 cluster")
  }
})

test_that("cluster reports avoid duplicate rows and display preserves categorical IDs", {
  values <- array(0, c(6, 6, 3))
  values[1:2, 1:2, 2] <- 1
  values[5:6, 5:6, 2] <- -1
  image <- ggbrain_images$new(list(map = RNifti::asNifti(values)))
  selection <- cluster_slices("clusters", n = 2)
  p <- ggbrain(images = image) + define(clusters := cluster_voxels(map)) + slices(selection, title = "Selected regions") +
    geom_brain("map") + geom_brain("clusters") +
    target_resolution(0.5, interpolation = "cubic")
  figure <- render(p)
  expect_identical(figure[[1]]$labels$title, "Selected regions")
  expect_equal(cluster_table(p)$voxels, c(4L, 4L))
  ids <- p$get_slice_data("clusters")[[1]]$value
  expect_setequal(ids[!is.na(ids)], 1:2)
  expect_equal(sum(!is.na(ids)), 32)
})

test_that("fixed-color signed outlines trace both tails of the same mask", {
  z <- array(0, c(9, 9, 2))
  z[2:4, 2:4, ] <- -4
  z[6:8, 6:8, ] <- 4
  base <- ggbrain() + images(list(z = RNifti::asNifti(z))) + slices("k=1")
  signed <- base + geom_outline("z[abs(z) >= 3]", colour = "black", size = 1)
  mask <- base + define("magnitude := abs(z)") +
    geom_outline("magnitude[magnitude >= 3]", colour = "black", size = 1)

  boundary <- function(obj) ggplot2::ggplot_build(render(obj)[[1]])$data[[1]][c("x", "y")]
  expect_no_warning(pixels <- boundary(signed))
  expect_equal(pixels, boundary(mask))
  source <- signed$get_slice_data("z")[[1]]
  values <- merge(pixels, source, by.x = c("x", "y"), by.y = c("dim1", "dim2"))$value
  expect_setequal(values, c(-4, 4))
})

test_that("a fixed outline with multiple clusters draws fixed outlines without a legend", {
  arr <- array(0, dim = c(9, 9, 3))
  arr[2:3, 2:3, 2] <- 4
  arr[6:8, 6:8, 2] <- 5
  arr[2:3, 6:8, 2] <- 6
  underlay <- RNifti::asNifti(arr * 0 + 1)
  stat <- RNifti::asNifti(arr)

  g <- ggbrain() +
    images(list(underlay = underlay, stat = stat)) +
    define(clusters := cluster_voxels(stat)) + slices(cluster_slices("clusters", n = 3)) +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain("stat", show_legend = FALSE) +
    geom_outline("clusters", mapping = ggplot2::aes(group = cluster_id), colour = "yellow", show_legend = FALSE)

  pw <- render(g)
  ol <- Filter(function(l) inherits(l, "ggbrain_layer_outline"), g$ggb_plot$layers)[[1L]]
  expect_identical(ol$colour, "yellow")
  expect_false(ol$show_legend)
  expect_null(ol$fill_scale)

  # Rendered panel must have yellow outline pixels and no discrete outline fill scale / legend
  built <- ggplot2::ggplot_build(pw[[1L]])
  outline_data <- built$data[[length(built$data)]]
  expect_true(nrow(outline_data) > 0L)
  expect_true(all(outline_data$fill == "yellow"))
  discrete_fill_scales <- Filter(
    function(sc) any(grepl("^fill", sc$aesthetics)) && sc$is_discrete(),
    built$plot$scales$scales
  )
  expect_length(discrete_fill_scales, 0L)
})

test_that("discrete geom_outline() legends draw hollow stroked boxes instead of solid tiles", {
  collect_rect_grobs <- function(grob) {
    out <- list()
    walk <- function(g) {
      if (is.null(g)) return()
      if (inherits(g, "rect")) out[[length(out) + 1L]] <<- g
      if (inherits(g, "gtable")) {
        for (child in g$grobs) walk(child)
      } else if (inherits(g, "gTree")) {
        for (child in g$children) walk(child)
      }
    }
    walk(grob)
    out
  }

  extract_guide_grobs <- function(gt) {
    idx <- grep("^guide-box", gt$layout$name)
    unlist(lapply(gt$grobs[idx], collect_rect_grobs), recursive = FALSE)
  }

  outline_keys <- function(p) {
    rects <- extract_guide_grobs(patchwork::patchworkGrob(render(p)))
    Filter(function(r) !is.null(r$gp$col) && !all(is.na(r$gp$col)) && all(is.na(r$gp$fill)), rects)
  }

  arr <- array(0, dim = c(10, 10, 3))
  arr[2:4, 2:4, 2:3] <- 4
  arr[7:9, 7:9, 2:3] <- -4
  underlay <- RNifti::asNifti(array(50, dim = c(10, 10, 3)))
  stat <- RNifti::asNifti(arr)
  contour_cols <- c("Pos" = "#141A21", "Neg" = "#7E22CE")

  base <- ggbrain(bg_color = "white", text_color = "black") +
    images(list(underlay = underlay, stat = stat)) +
    slices(c("k = 2", "k = 3")) +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain("stat", fill_scale = ggplot2::scale_fill_gradient2("z", limits = c(-5, 5))) +
    geom_outline(
      "stat",
      ggplot2::aes(color = ifelse(value > 0, "Pos", "Neg")),
      color_scale = ggplot2::scale_color_manual("Contours", values = contour_cols),
      size = 1, show_legend = TRUE
    )

  hollow_keys <- outline_keys(base)

  normalize_rgba <- function(cols) {
    rgba <- grDevices::col2rgb(cols, alpha = TRUE)
    apply(rgba, 2L, function(v) sprintf("#%02X%02X%02X%02X", v[1L], v[2L], v[3L], v[4L]))
  }

  # One collected legend with two hollow stroked keys (one per contour level)
  expect_length(hollow_keys, 2L)
  key_cols <- vapply(hollow_keys, function(r) r$gp$col[[1L]], character(1L))
  expect_setequal(normalize_rgba(key_cols), normalize_rgba(ggplot2::alpha(unname(contour_cols), 1)))
  expect_true(all(vapply(hollow_keys, function(r) r$gp$lwd > 0, logical(1L))))

  # With no layer opacity, the tile and its key both retain the scale's alpha.
  rgba <- c(Pos = "#141A2144", Neg = "#7E22CE88")
  single <- ggbrain(bg_color = "white") + images(list(stat = stat)) + slices("k = 2")
  for (blur in list(NULL, 0.8)) {
    embedded <- single + geom_outline(
      "stat", ggplot2::aes(color = ifelse(value > 0, "Pos", "Neg")),
      color_scale = ggplot2::scale_color_manual(values = rgba), alpha = NULL, blur_edge = blur
    )
    # Blurring supplies its own opacity mask with a fully opaque boundary.
    expected <- if (is.null(blur)) rgba else ggplot2::alpha(rgba, 1)
    strokes <- vapply(outline_keys(embedded), function(r) r$gp$col[[1L]], character(1L))
    expect_setequal(normalize_rgba(strokes), normalize_rgba(unname(expected)))
  }

  # The internal blur alpha must never add a glyph to another layer's opacity key.
  filled <- single + geom_brain("stat", alpha_cutoff = 4)
  guide_rects <- function(p) {
    lapply(extract_guide_grobs(patchwork::patchworkGrob(render(p))), function(r) r$gp)
  }
  reference <- guide_rects(filled)
  expect_true(length(reference) > 0L)
  for (outline in list(
    geom_outline("stat", color = "cyan", blur_edge = 0.8),
    geom_outline("stat", ggplot2::aes(color = factor(value)), blur_edge = 0.8, show_legend = FALSE)
  )) {
    expect_equal(guide_rects(filled + outline), reference)
  }
  # A second opacity scale renames the first alpha aesthetic via ggnewscale.
  second <- geom_brain("stat", name = "second", alpha_cutoff = 3)
  blurred <- geom_outline("stat", color = "cyan", blur_edge = 0.8)
  expect_equal(guide_rects(filled + blurred + second), guide_rects(filled + second))

  # Respects layer alpha consistently both with and without blur_edge
  for (blur in list(NULL, 0.8)) {
    p_alpha <- ggbrain(bg_color = "white") +
      images(list(underlay = underlay, stat = stat)) +
      slices("k = 2") +
      geom_brain("underlay", show_legend = FALSE) +
      geom_outline(
        "stat",
        ggplot2::aes(color = ifelse(value > 0, "Pos", "Neg")),
        color_scale = ggplot2::scale_color_manual("Contours", values = contour_cols),
        alpha = 0.5, blur_edge = blur, show_legend = TRUE
      )
    hollow_a <- outline_keys(p_alpha)
    expect_length(hollow_a, 2L)
    cols_a <- vapply(hollow_a, function(r) r$gp$col[[1L]], character(1L))
    expect_setequal(normalize_rgba(cols_a), normalize_rgba(ggplot2::alpha(unname(contour_cols), 0.5)))
  }

  # Continuous outline scale still renders a colorbar without error
  p_cont <- ggbrain(bg_color = "white") +
    images(list(underlay = underlay, stat = stat)) +
    slices("k = 2") +
    geom_brain("underlay", show_legend = FALSE) +
    geom_outline(
      "stat",
      ggplot2::aes(group = factor(stat), color = stat),
      color_scale = ggplot2::scale_color_viridis_c("Stat"),
      show_legend = TRUE
    )
  expect_no_error(patchwork::patchworkGrob(render(p_cont)))
})
