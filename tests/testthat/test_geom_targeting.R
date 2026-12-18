target_fixture <- function(coords = c("k=1", "k=2", "k=3")) {
  stat <- RNifti::asNifti(array(1:72, c(6, 4, 3)))
  atlas <- RNifti::asNifti(array(rep(1:3, each = 24), c(6, 4, 3)))
  labels <- data.frame(value = 1:3, label = LETTERS[1:3], score = c(1, 2, 100))
  ggbrain() + images(list(stat = stat, atlas = atlas), labels = list(atlas = labels)) +
    slices(coords)
}

target_hits <- function(b, layer) {
  which(vapply(b$layers$data[[layer]], nrow, integer(1)) > 0)
}

test_that("mixed planes and coordinate vectors intersect in display order across reusable groups", {
  fragment <- geom_brain("stat", name = "base", fill = "gray") +
    geom_outline("atlas", ggplot2::aes(group = value), method = "contour",
                 plane = c("X", "axial"), coord = c("i=2", "j=1", "k=2")) +
    annotate_slice(plane = "sagittal", label = "here", x = "middle", y = "top") +
    geom_brain("stat", name = "overlay", plane = c("Y", "z"), slice_index = c(3, 1, 3))
  b <- ggbrain_build(target_fixture(c("k=2", "j=1", "i=2")) + fragment)
  expect_identical(b$layers$geom, c("brain", "outline", "annotate_slice", "brain"))
  expect_identical(target_hits(b, 1), 1:3)
  expect_identical(target_hits(b, 2), c(1L, 3L))
  expect_identical(target_hits(b, 3), 3L)
  expect_identical(target_hits(b, 4), 1L)
  reordered <- ggbrain_build(target_fixture(c("i=2", "k=2", "j=1")) + fragment)
  expect_identical(target_hits(reordered, 2), 1:2)
  expect_identical(target_hits(reordered, 4), 3L)
  expect_no_warning(patchwork::patchworkGrob(render(b)))
})

test_that("scale training excludes skipped slices for fill, alpha, outlines and labels", {
  p <- target_fixture() +
    geom_brain("stat", ggplot2::aes(alpha = value), name = "effect",
               alpha_scale = ggplot2::scale_alpha_continuous(), coord = c("k=1", "k=2")) +
    geom_outline("atlas", ggplot2::aes(color = label), slice_index = 2, name = "edges") +
    geom_region_text("atlas", ggplot2::aes(color = score), slice_index = 2:3) +
    geom_region_label("atlas", ggplot2::aes(color = score), coord = c("k=1", "k=2"),
                      color_scale = ggplot2::scale_color_gradient())
  b <- ggbrain_build(p)
  domains <- function(name) b$scales$limits[b$scales$layer == name]
  expect_equal(domains("effect"), rep(list(c(1, 48)), 4))
  expect_equal(domains("edges"), list("B"))
  expect_equal(domains("region_text"), rep(list(c(2, 100)), 2))
  expect_equal(domains("region_label"), rep(list(c(1, 2)), 2))
  expect_equal(ggbrain_layer_data(b, "effect", 2)$.ggbrain_alpha[24], 1)
  expect_identical(b$scales$slice[b$scales$layer == "effect"], c(1L, 1L, 2L, 2L))
  direct <- render(p)
  saved <- render(b)
  for (i in 1:3) {
    expect_equal(ggplot2::ggplot_build(direct[[i]])$data, ggplot2::ggplot_build(saved[[i]])$data)
  }
  expect_no_warning(patchwork::patchworkGrob(saved))
})

test_that("all four region geoms honor intersecting selectors before mapping", {
  only_second <- function(x) {
    if (any(x != "B")) stop("Evaluated on a skipped slice")
    x
  }
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    component <- geom("atlas", ggplot2::aes(label = only_second(label)), plane = "axial",
                      slice_index = 1:2, coord = c("k=2", "k=3"))
    p <- target_fixture() + geom_brain("stat", fill = "grey") + component
    b <- ggbrain_build(p)
    expect_identical(target_hits(b, 2), 2L)
    expect_equal(ggbrain_layer_data(b, 2, 2)$.ggbrain_label, "B")
    fig <- render(b)
    expect_equal(vapply(1:3, function(i) length(fig[[i]]$layers), integer(1)), c(1, 2, 1))
  }
})

test_that("skipped geoms preserve empty panels, annotation geometry and inspection indices", {
  p <- target_fixture() +
    geom_brain("stat", ggplot2::aes(fill = stop("skipped")), plane = "x") +
    geom_outline("atlas", ggplot2::aes(color = stop("skipped")), coord = "j=2") +
    geom_brain("stat", slice_index = 2, name = "signal") +
    annotate_slice(1, x = "right", y = "top", label = "corner")
  b <- ggbrain_build(p)
  expect_identical(b$layers$index, 1:4)
  expect_equal(nrow(ggbrain_layer_data(b, 1, 1)), 0L)
  expect_equal(nrow(ggbrain_layer_data(b, 2, 2)), 0L)
  expect_identical(b$scales$layer, "signal")
  fig <- render(b)
  expect_length(fig, 3L)
  panels <- lapply(1:3, function(i) ggplot2::ggplot_build(fig[[i]]))
  expect_equal(panels[[1]]$data[[1]]$x, 6)
  expect_equal(panels[[1]]$data[[1]]$y, 4)
  for (i in c(1, 3)) {
    for (axis in c("x.range", "y.range")) {
      expect_equal(panels[[i]]$layout$panel_params[[1]][[axis]],
                   panels[[2]]$layout$panel_params[[1]][[axis]])
    }
  }
  expect_no_warning(patchwork::patchworkGrob(fig))
})

test_that("coordinate aliases survive deduplication and cluster selection", {
  img <- RNifti::asNifti(array(seq_len(125), c(5, 5, 5)))
  p <- ggbrain(images = list(stat = img)) + slices(c("i=3", "k=3", "z=50%", "z=2.1")) +
    geom_brain("stat", coord = "z=50%") + geom_outline("stat", coord = "z=2.1")
  b <- ggbrain_build(p)
  expect_equal(nrow(b$slices), 2)
  expect_identical(target_hits(b, 1), 2L)
  expect_identical(target_hits(b, 2), 2L)
  a <- array(0, c(5, 5, 4))
  a[2:3, 2:3, 2] <- 5
  p <- ggbrain(images = list(stat = RNifti::asNifti(a))) +
    define(cl := cluster_voxels(stat, nn = 1)) +
    slices(cluster_slices("cl", n = 1, plane = "axial")) + slices("i=2") +
    geom_brain("stat", coord = "k=2") + geom_outline("cl", plane = "x")
  b <- ggbrain_build(p)
  expect_identical(target_hits(b, 1), 1L)
  expect_identical(target_hits(b, 2), 2L)
})

test_that("invalid geom selectors fail early and bounds use the final montage", {
  for (geom in list(geom_brain, geom_outline, geom_region_text, geom_region_label,
                    geom_region_text_repel, geom_region_label_repel)) {
    expect_error(geom("atlas", slice_index = "k=2"), "coord")
    expect_error(geom("atlas", slice_index = 0))
    expect_error(geom("atlas", plane = "oblique"), "Invalid plane")
    expect_error(geom("atlas", coord = "k=0"), "positive integer")
  }
  p <- target_fixture() + geom_brain("stat")
  expect_error(ggbrain_build(p + geom_outline("atlas", slice_index = 4)), "slice_index")
  expect_error(render(p + geom_region_text("atlas", slice_index = 4)), "slice_index")
})

test_that("a targeted outline keeps the display extent when the raster is absent", {
  img <- array(0, c(10, 10, 2))
  img[4:6, 4:6, ] <- 1
  base <- ggbrain() + images(list(mask = RNifti::asNifti(img))) + slices(c("k=1", "k=2")) +
    geom_brain("mask", slice_index = 1)
  for (method in c("raster", "contour")) {
    fig <- render(base + geom_outline("mask", method = method, slice_index = 2))
    extent <- function(i) ggplot2::ggplot_build(fig[[i]])$layout$panel_params[[1L]]$x.range
    expect_equal(extent(1), extent(2))
  }
})

test_that("subsetting the resolved montage retains original indices and retrains limits", {
  p <- target_fixture() + geom_brain("stat", slice_index = 2:3, name = "signal")
  invisible(render(p))
  panels <- p$ggb_plot$prepare_panels(slice_indices = c(3, 1))
  expect_true(panels[[1]]$layers[[1]]$is_empty())
  expect_false(panels[[2]]$layers[[1]]$is_empty())
  expect_equal(panels[[2]]$layers[[1]]$fill_scale$limits, c(49, 72))
  b <- ggbrain_build(p)
  expect_equal(b$scales$limits, rep(list(c(25, 72)), 2))
})

test_that("translucent targeted rasters and direct fallback_grid keep the full display extent", {
  bg <- array(1, c(10, 10, 2))
  sparse <- array(0, c(10, 10, 2))
  sparse[4:6, 4:6, ] <- 1
  all_na_second <- array(0, c(10, 10, 2))
  all_na_second[4:6, 4:6, 1] <- 5

  for (overlay in list(sparse, all_na_second)) {
    p <- ggbrain() +
      images(list(underlay = RNifti::asNifti(bg), mask = RNifti::asNifti(overlay))) +
      slices(c("k=1", "k=2")) +
      geom_brain("underlay", slice_index = 1) +
      geom_brain("mask", alpha = 0.5, slice_index = 2)
    fig <- render(p)
    ext <- lapply(1:2, function(i) ggplot2::ggplot_build(fig[[i]])$layout$panel_params[[1L]])
    expect_equal(ext[[1L]]$x.range, ext[[2L]]$x.range)
    expect_equal(ext[[1L]]$y.range, ext[[2L]]$y.range)
  }

  # Direct ggbrain_panel construction should expand to fallback_grid even with a sparse layer.
  sparse_layer <- ggbrain_layer_brain$new(name = "sparse", definition = "mask", fill = "red")
  df <- expand.grid(dim1 = 4:6, dim2 = 4:6)
  df$value <- 1
  sparse_layer$data <- df
  fg <- expand.grid(dim1 = 1:10, dim2 = 1:10)
  panel <- ggbrain_panel$new(layers = sparse_layer, fallback_grid = fg)
  pp <- ggplot2::ggplot_build(panel$gg)$layout$panel_params[[1L]]
  expect_equal(pp$x.range, c(0, 11))
  expect_equal(pp$y.range, c(0, 11))
})

test_that("skipped layers return NULL from panel$get_data() and empty tibbles from ggbrain_layer_data()", {
  p <- target_fixture() +
    geom_brain("stat", slice_index = 2, name = "signal") +
    geom_region_text("atlas", slice_index = 2)
  b <- ggbrain_build(p)
  expect_s3_class(ggbrain_layer_data(b, 1, 1), "tbl_df")
  expect_s3_class(ggbrain_layer_data(b, 2, 1), "tbl_df")
  expect_equal(nrow(ggbrain_layer_data(b, 2, 1)), 0L)

  invisible(render(p))
  panels <- p$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels
  expect_null(panels[[1L]]$get_data()$signal)
  expect_s3_class(panels[[2L]]$get_data()$signal, "data.frame")
})

test_that("targeted symmetric bisided layers handle all-NA matched slices without error", {
  bg <- array(1, c(10, 10, 2))
  stat <- array(0, c(10, 10, 2))
  stat[2:3, 2:3, 1] <- -5
  stat[4:6, 4:6, 1] <- 5
  p <- ggbrain() +
    images(list(underlay = RNifti::asNifti(bg), stat = RNifti::asNifti(stat))) +
    slices(c("k=1", "k=2")) +
    geom_brain("underlay") +
    geom_brain("stat", fill_scale = scale_fill_bisided(), slice_index = 2, name = "bi")
  b <- ggbrain_build(p)
  expect_true(all(vapply(b$scales$limits[b$scales$layer == "bi"], is.null, logical(1))))
  expect_no_error(patchwork::patchworkGrob(render(b)))
})

test_that("isolated pixels keep unit spacing and transparent gaps on targeted slices", {
  sparse <- array(0, c(10, 10, 2))
  sparse[c(1, 10), c(1, 10), ] <- 1
  base <- ggbrain() +
    images(list(underlay = RNifti::asNifti(sparse + 1), mask = RNifti::asNifti(sparse))) +
    slices(c("k=1", "k=2")) + geom_brain("underlay", slice_index = 1)
  for (layer in list(geom_brain("mask", fill = "red", slice_index = 2),
                     geom_brain("mask", alpha = 0.4, slice_index = 2),
                     geom_brain("mask", ggplot2::aes(alpha = value), slice_index = 2),
                     geom_outline("mask", slice_index = 2))) {
    fig <- render(ggbrain_build(base + layer))
    built <- ggplot2::ggplot_build(fig[[2]])
    d <- built$data[[1]]
    expect_true(all(d$xmax - d$xmin == 1 & d$ymax - d$ymin == 1))
    expect_equal(built$layout$panel_params[[1]]$x.range, c(0, 11))
    if (inherits(fig[[2]]$layers[[1]]$geom, "GeomTile")) {
      expect_equal(nrow(d), 4L)
    } else {
      # GeomRaster computes spacing again when drawing, after NA handling.
      gt <- ggplot2::ggplotGrob(fig[[2]])
      panel <- gt$grobs[[which(gt$layout$name == "panel")]]
      raster <- Filter(function(g) inherits(g, "rastergrob"), panel$children)[[1]]$raster
      expect_equal(dim(raster), c(10, 10))
      expect_equal(which(!is.na(raster)), c(1, 10, 91, 100))
    }
  }
})
