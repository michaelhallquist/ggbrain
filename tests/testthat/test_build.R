build_fixture <- function() {
  img <- RNifti::asNifti(array(1:18, c(3, 3, 2)))
  ggbrain() + images(list(z = img)) + define(centered := z - 10) +
    slices(c("k=1", "k=2"), title = "Display", bg_color = "white")
}

test_that("building and extracting never render or change a specification", {
  p <- build_fixture() +
    geom_brain("centered", ggplot2::aes(fill = abs(value), alpha = z / 18), name = "activation") +
    annotate_coordinates()
  sentinel <- ggplot2::ggplot()
  ggplot2::set_last_plot(sentinel)
  device <- grDevices::dev.cur()
  b <- ggbrain_build(p)
  expect_s3_class(b, "ggbrain_built")
  expect_output(print(b), "activation")
  expect_null(p$ggb_plot$slices)
  expect_null(p$ggb_layers[[1]]$data)
  expect_equal(b$slices$slice_number, 1:2)
  expect_equal(b$panels[[1]]$bg_color, "white")
  expect_equal(b$panels[[1]]$title, "Display")
  expect_length(b$panels[[1]]$annotations, 1L)
  expect_equal(dim(b$volumes$centered), c(3, 3, 2))
  expect_equal(as.numeric(b$volumes$centered), 1:18 - 10)
  expect_equal(b$layers$name, "activation")
  expect_equal(b$layers$source, "centered")
  expect_length(b$clusters, 0L)

  pixels <- ggbrain_layer_data(b, "activation", 2)
  expect_equal(pixels$.ggbrain_fill, abs(pixels$value))
  expect_equal(pixels$.ggbrain_alpha, c(0, (11:18) / 18))
  expect_identical(pixels, ggbrain_layer_data(p, "centered", 2))
  raw <- ggbrain_slice_data(b, "centered", 1)
  expect_equal(raw[[1]]$value, -9:-1)
  expect_equal(ggbrain_slice_data(p, "centered", 1), raw)
  expect_null(p$ggb_plot$slices)
  expect_equal(p$get_slice_data("centered", 1), raw)
  expect_equal(ggbrain_slice_data(b, slice_index = 2:1, as_matrix = TRUE),
               p$get_slice_data(slice_index = 2:1, as_matrix = TRUE))
  expect_null(p$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels)
  expect_identical(ggplot2::last_plot(), sentinel)
  expect_identical(grDevices::dev.cur(), device)
  expect_equal(b$scales$limits[b$scales$aesthetic == "alpha"], rep(list(c(0, 1)), 2))
  expect_equal(b$scales$limits[b$scales$aesthetic == "fill"], rep(list(c(1, 9)), 2))
})

test_that("a build reuses mapped values and traced boundaries on every render", {
  enabled <- TRUE
  once <- function(x) {
    if (!enabled) stop("re-evaluated mapping")
    x
  }
  p <- build_fixture() +
    geom_brain("centered", ggplot2::aes(fill = once(value))) +
    geom_outline("z", ggplot2::aes(group = once(value > 4), color = factor(value > 4))) +
    ggplot2::labs(title = "Saved") + patchwork::plot_layout(ncol = 1)
  direct <- render(p)
  cached <- p$ggb_plot$slices
  b <- ggbrain_build(p)
  expect_identical(p$ggb_plot$slices, cached)
  expect_identical(ggplot2::last_plot(), direct)
  expect_equal(b$layers$geom, c("brain", "outline"))
  boundary <- ggbrain_layer_data(b, 2)
  expect_true(nrow(boundary) > 0)
  expect_equal(as.character(boundary$.ggbrain_color), as.character(boundary$.ggbrain_group))
  expect_setequal(na.omit(b$scales$side), c("negative", "positive"))
  expect_equal(b$scales$limits[b$scales$aesthetic == "color"], rep(list(c("FALSE", "TRUE")), 2))

  enabled <- FALSE
  expect_error(render(p), "re-evaluated mapping")
  for (guides in c("keep", "collect")) {
    result <- withVisible(render(b, guides = guides))
    expect_true(result$visible)
    fig <- result$value
    expect_s3_class(fig, "ggbrain_patchwork")
    expect_identical(ggplot2::last_plot(), fig)
    expect_identical(fig$patches$layout$guides, guides)
    expect_equal(fig$patches$layout$ncol, 1)
    expect_identical(fig$patches$annotation$title, "Saved")
    for (i in 1:2) {
      expect_equal(ggplot2::ggplot_build(fig[[i]])$data, ggplot2::ggplot_build(direct[[i]])$data)
    }
  }
})

test_that("per-slice scales, fixed fills and identity colors are distinguished", {
  p <- build_fixture() +
    geom_brain("z", name = "local", unify_scales = FALSE,
               fill_scale = ggplot2::scale_fill_gradient(trans = "log10")) +
    geom_brain("z", name = "fixed", fill = "navy", alpha = 0.25) +
    geom_brain("z", ggplot2::aes(fill = I("gold")), name = "literal")
  b <- ggbrain_build(p)
  expect_equal(b$scales$limits[b$scales$layer == "local"], list(log10(c(1, 9)), log10(c(10, 18))))
  expect_true(all(b$scales$type[b$scales$layer == "literal"] == "identity"))
  expect_false("fixed" %in% b$scales$layer)
  expect_equal(unique(ggbrain_layer_data(b, "fixed")$.ggbrain_fill), "navy")
  expect_equal(unique(ggbrain_layer_data(b, "fixed")$.ggbrain_alpha), 0.25)
  expect_equal(nrow(ggbrain_build(build_fixture() + geom_brain("z", fill = "red"))$scales), 0)
  expect_error(ggbrain_layer_data(b, "z"), "Ambiguous")
  expect_error(ggbrain_layer_data(b, "loc"), "Unknown layer")
  expect_error(ggbrain_layer_data(b, 0), "layer")
  expect_error(ggbrain_layer_data(b, slice = 3), "slice")
  expect_error(ggbrain_slice_data(b, "bad"), "Available images")
  expect_error(ggbrain_slice_data(b, slice_index = NA_integer_), "slice_index")
  expect_error(ggbrain_build(ggbrain()), "Incomplete")
  expect_error(ggbrain_build(p | p), "each montage")
})

test_that("the build preserves native clusters and visible labels across slice selection", {
  a <- array(0, c(8, 8, 4))
  a[2:4, 2:4, 2] <- 5
  a[5:6, 5:6, 3] <- -4
  p <- ggbrain() + images(list(a = RNifti::asNifti(a))) +
    define(regions := cluster_voxels(a)) +
    slices(cluster_slices("regions", n = 2), title = "Peak") +
    geom_brain("regions", ggplot2::aes(fill = cluster_id)) +
    geom_region_text("regions", ggplot2::aes(label = paste0("ID ", rank), color = side), min_px = 5) +
    annotate_crosshairs(stat = "regions")
  b <- ggbrain_build(p)
  expect_equal(b$clusters$regions$report$clusters$voxels, c(9L, 4L))
  expect_equal(b$clusters$regions$labels[5, 5, 3], 2)
  expect_equal(b$slices$slice_number, c(2, 3))
  expect_equal(b$scales$limits[b$scales$aesthetic == "fill"], rep(list(c("1", "2")), 2))
  expect_equal(b$scales$limits[b$scales$aesthetic == "color"], rep(list("positive"), 2))
  expect_equal(ggbrain_layer_data(b, "region_text")$.ggbrain_label, "ID 1")
  expect_equal(nrow(ggbrain_layer_data(b, "region_text", 2)), 0)
  expect_identical(p$ggb_images$get_image_names(), "a")
  fig <- render(b)
  expect_equal(ggplot2::ggplot_build(fig[[1]])$data, ggplot2::ggplot_build(render(p)[[1]])$data)
})

test_that("raw extraction needs no geom and bypasses invalid aesthetic expressions", {
  p <- build_fixture()
  before <- ggbrain_slice_data(p, "centered", slice_index = 2)
  expect_identical(before, p$get_slice_data("centered", 2))
  mapped <- p + geom_brain("centered", ggplot2::aes(fill = stop("unexpected mapping")))
  expect_identical(ggbrain_slice_data(mapped, "centered", 2), before)
  expect_error(ggbrain_build(mapped), "unexpected mapping")
  expect_error(ggbrain_slice_data(p, as_matrix = NA), "as_matrix")
})

test_that("layer and slice positions round consistently within integer tolerance", {
  b <- ggbrain_build(build_fixture() + geom_brain("z") + geom_brain("centered"))
  almost_two <- 2 - 1e-9
  expect_identical(ggbrain_layer_data(b, almost_two, almost_two), ggbrain_layer_data(b, 2, 2))
  expect_equal(ggbrain_layer_data(b, almost_two, almost_two)$value,
               ggbrain_slice_data(b, "centered", almost_two)[[1]]$value)
  expect_error(ggbrain_layer_data(b, 1.5), "layer")
  expect_error(ggbrain_layer_data(b, slice = 1.5), "slice")
})

test_that("inspection reports only mapped scales and resolved domains", {
  p <- build_fixture() +
    geom_brain("z", ggplot2::aes(fill = ifelse(value > 9, value, NA_real_)),
               unify_scales = FALSE,
               fill_scale = ggplot2::scale_fill_gradient(limits = function(x) c(0, x[2]))) +
    geom_outline("z", color = "red", color_scale = ggplot2::scale_color_gradient())
  b <- ggbrain_build(p)
  expect_equal(b$scales$aesthetic, c("fill", "fill"))
  expect_equal(b$scales$limits, list(NULL, c(0, 18)))
  expect_equal(ggbrain_layer_data(b, 2)$.ggbrain_color, rep("red", 8))
})

test_that("panel inspection includes the clipping and border defaults used for drawing", {
  img <- RNifti::asNifti(array(1:18, c(3, 3, 2)))
  p <- ggbrain() + images(list(z = img)) + geom_brain("z") +
    slices("k=1", border_size = 1) + slices("k=2", border_size = 1, border_color = "red", clip = "on")
  b <- ggbrain_build(p)
  fig <- render(p)
  for (i in 1:2) {
    expect_identical(b$panels[[i]]$clip, fig[[i]]$coordinates$clip)
    expect_identical(b$panels[[i]]$border_color, fig[[i]]$theme$plot.background$colour)
  }
})

test_that("all-missing numeric label colors retain a continuous scale without limits", {
  atlas <- RNifti::asNifti(array(rep(1:2, each = 9), c(3, 3, 2)))
  p <- ggbrain() + images(list(atlas = atlas), labels = data.frame(value = 1:2, label = c("A", "B"))) +
    slices(c("k=1", "k=2")) + geom_brain("atlas", fill = "red") +
    geom_region_text("atlas", ggplot2::aes(color = NA_real_))
  b <- ggbrain_build(p)
  expect_equal(b$scales$type, rep("continuous", 2))
  expect_equal(b$scales$limits, list(NULL, NULL))
  expect_s3_class(ggplot2::ggplot_build(render(b)[[1]])$plot$scales$get_scales("colour"), "ScaleContinuous")
})
