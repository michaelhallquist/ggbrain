two_slice_image <- function(values = 1:8) {
  ggbrain_images$new(list(a = RNifti::asNifti(array(values, c(2, 2, 2)))))
}

test_that("partial and functional limits are resolved across panels in scale space", {
  img <- two_slice_image(c(1:4, 10, 20, 30, 40))
  base <- ggbrain(images = img) + slices(c("k=1", "k=2"))
  panel_limits <- function(plot, i, aesthetic = "fill") {
    ggplot2::ggplot_build(plot[[i]])$plot$scales$get_scales(aesthetic)$get_limits()
  }
  scale <- ggplot2::scale_fill_gradient(transform = "log10")
  partial <- render(base + geom_brain("a", fill_scale = scale, limits = c(1, NA)))
  dynamic <- ggplot2::scale_fill_gradient(limits = function(x) c(0, max(x) + 1))
  unified <- render(base + geom_brain("a", fill_scale = dynamic))
  local <- render(base + geom_brain("a", fill_scale = dynamic, unify_scales = FALSE))
  for (i in 1:2) {
    expect_equal(panel_limits(partial, i), log10(c(1, 40)))
    expect_equal(panel_limits(unified, i), c(0, 41))
  }
  expect_equal(panel_limits(local, 1), c(0, 5))
  reverse <- render(base + geom_brain("a", fill_scale = ggplot2::scale_fill_gradient(
    transform = "reverse", limits = c(0, NA)
  )))
  for (i in 1:2) expect_equal(panel_limits(reverse, i), c(-40, 0))
  expect_null(scale$limits)
  expect_true(is.function(dynamic$limits))

  signed <- two_slice_image(c(-4, -2, 3, 4, -40, -20, 30, 40))
  base <- ggbrain(images = signed) + slices(c("k=1", "k=2"))
  scale <- scale_fill_bisided(pos_scale = dynamic)
  for (unify in c(TRUE, FALSE)) {
    plot <- render(base + geom_brain("a", fill_scale = scale, unify_scales = unify))
    for (i in 1:2) {
      maximum <- if (unify || i == 2L) 41 else 5
      expect_equal(panel_limits(plot, i), c(0, maximum))
      expect_equal(panel_limits(plot, i, "fill_ggnewscale_1"), c(-maximum, 0))
    }
  }
})

test_that("a fixed outline color keeps adjacent signed cluster boundaries", {
  vol <- array(0, c(8, 8, 3))
  vol[2:4, 2:6, 2] <- -4
  vol[5:7, 2:6, 2] <- 4
  base <- ggbrain() + images(list(underlay = RNifti::asNifti(vol * 0 + 1), a = RNifti::asNifti(vol)))
  boundary <- function(color) {
    g <- base + slices(cluster_slices(definition = "a", nclusters = 2, outline = TRUE,
                                      outline_color = color)) + geom_brain("underlay")
    layers <- ggplot2::ggplot_build(render(g)[[1]])$data
    layers[[length(layers)]]
  }
  fixed <- boundary("red")
  expect_true(all(fixed$fill == "red"))
  expect_equal(fixed[c("x", "y")], boundary(NULL)[c("x", "y")])
  expect_equal(sum(fixed$x %in% 4:5 & fixed$y %in% 3:5), 6L)
})

test_that("oblique centers of mass select the voxel plane containing the cluster", {
  vol <- array(0, c(8, 8, 8))
  vol[6:7, 4:5, 4] <- 3
  nii <- RNifti::asNifti(vol)
  affine <- diag(4)
  affine[3, 1] <- 1
  RNifti::sform(nii) <- structure(affine, code = 2L)
  img <- ggbrain_images$new(list(a = nii))
  cluster <- cluster_slices(images = img, definition = "a", nclusters = 1)
  expect_equal(cluster$cluster_data$com_z, 8.5)
  expect_identical(cluster$coordinates, "k = 4")
  g <- ggbrain(images = img) + slices(cluster_slices(definition = "a", nclusters = 1)) + geom_brain("a")
  expect_warning(render(g), "oblique")
  expect_equal(sum(g$get_slice_data("a")[[1]]$value == 3, na.rm = TRUE), 4L)
})

test_that("updating a contrast refreshes cached transitive dependents", {
  sl <- two_slice_image()$get_slices("k=1")
  sl$compute_contrasts(c(d1 = "a+1", d2 = "d1*2", d3 = "d2.value+1"))
  expect_warning(sl$compute_contrasts(c(d2 = "d1*2", d1 = "a+10")), "replaced")
  d <- sl$slice_data[[1]]
  expect_equal(d$d2$value, 2 * (1:4 + 10))
  expect_equal(d$d3$value, d$d2$value + 1)
  expect_silent(sl$compute_contrasts(c(d1 = "a+10", d2 = "d1*2")))
})

test_that("a failed contrast batch preserves cached definitions and all slices", {
  sl <- two_slice_image()$get_slices(c("k=1", "k=2"))
  sl$compute_contrasts(c(d1 = "a+1"))
  original <- sl$slice_data
  bad <- c(d1 = "a+100", bad = "if (max(a) > 4) stop('bad slice') else d1")
  expect_error(suppressWarnings(sl$compute_contrasts(bad)), "bad slice")
  expect_identical(sl$slice_data, original)
  expect_silent(sl$compute_contrasts(c(d1 = "a+1")))
  expect_identical(sl$slice_data, original)
})

test_that("logical contrasts keep their type in aliases, masks, and conjunctions", {
  g <- ggbrain(images = two_slice_image()) + slices("k=1") +
    define(active := a > 2) + define(copy := active) +
    define(masked := active[a < 4]) +
    define(classified := case_when(copy ~ "active", TRUE ~ "other")) + geom_brain("classified")
  render(g)
  expect_identical(g$get_slice_data("copy")[[1]]$value, c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(g$get_slice_data("masked")[[1]]$value, c(FALSE, FALSE, TRUE, NA))
  expect_equal(as.character(g$get_slice_data("classified")[[1]]$label), rep(c("other", "active"), each = 2))
})

test_that("subsetting a categorical contrast preserves its default legend and levels", {
  g <- ggbrain(images = two_slice_image()) + slices("k=1") +
    define(classified := case_when(a < 3 ~ "Low", TRUE ~ "High")) +
    define(low := classified[classified.label == "Low"]) + geom_brain("low")
  scale <- ggplot2::ggplot_build(render(g)[[1]])$plot$scales$get_scales("fill")
  expect_true(scale$is_discrete())
  expect_identical(scale$get_limits(), c("Low", "High"))
  expect_identical(attr(g$get_slice_data("low")[[1]], "categorical_fill_column"), "label")
})

test_that("ggplot2 operands cannot silently discard a ggb object", {
  g <- ggbrain(images = two_slice_image()) + slices("k=1") + geom_brain("a")
  for (operand in list(ggplot2::theme_bw(), ggplot2::labs(x = "X"), ggplot2::geom_point())) {
    if (getRversion() >= "4.3.0") {
      expect_error(g + operand, "Call render")
    } else {
      expect_error(suppressWarnings(g + operand))
    }
  }
  expect_s3_class(render(g) + ggplot2::theme_bw(), "ggplot")
})

test_that("contrast rewriting preserves NULL slots in calls and masked expressions", {
  sl <- two_slice_image()$get_slices("k=1")
  sl$compute_contrasts(c(back = "rev(c(NULL, a))", masked = "a[is.null(NULL) & a > 2]"))
  expect_equal(sl$slice_data[[1]]$back$value, 4:1)
  expect_equal(sl$slice_data[[1]]$masked$value, c(NA, NA, 3, 4))
})

test_that("a blurred outline retains fixed alpha when replacing layer data", {
  d <- expand.grid(dim1 = 1:6, dim2 = 1:6)
  d$value <- ifelse(d$dim1 %in% 2:5 & d$dim2 %in% 2:4, 1, NA)
  layer <- ggbrain_layer_outline$new(definition = "a", data = d, outline = "red", alpha = .25, blur_edge = .8)
  opacity <- function() ggplot2::ggplot_build(layer$plot())$data[[1]]$alpha
  first <- opacity()
  layer$data <- d
  expect_equal(opacity(), first)
  expect_equal(max(first), .25)
  expect_equal(layer$alpha, .25)
})

test_that("narrow nonconstant ranges keep both endpoints", {
  expect_identical(unname(range_breaks(n = 0, digits = 10)(c(0, 1e-8))), c(0, 1e-8))
  expect_length(range_breaks(n = 0)(c(1, 1)), 1L)
})
