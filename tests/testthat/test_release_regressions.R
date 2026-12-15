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
    mapping <- if (is.null(color)) ggplot2::aes(colour = cluster_id) else ggplot2::aes(group = cluster_id)
    g <- base + define(clusters := cluster_voxels(a)) + slices(cluster_slices("clusters", n = 2)) +
      geom_brain("underlay") + geom_outline("clusters", mapping = mapping, colour = color)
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
  expect_equal(cluster_table(ggbrain(images = img) + define(clusters := cluster_voxels(a)))$com_z, 8.5)
  g <- ggbrain(images = img) + define(clusters := cluster_voxels(a)) +
    slices(cluster_slices("clusters", n = 1)) + geom_brain("a")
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
  expect_s3_class(g + ggplot2::theme_bw(), "ggb")
  for (operand in list(ggplot2::labs(x = "X"), ggplot2::geom_point(),
                       ggplot2::scale_fill_gradient(), ggplot2::coord_flip(), ggplot2::facet_wrap(~ x))) {
    expect_error(g + operand, "Call render")
  }
  expect_error(g + ggplot2::labs(title = "A", fill = "U"), "fill.*layer scales")
  expect_error(g + ggplot2::labs(tag = "A"), "tag")
  expect_error(g + ggplot2::labs(y = "Y"), "slices")
  expect_error(
    g + ggplot2::guides(fill = "none"),
    "Cannot add guides\\(\\) directly.*separate internal scales.*legend\\.position.*show_legend = FALSE.*fill_scale or color_scale"
  )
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
  layer <- ggbrain_layer_outline$new(definition = "a", data = d, colour = "red", alpha = .25, blur_edge = .8)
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
  expect_identical(integer_breaks()(numeric(0)), numeric(0))
  expect_identical(integer_breaks()(c(NA_real_, Inf)), numeric(0))
})

test_that("non-unified and standalone scales resolve reversed, partial, and bisided limits without mutating layer state", {
  img <- two_slice_image(c(1:4, 10, 20, 30, 40))
  base <- ggbrain(images = img) + slices(c("k=1", "k=2"))

  rev_partial <- render(base + geom_brain(
    "a",
    unify_scales = FALSE,
    fill_scale = ggplot2::scale_fill_gradient(transform = "reverse", limits = c(0, NA))
  ))
  b1 <- ggplot2::ggplot_build(rev_partial[[1L]])
  b2 <- ggplot2::ggplot_build(rev_partial[[2L]])
  expect_equal(b1$plot$scales$get_scales("fill")$get_limits(), c(-4, 0))
  expect_equal(b2$plot$scales$get_scales("fill")$get_limits(), c(-40, 0))
  expect_false(any(b1$data[[1L]]$fill %in% c(NA, "transparent", "grey50")))
  expect_false(any(b2$data[[1L]]$fill %in% c(NA, "transparent", "grey50")))

  rev_fn <- render(base + geom_brain(
    "a",
    unify_scales = FALSE,
    fill_scale = ggplot2::scale_fill_gradient(transform = "reverse", limits = function(x) c(0, max(x) + 1))
  ))
  expect_equal(ggplot2::ggplot_build(rev_fn[[1L]])$plot$scales$get_scales("fill")$get_limits(), c(-5, 0))
  expect_equal(ggplot2::ggplot_build(rev_fn[[2L]])$plot$scales$get_scales("fill")$get_limits(), c(-41, 0))

  # Partial straddling limits on bisided scales do not clamp the automatic side
  signed <- two_slice_image(c(-3, -1, 2, 20, -30, -2, 4, 8))
  g_bi <- ggbrain(images = signed) + slices("k=1") + geom_brain("a", limits = c(-10, NA))
  p_bi <- render(g_bi)
  b_bi <- ggplot2::ggplot_build(p_bi[[1L]])
  expect_equal(b_bi$plot$scales$get_scales("fill_ggnewscale_1")$get_limits(), c(-20, 0))
  expect_equal(b_bi$plot$scales$get_scales("fill")$get_limits(), c(0, 20))

  g_asym <- ggbrain(images = signed) + slices("k=1") +
    geom_brain("a", limits = c(-10, NA), fill_scale = scale_fill_bisided(symmetric = FALSE))
  b_asym <- ggplot2::ggplot_build(render(g_asym)[[1L]])
  expect_equal(b_asym$plot$scales$get_scales("fill_ggnewscale_1")$get_limits(), c(-10, 0))
  expect_equal(b_asym$plot$scales$get_scales("fill")$get_limits(), c(0, 20))

  # Standalone bisided layer does not lock stale limits across data replacements
  d_small <- data.frame(dim1 = c(1L, 1L, 2L, 2L), dim2 = c(1L, 2L, 1L, 2L), value = c(-2, -1, 1, 2))
  d_large <- transform(d_small, value = c(-10, -5, 5, 10))
  lay <- ggbrain_layer_brain$new(definition = "a", data = d_small)
  b_small <- ggplot2::ggplot_build(lay$plot())
  expect_equal(b_small$plot$scales$get_scales("fill_ggnewscale_1")$get_limits(), c(-2, -1))
  expect_equal(b_small$plot$scales$get_scales("fill")$get_limits(), c(1, 2))
  lay$data <- d_large
  b_large <- ggplot2::ggplot_build(lay$plot())
  expect_equal(b_large$plot$scales$get_scales("fill_ggnewscale_1")$get_limits(), c(-10, -5))
  expect_equal(b_large$plot$scales$get_scales("fill")$get_limits(), c(5, 10))
})

test_that("logical contrasts, empty panels, NA outline groups, semicolons in strings, and overridden define() work cleanly", {
  vol <- array(0, c(6, 6, 2))
  vol[2:4, 2:4, 1] <- 5
  img <- ggbrain_images$new(list(a = RNifti::asNifti(vol)))

  # Empty outline/fixed-fill panel (slice 2 has no voxels > 3) renders without 'dim1' error
  g_empty_panel <- ggbrain(images = img) +
    slices(c("k=1", "k=2")) +
    geom_outline("a[a > 3]", colour = "red")
  p_empty <- render(g_empty_panel)
  expect_no_error(ggplot2::ggplot_build(p_empty[[1L]]))
  expect_no_error(ggplot2::ggplot_build(p_empty[[2L]]))
  expect_gt(nrow(ggplot2::ggplot_build(p_empty[[1L]])$data[[1L]]), 0L)
  expect_equal(nrow(ggplot2::ggplot_build(p_empty[[2L]])$data[[1L]]), nrow(vol[, , 2]) * ncol(vol[, , 2]))

  # Logical contrasts work directly in geom_outline and geom_brain without treating FALSE as foreground
  g_log_out <- ggbrain(images = img) +
    slices(c("k=1", "k=2")) +
    define(active := a > 3) +
    geom_outline("active", colour = "red")
  d_log_out <- ggplot2::ggplot_build(render(g_log_out)[[1L]])$data[[1L]]
  d_sub_out <- ggplot2::ggplot_build(p_empty[[1L]])$data[[1L]]
  expect_equal(d_log_out[c("x", "y")], d_sub_out[c("x", "y")])

  g_log_fill <- ggbrain(images = img) +
    slices("k=1") +
    geom_brain("a > 3", fill = "red")
  expect_equal(nrow(ggplot2::ggplot_build(render(g_log_fill)[[1L]])$data[[1L]]), 9L)

  # NA group values in geom_outline are not outlined as a phantom region
  atlas_vol <- array(0, c(6, 6, 2))
  atlas_vol[2:3, 2:3, 1] <- 1
  atlas_vol[5:6, 5:6, 1] <- 2
  partial_labs <- data.frame(value = 1L, grp = "Keep", stringsAsFactors = FALSE)
  g_grp <- ggbrain() +
    images(list(atlas = RNifti::asNifti(atlas_vol)), labels = partial_labs) +
    slices("k=1") +
    geom_outline("atlas", mapping = ggplot2::aes(group = grp), colour = "cyan")
  d_grp <- ggplot2::ggplot_build(render(g_grp)[[1L]])$data[[1L]]
  expect_true(all(d_grp$x <= 3 & d_grp$y <= 3))

  # Semicolons inside quoted string literals do not trigger legacy conjunction splitting
  semi_labs <- data.frame(value = 1:2, label = c("Vis;Dor", "Other"), stringsAsFactors = FALSE)
  g_semi <- ggbrain() +
    images(list(atlas = RNifti::asNifti(atlas_vol)), labels = semi_labs) +
    slices("k=1") +
    define(vis := atlas[atlas.label == "Vis;Dor"]) +
    define(cls := case_when(atlas.label == "Vis;Dor" ~ "Target", TRUE ~ "Rest")) +
    geom_brain("vis")
  expect_no_error(render(g_semi))
  expect_equal(sum(g_semi$get_slice_data("vis")[[1L]]$value == 1, na.rm = TRUE), 4L)
  expect_equal(sum(g_semi$get_slice_data("cls")[[1L]]$label == "Target", na.rm = TRUE), 4L)

  # Redefining a contrast with + define() updates its expression and dependents
  base_def <- ggbrain(images = two_slice_image()) +
    slices("k=1") +
    define(d1 := a + 1) +
    define(d2 := d1 * 2) +
    geom_brain("d2")
  updated_def <- base_def + define(d1 := a + 10)
  expect_no_error(render(updated_def))
  expect_equal(updated_def$get_slice_data("d2")[[1L]]$value, 2 * (1:4 + 10))
})
