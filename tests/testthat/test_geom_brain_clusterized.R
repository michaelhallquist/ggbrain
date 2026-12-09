test_that("geom_brain_clusterized adds categorical cluster layer without altering slices", {
  underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  gg_obj <- ggbrain() +
    images(c(underlay = underlay, overlay = overlay)) +
    slices(c("z=0")) + # explicit slices; clusterized should not add its own
    geom_brain("underlay") +
    geom_brain_clusterized(
      definition = "overlay[abs(overlay) > 3]",
      name = "PE clusters",
      nclusters = 30,
      min_clust_size = 40,
      fill_scale = ggplot2::scale_fill_manual(values = c("1" = "red", "2" = "blue", "3" = "green")),
      show_legend = TRUE,
      cluster_info = c("number", "voxels"),
      nn = 1
    )

  # The signed PE map has five face-connected clusters at this size threshold.
  expect_warning(patch <- gg_obj$render(), regexp = "Only 5 cluster\\(s\\) found")
  expect_s3_class(patch, "ggbrain_patchwork")

  # Ensure slices remain as provided
  expect_equal(length(gg_obj$ggb_plot$slices$coord_input), 1L)

  # Ensure clusterized layer exists with discrete scale
  layers <- gg_obj$ggb_plot$layers
  cl_layers <- Filter(function(l) inherits(l, "ggbrain_layer_brain") && l$name %in% c("clusterized", l$definition), layers)
  expect_true(length(cl_layers) >= 1L)
  cl <- cl_layers[[length(cl_layers)]]
  expect_true(cl$categorical_fill)
  expect_true(is.null(cl$fill_scale) || inherits(cl$fill_scale, "ScaleDiscrete"))
})

test_that("repeated clusterized renders retain the placeholder specification", {
  underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  gg_obj <- ggbrain() +
    images(c(underlay = underlay, overlay = overlay)) +
    slices("z=0") +
    geom_brain("underlay") +
    geom_brain_clusterized(
      definition = "overlay[abs(overlay) > 3]",
      name = "PE clusters",
      nclusters = 4,
      min_clust_size = 40
    )

  specification_names <- vapply(gg_obj$ggb_layers, `[[`, character(1L), "name")
  specification_defs <- vapply(gg_obj$ggb_layers, `[[`, character(1L), "definition")

  gg_obj$render()
  first_render_names <- vapply(gg_obj$ggb_plot$layers, `[[`, character(1L), "name")
  first_cluster_data <- gg_obj$get_cluster_data()

  expect_identical(vapply(gg_obj$ggb_layers, `[[`, character(1L), "name"), specification_names)
  expect_identical(vapply(gg_obj$ggb_layers, `[[`, character(1L), "definition"), specification_defs)

  gg_obj$render()

  expect_identical(vapply(gg_obj$ggb_plot$layers, `[[`, character(1L), "name"), first_render_names)
  expect_equal(gg_obj$get_cluster_data(), first_cluster_data)
  expect_identical(vapply(gg_obj$ggb_layers, `[[`, character(1L), "name"), specification_names)
  expect_identical(vapply(gg_obj$ggb_layers, `[[`, character(1L), "definition"), specification_defs)
})

test_that("geom_brain_clusterized errors if definition image missing", {
  expect_error({
    obj <- ggbrain() +
      images(c(underlay = system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain"))) +
      geom_brain_clusterized(definition = "missing_image") +
      geom_brain("underlay")
    obj$render()
  }, "not found")
})

test_that("clusterized layers with the same default name keep their own masks", {
  values <- array(1, c(4, 4, 3))
  values[1:2, , ] <- -1
  img <- ggbrain_images$new(list(map = RNifti::asNifti(values)))
  pair <- ggbrain() +
    geom_brain_clusterized("map[map > 0]", nclusters = 1) +
    geom_brain_clusterized("map[map < 0]", nclusters = 1)
  p <- ggbrain(images = img, slices = "k=2") + geom_brain("map") + pair
  render(p)

  sources <- vapply(p$ggb_plot$layers, function(layer) layer$source, character(1))
  expect_identical(unname(sources), c("map", "clusterized", "clusterized_2"))
  positive <- p$get_slice_data("clusterized", as_matrix = TRUE)[[1]]
  negative <- p$get_slice_data("clusterized_2", as_matrix = TRUE)[[1]]
  expect_equal(!is.na(positive), values[, , 2] > 0)
  expect_equal(!is.na(negative), values[, , 2] < 0)
})

test_that("geom_brain_clusterized supports alpha and interpolate arguments", {
  values <- array(0, c(6, 6, 3))
  values[2:3, 2:3, 2] <- 4
  values[4:5, 4:5, 2] <- 5
  img <- ggbrain_images$new(list(
    underlay = RNifti::asNifti(array(10, c(6, 6, 3))),
    stat = RNifti::asNifti(values)
  ))

  p <- ggbrain(images = img) +
    slices("k = 2") +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain_clusterized("stat", nclusters = 2, nn = 1, alpha = 0.6, interpolate = TRUE, show_legend = FALSE)

  pw <- render(p)
  panel_gg <- pw[[1L]]
  cluster_gg_layer <- panel_gg$layers[[2L]]
  expect_equal(cluster_gg_layer$aes_params$alpha, 0.6)
  expect_true(isTRUE(cluster_gg_layer$geom_params$interpolate))

  built <- ggplot2::ggplot_build(panel_gg)
  expect_true(all(built$data[[2L]]$alpha == 0.6))

  expect_error(geom_brain_clusterized("stat", alpha = -0.1), ">= 0")
  expect_error(geom_brain_clusterized("stat", alpha = 1.5), "<= 1")
  expect_error(geom_brain_clusterized("stat", interpolate = NA), "missing")
})
