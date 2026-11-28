test_that("ggbrain_plot$generate_plot() accepts list, ggbrain_layer, and character layer specs", {
  underlay <- RNifti::asNifti(array(seq_len(64), dim = c(4, 4, 4)))
  overlay <- RNifti::asNifti(array(c(rep(0, 32), seq_len(32)), dim = c(4, 4, 4)))

  img_obj <- ggbrain_images$new(list(underlay = underlay, overlay = overlay))
  slc <- img_obj$get_slices("k = 3")
  gp <- ggbrain_plot$new(slice_data = slc)

  # List of specification lists (including fill_scale and omitted definition/source)
  pw_list <- gp$generate_plot(layers = list(
    list(name = "underlay", fill_scale = ggplot2::scale_fill_gradient(low = "black", high = "white"), show_legend = FALSE),
    list(name = "overlay", fill_scale = ggplot2::scale_fill_distiller(palette = "Reds"))
  ))$plot()
  expect_s3_class(pw_list, "ggbrain_patchwork")
  expect_equal(length(pw_list[[1]]$layers), 2L)
  expect_null(gp$layers) # generate_plot() should not overwrite stored $layers

  # List of ggbrain_layer objects without pre-populated $source (and without mutating inputs)
  l_under <- ggbrain_layer_brain$new(name = "bg", definition = "underlay", show_legend = FALSE)
  l_over <- ggbrain_layer_brain$new(definition = "overlay")
  pw_objs <- gp$generate_plot(layers = list(l_under, l_over))$plot()
  expect_s3_class(pw_objs, "ggbrain_patchwork")
  expect_equal(length(pw_objs[[1]]$layers), 2L)
  expect_null(l_under$source)
  expect_null(l_over$source)

  # Single ggbrain_layer object
  pw_single <- gp$generate_plot(layers = l_under)$plot()
  expect_s3_class(pw_single, "ggbrain_patchwork")
  expect_equal(length(pw_single[[1]]$layers), 1L)

  # Character vector when $layers is not yet assigned resolves from slice data
  pw_char <- gp$generate_plot(layers = c("underlay", "overlay"))$plot()
  expect_s3_class(pw_char, "ggbrain_patchwork")
  expect_equal(length(pw_char[[1]]$layers), 2L)

  # Active binding $layers also accepts list of layer specification lists with fill_scale
  gp$layers <- list(
    list(name = "underlay", fill_scale = ggplot2::scale_fill_gradient(low = "grey10", high = "grey90")),
    list(name = "overlay", show_legend = FALSE)
  )
  expect_named(gp$layers, c("underlay", "overlay"))
  expect_s3_class(gp$layers$underlay, "ggbrain_layer_brain")
  expect_s3_class(gp$generate_plot()$plot(), "ggbrain_patchwork")
  pw_sub <- gp$generate_plot(layers = "underlay")$plot()
  expect_s3_class(pw_sub, "ggbrain_patchwork")
  expect_equal(length(pw_sub[[1]]$layers), 1L)

  # add_layers() also normalizes layer specification lists and deduplicates names
  gp$reset_layers()
  gp$add_layers(list(list(name = "underlay", show_legend = FALSE)))
  gp$add_layers(list(list(name = "underlay", fill = "red", show_legend = FALSE)))
  expect_named(gp$layers, c("underlay", "underlay.1"))
  expect_identical(gp$layers[["underlay.1"]]$source, "underlay")
  pw_dup <- gp$generate_plot()$plot()
  expect_s3_class(pw_dup, "ggbrain_patchwork")
  expect_equal(length(pw_dup[[1]]$layers), 2L)

  # Invalid layer inputs raise clear errors
  expect_error(gp$generate_plot(layers = list()), "length >= 1")
  expect_error(gp$generate_plot(layers = list(42)), "Cannot determine how to assign layers")
  expect_error(gp$generate_plot(layers = 123), "Unclear layers input")
})
