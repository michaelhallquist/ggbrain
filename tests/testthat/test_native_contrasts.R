test_that("named and inline expressions are computed before display interpolation", {
  a <- array(rep(c(1, 4, 2, 5), 6), c(4, 3, 2))
  inputs <- list(a = RNifti::asNifti(a), expected = RNifti::asNifti(a^2),
                 thresholded = RNifti::asNifti(a * (a > 3)))
  p <- ggbrain() + images(inputs) + slices("k=1") +
    define(active := a[a > 3]) + define(squared := a^2) + define(copy := squared) +
    geom_brain("copy") + geom_outline("inline := a^2", outline = "red")

  for (resolution in c(0.5, 1.5)) {
    view <- p + target_resolution(resolution, "linear")
    data <- view$get_slice_data()[[1]]
    expect_equal(data$active$value, data$thresholded$value)
    expect_false(isTRUE(all.equal(data$expected$value, data$a$value^2)))
    for (name in c("squared", "copy", "inline")) {
      expect_equal(data[[name]]$value, data$expected$value)
    }
    expect_equal(view$ggb_plot$slices$slice_matrix[[1]]$inline,
                 view$ggb_plot$slices$slice_matrix[[1]]$expected)
  }
  expect_identical(p$ggb_images$get_image_names(), names(inputs))
})

test_that("thresholds and cluster statistics use the same complete volume", {
  a <- array(1, c(4, 3, 2))
  a[3:4, , 1] <- 4
  a[, , 2] <- 10
  expected <- a
  expected[a <= mean(a)] <- 0
  p <- ggbrain() + images(list(a = RNifti::asNifti(a), expected = RNifti::asNifti(expected))) +
    define(active := a[a > mean(a)]) + geom_brain("a") + geom_brain("active")
  first <- (p + slices("k=1"))$get_slice_data("active")[[1]]
  expect_true(all(is.na(first$value)))
  report <- cluster_table(p, definition = "active")
  expect_equal(report$voxels, 12)
  expect_equal(report$mean_value, 10)

  view <- p + slices(cluster_slices(definition = "active", nclusters = 1, slice_at = "peak", plane = "axial")) +
    target_resolution(0.5, "linear")
  selected <- view$get_slice_data()[[1]]
  expect_equal(selected$active$value, selected$expected$value)
  expect_equal(view$get_cluster_data()$size, report$voxels)
  expect_equal(cluster_table(view, definition = "active"), report)
})

test_that("logical and categorical volumes follow the discrete display grid", {
  a <- array(rep(c(1, 4, 1, 4), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  img$add_contrasts(c(flag = "a > 3.8",
                      cls = "case_when(flag ~ 'high', TRUE ~ 'low')",
                      high = "cls[cls.label == 'high']"))
  sl <- img$get_slices("k=1", target_resolution = 0.5, resample_interpolation = 3L)
  data <- sl$slice_data[[1]]
  expected <- a[round(sl$slice_grid[[1]]$dim1_vox), round(sl$slice_grid[[1]]$dim2_vox), 1] > 3.8
  expect_identical(data$flag$value, as.vector(expected))
  expect_false(identical(data$flag$value, data$a$value > 3.8))
  expect_identical(as.character(data$cls$label), ifelse(as.vector(expected), "high", "low"))
  expect_identical(levels(data$high$label), c("high", "low"))
  expect_identical(!is.na(data$high$value), data$flag$value)
  expect_identical(names(which(attr(sl$as_tibble(), "is_contrast"))), c("flag", "cls", "high"))
})

test_that("atlas subsets retain measurements and distinguish zero from missing", {
  a <- array(rep(1:4, 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(atlas = RNifti::asNifti(a)))
  img$add_labels(atlas = data.frame(value = 1:4, beta = c(0, NA, 2, 5)))
  sl <- img$get_slices("k=1", contrasts = c(beta = "kept.beta", kept = "atlas[atlas < 4]"),
                       target_resolution = 0.5, resample_interpolation = 1L)
  data <- sl$slice_data[[1]]
  expect_equal(data$beta$value, data$kept$beta)
  expect_true(any(data$beta$value == 0, na.rm = TRUE))
  expect_true(all(is.na(data$beta$value[data$atlas$value %in% c(2, 4)])))
  expect_true(isTRUE(attr(data$beta, "measured_statistic")))
})

test_that("cached definitions and unnamed inline expressions have distinct sources", {
  a <- array(rep(c(1, 2, 4, 5), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  img$add_contrasts(c(con = "a[a > 3]"))
  p <- ggbrain(images = img) + slices("k=1") +
    geom_brain("con") + geom_brain("a + 1") + geom_outline("a > 2", outline = "red")
  panel <- p$get_slice_data()[[1]]
  expect_equal(panel$con$value, rep(c(NA, NA, 4, 5), 3))
  expect_equal(cluster_table(p, definition = "con")$voxels, 12)
  expect_equal(panel$con.1$value, panel$a$value + 1)
  expect_equal(panel$con.2$value, panel$a$value > 2)
})
