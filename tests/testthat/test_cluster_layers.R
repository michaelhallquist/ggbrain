test_that("ordinary cluster layers preserve panel order, settings and stable labels on rerender", {
  a <- array(0, c(8, 8, 4))
  a[2:4, 2:4, 2] <- 5
  a[5:6, 5:6, 3] <- -4
  a[1, 1, 4] <- 9
  p <- ggbrain() + images(list(a = RNifti::asNifti(a))) +
    define(clusters := cluster_voxels(a)) + slices(cluster_slices("clusters", n = 2), title = "Selected") +
    slices("k = 4", title = "Manual") +
    geom_brain("clusters", mapping = ggplot2::aes(fill = cluster_label), alpha = 0.6) +
    geom_outline("clusters", mapping = ggplot2::aes(colour = cluster_id),
                 colour_scale = ggplot2::scale_colour_manual(values = c("red", "blue", "green")))
  for (run in 1:2) {
    expect_silent(fig <- render(p))
    expect_equal(p$ggb_plot$slices$slice_number, c(2, 3, 4))
    expect_identical(fig[[2]]$labels$title, "Selected")
    expect_identical(fig[[3]]$labels$title, "Manual")
    expect_length(p$ggb_layers, 2)
    expect_length(p$ggb_slices, 2)
    expect_identical(p$ggb_images$get_image_names(), "a")
    for (i in 1:3) {
      built <- ggplot2::ggplot_build(fig[[i]])
      expect_true(all(built$data[[1]]$alpha == 0.6))
      if (i == 1L) expect_equal(nrow(built$data[[2]]), 8L) # 3 x 3 solid crop
      expect_equal(unique(built$data[[2]]$fill), c("red", "blue", "green")[i])
      expect_equal(levels(p$get_slice_data("clusters")[[i]]$cluster_label),
                   c("1: 9 voxels", "2: 4 voxels", "3: 1 voxel"))
    }
  }
})

test_that("different statistics on one explicitly chosen panel keep separate memberships", {
  a <- array(0, c(7, 7, 3))
  a[2:3, 2:3, 2] <- 3
  a[5:6, 5:6, 2] <- -4
  p <- ggbrain() + images(list(a = RNifti::asNifti(a))) +
    define(pos := cluster_voxels(a[a > 0])) + define(neg := cluster_voxels(a[a < 0])) +
    slices("k = 2") + geom_brain("pos") + geom_brain("neg")
  fig <- render(p)
  expect_equal(p$ggb_plot$slices$slice_number, 2)
  pos <- p$get_slice_data("pos")[[1]]$value
  neg <- p$get_slice_data("neg")[[1]]$value
  expect_equal(sum(!is.na(pos)), 4)
  expect_equal(sum(!is.na(neg)), 4)
  expect_false(any(!is.na(pos) & !is.na(neg)))
  expect_error(render(p + slices(cluster_slices("absent"))), "Unknown cluster statistic")
  expect_error(render(p + annotate_crosshairs(stat = "absent")), "Unknown cluster statistic")
  expect_error(render(p + define(clusters := cluster_voxels(absent))), "absent")
})

test_that("fixed fill on a cluster layer renders without rewriting fill mapping", {
  a <- array(0, c(8, 8, 4))
  a[2:4, 2:4, 2] <- 5
  a[5:6, 5:6, 2] <- -4
  p <- ggbrain() + images(list(a = RNifti::asNifti(a))) +
    define(clusters := cluster_voxels(a)) +
    slices("k = 2") +
    geom_brain("clusters", fill = "red")
  expect_silent(fig <- render(p))
  fills <- unique(ggplot2::ggplot_build(fig[[1]])$data[[1]]$fill)
  expect_true("red" %in% fills)
  expect_true(all(fills[!is.na(fills)] == "red"))
})
