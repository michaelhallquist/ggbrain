test_that("ggbrain accepts slices in the constructor", {
  arr <- array(1, dim = c(3, 3, 3))
  img <- ggbrain_images$new(images = list(test = RNifti::asNifti(arr)))

  expect_no_error(
    obj <- ggbrain(images = img, slices = c("k=1", "k=3"))
  )
  expect_identical(obj$ggb_images$slices, c("k=1", "k=3"))

  rendered <- obj + geom_brain("test")
  expect_s3_class(rendered$render(), "ggbrain_patchwork")
  expect_identical(rendered$ggb_plot$slices$coord_input, c("k=1", "k=3"))
})

test_that("images applies filters to cloned ggbrain_images objects", {
  arr <- array(0:7, dim = c(2, 2, 2))
  img <- ggbrain_images$new(images = list(test = RNifti::asNifti(arr)))

  filtered <- images(img, filter = "value > 3")
  filtered_values <- filtered$ggb_images$get_images("test")

  expect_equal(sort(unique(c(filtered_values))), c(0, 4:7))
  expect_equal(sum(filtered_values != 0), 4L)
  expect_equal(c(img$get_images("test")), 0:7)
})

test_that("images adds labels to cloned ggbrain_images objects", {
  arr <- array(rep(1:2, 4), dim = c(2, 2, 2))
  img <- ggbrain_images$new(images = list(test = RNifti::asNifti(arr)))
  labels <- data.frame(value = 1:2, label = c("one", "two"))

  labeled_list <- images(img, labels = list(test = labels))
  labeled_df <- images(img, labels = labels)

  list_labels <- labeled_list$ggb_images$get_labels()$test
  df_labels <- labeled_df$ggb_images$get_labels()$test
  expect_equal(list_labels$value, labels$value)
  expect_equal(list_labels$label, labels$label)
  expect_equal(df_labels$value, labels$value)
  expect_equal(df_labels$label, labels$label)
  expect_identical(attr(list_labels, "label_columns"), "label")
  expect_identical(attr(df_labels, "label_columns"), "label")
  expect_length(img$get_labels(), 0L)
})

test_that("slices() supports panel subtitles independently and alongside titles and figure labels", {
  arr <- array(seq_len(27), dim = c(3, 3, 3))
  img <- ggbrain_images$new(images = list(test = RNifti::asNifti(arr)))

  spec <- ggbrain(images = img, bg_color = "white", text_color = "#202830", base_size = 12) +
    slices("k = 1", title = "Inferior", subtitle = "Slice 1") +
    slices("k = 2", subtitle = "Subtitle only") +
    slices("k = 3", title = "Title only",
           theme_custom = ggplot2::theme(plot.subtitle = ggplot2::element_text(hjust = 0))) +
    geom_brain("test", show_legend = FALSE) +
    ggplot2::labs(title = "Figure title", subtitle = "Figure subtitle")

  pw <- render(spec)
  expect_identical(pw[[1L]]$labels$title, "Inferior")
  expect_identical(pw[[1L]]$labels$subtitle, "Slice 1")
  expect_null(pw[[2L]]$labels$title)
  expect_identical(pw[[2L]]$labels$subtitle, "Subtitle only")
  expect_identical(pw[[3L]]$labels$title, "Title only")
  expect_null(pw[[3L]]$labels$subtitle)
  expect_identical(pw$patches$annotation$title, "Figure title")
  expect_identical(pw$patches$annotation$subtitle, "Figure subtitle")

  # Default panel subtitle styling is centered, scaled relative to base_size, and inherits text color
  sub_el <- ggplot2::calc_element("plot.subtitle", pw[[1L]]$theme)
  expect_equal(sub_el$hjust, 0.5)
  expect_equal(sub_el$size, 12 * 0.9)
  expect_identical(sub_el$colour, "#202830")

  # Shared theme and per-slice theme_custom override default plot.subtitle
  styled <- spec + ggplot2::theme(plot.subtitle = ggplot2::element_text(hjust = 1, colour = "firebrick"))
  pw_styled <- render(styled)
  sub1 <- ggplot2::calc_element("plot.subtitle", pw_styled[[1L]]$theme)
  sub3 <- ggplot2::calc_element("plot.subtitle", pw_styled[[3L]]$theme)
  expect_equal(sub1$hjust, 1)
  expect_identical(sub1$colour, "firebrick")
  expect_equal(sub3$hjust, 0)

  # Works with cluster_slices() selectors
  a <- array(0, c(5, 5, 3))
  a[2:3, 2:3, 2] <- 5
  img_c <- ggbrain_images$new(list(stat = RNifti::asNifti(a)))
  p_cl <- ggbrain(images = img_c) +
    define(cl := cluster_voxels(stat, nn = 1)) +
    slices(cluster_slices("cl", n = 1, at = "peak"), title = "Peak", subtitle = "z = 5.0") +
    geom_brain("stat")
  pw_cl <- render(p_cl)
  expect_identical(pw_cl[[1L]]$labels$title, "Peak")
  expect_identical(pw_cl[[1L]]$labels$subtitle, "z = 5.0")

  # Validation
  expect_error(slices("k = 1", subtitle = c("a", "b")))
  expect_error(slices("k = 1", subtitle = 123))
})
