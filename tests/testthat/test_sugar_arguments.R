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

test_that("slices() supports per-slice title and subtitle vectors for coordinates, montage(), and cluster_slices()", {
  arr <- array(seq_len(64), dim = c(4, 4, 4))
  img <- ggbrain_images$new(images = list(test = RNifti::asNifti(arr)))

  # Explicit coordinate vector with matching title/subtitle vectors and NA omissions
  p_vec <- ggbrain(images = img) +
    slices(
      c(low = "k = 1", mid = "k = 2", high = "k = 4"),
      title = c("Inferior", NA_character_, "Superior"),
      subtitle = c("Sub 1", "Sub 2", NA_character_)
    ) +
    geom_brain("test", show_legend = FALSE)

  expect_identical(names(p_vec$ggb_slices), c("low", "mid", "high"))
  pw_vec <- render(p_vec)
  expect_identical(pw_vec[[1L]]$labels$title, "Inferior")
  expect_identical(pw_vec[[1L]]$labels$subtitle, "Sub 1")
  expect_null(pw_vec[[2L]]$labels$title)
  expect_identical(pw_vec[[2L]]$labels$subtitle, "Sub 2")
  expect_identical(pw_vec[[3L]]$labels$title, "Superior")
  expect_null(pw_vec[[3L]]$labels$subtitle)

  # Mixing scalar title with vector subtitle (and ggbrain_build() parity)
  p_mix <- ggbrain(images = img) +
    slices(c("k = 1", "k = 3"), title = "Shared", subtitle = c("A", "B")) +
    geom_brain("test", show_legend = FALSE)
  b_mix <- ggbrain_build(p_mix)
  expect_identical(b_mix$panels[[1L]]$title, "Shared")
  expect_identical(b_mix$panels[[2L]]$title, "Shared")
  expect_identical(b_mix$panels[[1L]]$subtitle, "A")
  expect_identical(b_mix$panels[[2L]]$subtitle, "B")

  # Works with montage()
  p_mon <- ggbrain(images = img) +
    slices(montage("axial", 3), title = c("S1", "S2", "S3"), subtitle = c("10%", "50%", "90%")) +
    geom_brain("test", show_legend = FALSE)
  pw_mon <- render(p_mon)
  expect_identical(vapply(1:3, function(i) pw_mon[[i]]$labels$title, character(1L)), c("S1", "S2", "S3"))
  expect_identical(vapply(1:3, function(i) pw_mon[[i]]$labels$subtitle, character(1L)), c("10%", "50%", "90%"))

  # Works with cluster_slices() on distinct planes, shared planes, and fewer clusters than n
  cl_arr <- array(0, dim = c(8, 8, 5))
  cl_arr[1:2, 1:2, 1] <- 10 # largest (4 voxels, k = 1)
  cl_arr[6:7, 6:7, 1] <- 8  # 2nd largest (3 voxels? make 3 voxels, shares k = 1)
  cl_arr[7, 7, 1] <- 0
  cl_arr[3:4, 3, 4] <- 6    # 3rd largest (2 voxels, k = 4)
  img_cl <- ggbrain_images$new(images = list(stat = RNifti::asNifti(cl_arr)))

  # Two distinct clusters on k = 1 and k = 4 with matching vector length 2
  p_cl2 <- ggbrain(images = img_cl) +
    define(cl := cluster_voxels(stat, nn = 1)) +
    slices(cluster_slices("cl", n = 3, at = "peak"),
           title = c("Plane 1", "Plane 4"),
           subtitle = c("k = 1", NA_character_)) +
    geom_brain("stat")
  pw_cl2 <- render(p_cl2)
  expect_identical(pw_cl2[[1L]]$labels$title, "Plane 1")
  expect_identical(pw_cl2[[1L]]$labels$subtitle, "k = 1")
  expect_identical(pw_cl2[[2L]]$labels$title, "Plane 4")
  expect_null(pw_cl2[[2L]]$labels$subtitle)

  # Vector matching requested cluster count n = 3 aligns each unique plane to its primary cluster (1 and 3)
  p_cl3 <- ggbrain(images = img_cl) +
    define(cl := cluster_voxels(stat, nn = 1)) +
    slices(cluster_slices("cl", n = 3, at = "peak"),
           title = c("Cluster 1", "Cluster 2", "Cluster 3"),
           subtitle = c("Sub 1", "Sub 2", "Sub 3")) +
    geom_brain("stat")
  pw_cl3 <- render(p_cl3)
  expect_identical(pw_cl3[[1L]]$labels$title, "Cluster 1")
  expect_identical(pw_cl3[[1L]]$labels$subtitle, "Sub 1")
  expect_identical(pw_cl3[[2L]]$labels$title, "Cluster 3")
  expect_identical(pw_cl3[[2L]]$labels$subtitle, "Sub 3")

  # Vector matching requested n = 4 when only 3 clusters exist (warns about fewer clusters, maps primary clusters)
  p_cl4 <- ggbrain(images = img_cl) +
    define(cl := cluster_voxels(stat, nn = 1)) +
    slices(cluster_slices("cl", n = 4, at = "peak"),
           title = c("C1", "C2", "C3", "C4")) +
    geom_brain("stat")
  expect_warning(pw_cl4 <- render(p_cl4), "Only 3 cluster")
  expect_identical(pw_cl4[[1L]]$labels$title, "C1")
  expect_identical(pw_cl4[[2L]]$labels$title, "C3")

  # Validation errors
  expect_error(slices(c("k = 1", "k = 2"), title = c("A", "B", "C")), "length 1 or match the number of slices")
  expect_error(slices(c("k = 1", "k = 2"), subtitle = character(0)))
  expect_error(slices(c("k = 1", "k = 2"), title = NA_character_), "cannot be NA")
  expect_error(slices(c("k = 1", "k = 2"), title = 1:2))
  expect_error(slices(cluster_slices("cl", n = 2), title = c("A", "B", "C")), "at most 2")
  expect_error(
    render(ggbrain(images = img_cl) +
             define(cl := cluster_voxels(stat, nn = 1)) +
             slices(cluster_slices("cl", n = Inf, at = "peak"), title = c("A", "B", "C", "D")) +
             geom_brain("stat")),
    "match the number of resolved slices"
  )
})
