test_that("as_tibble preserves numeric slice numbers", {
  layer_data <- data.frame(
    dim1 = 1L,
    dim2 = 1L,
    value = 1
  )

  slice_df <- data.frame(
    coord_input = c("i=3", "k=7"),
    coord_label = c("x = 3", "z = 7"),
    plane = c("sagittal", "axial"),
    slice_index = 1:2,
    slice_number = c(3L, 7L)
  )
  slice_df$slice_data <- list(
    list(image = layer_data),
    list(image = layer_data)
  )
  slice_df$slice_labels <- list(list(), list())
  slice_df$slice_matrix <- list(
    list(image = matrix(1)),
    list(image = matrix(1))
  )

  slices_obj <- ggbrain_slices$new(slice_df)
  result <- slices_obj$as_tibble()

  expect_identical(result$slice_number, c(3L, 7L))
  expect_type(result$slice_number, "integer")
})

test_that("slice labels combine disconnected pixels by ID and preserve lookup columns", {
  atlas <- array(0L, c(7, 5, 3))
  atlas[1, 1, 1] <- 90001L
  atlas[7, 5, 1] <- 90001L
  atlas[2:4, 2, 1] <- -3L
  atlas[2, 3, 1] <- -3L
  atlas[4, 5, 1] <- 8L
  atlas[6, 1, 2] <- 8L
  atlas[5, 4, ] <- NA_integer_
  lookup <- data.frame(value = c(90001L, -3L), region = factor(c("outer", "inner")),
                       beta = c(-1.5, 2))
  img <- ggbrain_images$new(list(atlas = RNifti::asNifti(atlas)), labels = lookup)
  labels <- img$get_slices(paste0("k=", 1:3), remove_null_space = FALSE,
                           make_square = FALSE)$slice_labels

  expect_identical(labels[[1]]$atlas, data.frame(
    dim1 = c(2.75, 4, 4), dim2 = c(2.25, 5, 3), n = c(4, 1, 2),
    value = c(-3L, 8L, 90001L), slice_index = rep(1L, 3),
    region = lookup$region[c(2, NA, 1)], beta = c(2, NA, -1.5)
  ))
  expect_identical(labels[[2]]$atlas, data.frame(
    dim1 = 6, dim2 = 1, n = 1, value = 8L, slice_index = 2L,
    region = lookup$region[NA_integer_], beta = NA_real_
  ))
  expect_null(labels[[3]]$atlas)
})

test_that("centroids follow each atlas on the cropped, resampled and padded display grid", {
  a <- b <- array(0, c(8, 6, 3))
  a[2:6, 2:5, 1] <- 7
  a[3:4, 3:4, 2] <- 7
  b[6:7, 1:3, 1] <- 2
  b[4:5, 2:4, 2] <- 3
  b[1, 1, 2] <- 2
  img <- ggbrain_images$new(
    list(a = RNifti::asNifti(a), b = RNifti::asNifti(b)),
    labels = list(a = data.frame(value = 7, label = "A"),
                  b = data.frame(value = 2:3, label = c("B", "C")))
  )
  slices <- img$get_slices(c("k=1", "k=2", "j=3"), target_resolution = 0.5)
  for (i in seq_along(slices$slice_matrix)) {
    for (atlas in c("a", "b")) {
      mat <- slices$slice_matrix[[i]][[atlas]]
      actual <- slices$slice_labels[[i]][[atlas]]
      ids <- sort(unique(as.vector(mat)))
      expect_equal(actual$value, ids)
      expect_equal(actual$slice_index, rep(i, length(ids)))
      for (j in seq_along(ids)) {
        pixels <- which(mat == ids[j], arr.ind = TRUE)
        expect_equal(c(actual$dim1[j], actual$dim2[j]), unname(colMeans(pixels)))
        expect_equal(actual$n[j], nrow(pixels))
      }
    }
  }
})

test_that("centroid accumulation skips background and preserves distinct numeric codes", {
  mat <- matrix(c(0, NA_real_, NaN, 2.5, 2.25, 2.5), nrow = 2)
  expect_identical(slice_centroids_cpp(mat, 4L), data.frame(
    dim1 = c(1, 2), dim2 = c(3, 2.5), n = c(1, 2),
    value = c(2.25, 2.5), slice_index = c(4L, 4L)
  ))
  expect_identical(slice_centroids_cpp(mat > 0, 1L)$value, TRUE)
  expect_null(slice_centroids_cpp(matrix(c(FALSE, NA), nrow = 1), 1L))
})
