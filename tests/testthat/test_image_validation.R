test_that("bundled prediction-error maps, anatomy and atlas share the original grid", {
  files <- c(
    "signed_pe_unthresholded", "signed_pe_ptfce_fwe_p05",
    "absolute_pe_unthresholded", "absolute_pe_ptfce_fwe_p05",
    "mni_template_2009c_pe_grid", "Schaefer_200_7networks_2009c_pe_grid"
  )
  extdata <- system.file("extdata", package = "ggbrain", mustWork = TRUE)
  volumes <- lapply(file.path(extdata, paste0(files, ".nii.gz")), RNifti::readNifti)
  for (i in seq_along(volumes)) {
    img <- volumes[[i]]
    expect_equal(dim(img), c(83, 99, 83), info = files[i])
    expect_equal(as.numeric(RNifti::pixdim(img)), rep(2.3, 3), tolerance = 1e-6, info = files[i])
    expect_equal(RNifti::xform(img), RNifti::xform(volumes[[1]]), info = files[i])
    expect_true(all(is.finite(img)), info = files[i])
  }
  labels <- read.csv(file.path(extdata, "Schaefer_200_7networks_labels.csv"))
  expect_setequal(unique(as.vector(volumes[[6]])), c(0, labels$roi_num))
})

test_that("images with matching dimensions, pixdim, and affine can be combined", {
  underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  # Test combining in a single images() call
  expect_no_error({
    ggb_obj <- images(c(underlay = underlay, overlay = overlay))
  })
  # images() returns a ggb object, access image names via ggb_images

  expect_equal(length(ggb_obj$ggb_images$get_image_names()), 2)

  # Test combining via sequential images() calls (using + operator)
  expect_no_error({
    gg_obj <- ggbrain() +
      images(c(underlay = underlay)) +
      images(c(overlay = overlay))
  })
  expect_equal(length(gg_obj$ggb_images$get_image_names()), 2)
})

test_that("images with matching properties combine correctly with add() method", {
  underlay <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
  absolute_pe <- system.file("extdata", "absolute_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  # Create separate image objects
  img1 <- ggbrain_images$new(c(underlay = underlay))
  img2 <- ggbrain_images$new(c(overlay = overlay))
  img3 <- ggbrain_images$new(c(absolute_pe = absolute_pe))

  # Add them together
  expect_no_error({
    img1$add(img2)
    img1$add(img3)
  })

  expect_equal(length(img1$get_image_names()), 3)
  expect_setequal(img1$get_image_names(), c("underlay", "overlay", "absolute_pe"))
})

test_that("dimension mismatch between images is detected", {
  skip_on_cran()

  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

  # Create a temporary image with different dimensions
  img <- RNifti::readNifti(underlay)
  # Subset to create different dimensions
  small_img <- img[1:50, 1:50, 1:50]

  temp_file <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(temp_file), add = TRUE)
  RNifti::writeNifti(small_img, temp_file)

  expect_error(
    images(c(underlay = underlay, small = temp_file)),
    "dimensions do not match"
  )
})

test_that("dimension mismatch is detected when combining via add() method", {
  skip_on_cran()

  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

  # Create a temporary image with different dimensions
  img <- RNifti::readNifti(underlay)
  small_img <- img[1:50, 1:50, 1:50]

  temp_file <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(temp_file), add = TRUE)
  RNifti::writeNifti(small_img, temp_file)

  img1 <- ggbrain_images$new(c(underlay = underlay))
  img2 <- ggbrain_images$new(c(small = temp_file))

  expect_error(
    img1$add(img2),
    "Dimensions.*do not match"
  )
})

test_that("voxel size (pixdim) mismatch between images is detected", {
  skip_on_cran()

  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

  # Create a temporary image with different voxel sizes
  img <- RNifti::readNifti(underlay)
  # Change the pixdim (voxel sizes)
  RNifti::pixdim(img) <- c(3, 3, 3) # 3mm instead of 2mm

  temp_file <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(temp_file), add = TRUE)
  RNifti::writeNifti(img, temp_file)

  expect_error(
    images(c(underlay = underlay, different_res = temp_file)),
    "Voxel sizes do not match"
  )
})

test_that("voxel size mismatch is detected when combining via add() method", {
  skip_on_cran()

  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

  # Create a temporary image with different voxel sizes
  img <- RNifti::readNifti(underlay)
  RNifti::pixdim(img) <- c(3, 3, 3)

  temp_file <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(temp_file), add = TRUE)
  RNifti::writeNifti(img, temp_file)

  img1 <- ggbrain_images$new(c(underlay = underlay))
  img2 <- ggbrain_images$new(c(different_res = temp_file))

  expect_error(
    img1$add(img2),
    "Voxel sizes.*do not match"
  )
})

test_that("translated affines are rejected on import, addition, and derived images", {
  original <- RNifti::asNifti(array(1, c(4, 5, 6)))
  shifted <- RNifti::asNifti(array(2, c(4, 5, 6)))
  affine <- diag(4)
  affine[1, 4] <- 10
  RNifti::sform(shifted) <- structure(affine, code = 2L)
  paths <- c(original = tempfile(fileext = ".nii"), shifted = tempfile(fileext = ".nii"))
  on.exit(unlink(paths), add = TRUE)
  RNifti::writeNifti(original, paths[[1]])
  RNifti::writeNifti(shifted, paths[[2]])

  expect_error(images(paths), "Affine matrices do not match")
  expect_error(images(paths[1]) + images(paths[2]), "Affine matrices do not match")
  collection <- ggbrain_images$new(paths[1])
  expect_error(collection$add_array_as_image(array(1, c(4, 5, 6)), "bad", shifted),
               "Affine matrices do not match")
  expect_identical(collection$get_image_names(), "original")
})

test_that("empty ggbrain_images object can be added without error", {
  underlay <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")

  img1 <- ggbrain_images$new(c(underlay = underlay))
  empty_img <- ggbrain_images$new()

  # Adding empty object should not error and should return unchanged

  expect_no_error({
    result <- img1$add(empty_img)
  })
  expect_equal(length(img1$get_image_names()), 1)
})

test_that("set_images() mismatch errors do not leak raw stdout", {
  base_img <- RNifti::asNifti(array(1, c(4, 5, 6)))
  diff_dim <- RNifti::asNifti(array(1, c(5, 5, 6)))
  diff_pixdim <- RNifti::asNifti(array(1, c(4, 5, 6)))
  RNifti::pixdim(diff_pixdim) <- c(2, 2, 2)
  diff_affine <- RNifti::asNifti(array(1, c(4, 5, 6)))
  aff <- diag(4)
  aff[1, 4] <- 10
  RNifti::sform(diff_affine) <- structure(aff, code = 2L)

  dim_out <- utils::capture.output(
    expect_error(
      ggbrain_images$new(list(a = base_img, b = diff_dim)),
      "Image dimensions do not match one another.*a: 4x5x6; b: 5x5x6"
    )
  )
  expect_length(dim_out, 0L)

  pixdim_out <- utils::capture.output(
    expect_error(
      ggbrain_images$new(list(a = base_img, b = diff_pixdim)),
      "Voxel sizes do not match between images.*a: \\(1, 1, 1\\); b: \\(2, 2, 2\\)"
    )
  )
  expect_length(pixdim_out, 0L)

  affine_out <- utils::capture.output(
    expect_error(
      ggbrain_images$new(list(a = base_img, b = diff_affine)),
      "Affine matrices do not match between images"
    )
  )
  expect_length(affine_out, 0L)
})

test_that("add_labels() rejects duplicate value keys", {
  atlas <- RNifti::asNifti(array(c(0L, 1L, 2L, 3L), dim = c(2, 2, 2)))
  dup_labels <- data.frame(
    value = c(1L, 1L, 2L),
    label = c("R1a", "R1b", "R2"),
    stringsAsFactors = FALSE
  )

  expect_error(
    ggbrain_images$new(list(atlas = atlas), labels = list(atlas = dup_labels)),
    "Duplicate 'value' entries in labels for image 'atlas': 1"
  )

  img_obj <- ggbrain_images$new(list(atlas = atlas))
  expect_error(
    img_obj$add_labels(atlas = dup_labels),
    "Duplicate 'value' entries in labels for image 'atlas': 1"
  )

  # Multiple NA rows are dropped prior to duplicate checking and should not error
  na_labels <- data.frame(
    value = c(NA_integer_, NA_integer_, 1L, 2L),
    label = c("missing1", "missing2", "R1", "R2"),
    stringsAsFactors = FALSE
  )
  expect_no_error(img_obj$add_labels(atlas = na_labels))
  expect_identical(img_obj$get_labels()$atlas$value, c(1L, 2L))
})
