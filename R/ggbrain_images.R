slice_volume <- function(dat, slice_numbers, plane, drop) {
  if (plane == "sagittal") {
    slc_mat <- aperm(dat[slice_numbers, , , drop = FALSE], c(1, 2, 3))
  } else if (plane == "coronal") {
    slc_mat <- aperm(dat[, slice_numbers, , drop = FALSE], c(2, 1, 3))
  } else if (plane == "axial") {
    slc_mat <- aperm(dat[, , slice_numbers, drop = FALSE], c(3, 1, 2))
  }

  attr(slc_mat, "slice_numbers") <- slice_numbers
  attr(slc_mat, "plane") <- plane

  if (isTRUE(drop) && length(slice_numbers) == 1L) dim(slc_mat) <- dim(slc_mat)[-1L]
  return(slc_mat)
}

# NIfTI spatial units may be unspecified. Treat these as millimetres, as for
# existing images without a unit code. Leave any non-spatial dimensions alone.
nifti_mm_per_unit <- function(image) {
  switch(RNifti::pixunits(image)[1L], m = 1000, um = 0.001, 1)
}

nifti_pixdim_mm <- function(image) {
  spacing <- RNifti::pixdim(image)
  axes <- seq_len(min(3L, length(spacing)))
  spacing[axes] <- spacing[axes] * nifti_mm_per_unit(image)
  spacing
}

nifti_affine_mm <- function(image) {
  affine <- RNifti::xform(image)
  affine[1:3, ] <- affine[1:3, ] * nifti_mm_per_unit(image)
  affine
}

# A float32 spacing can land just above or below a half-pixel after conversion
# to mm. Resolve such ties consistently with round() on the millimetre grid.
resampled_dimensions <- function(extent, resolution) {
  pixels <- extent / resolution
  half <- floor(pixels) + 0.5
  at_half <- abs(pixels - half) <= pixels * 2^-23
  pixels[at_half] <- half[at_half]
  pmax(1L, round(pixels))
}

# Nearest-neighbour resizing uses the source index at the start of each output
# bin (the CImg convention). Continuous methods align the end centres when
# enlarging an axis, but average over equal-width bins when shrinking it.
resample_axis <- function(n, size, method) {
  if (method == 1L) {
    1L + floor((seq_len(size) - 1) * n / size)
  } else if (size < n) {
    0.5 + (seq_len(size) - 0.5) * n / size
  } else {
    seq(1, n, length.out = size)
  }
}

# World axes whose coordinates depend on a different voxel axis.
noncardinal_axes <- function(affine) {
  directions <- affine[1:3, 1:3, drop = FALSE]
  directions <- sweep(directions, 2L, sqrt(colSums(directions^2)), "/")
  diag(directions) <- 0
  rowSums(abs(directions) > 1e-4, na.rm = TRUE) > 0
}

#' @title R6 class for compiling images to render in ggplot
#' @details
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at images().
#' @importFrom RNifti voxelToWorld readNifti niftiHeader
#' @importFrom dplyr bind_rows group_by group_split distinct mutate select n anti_join
#' @importFrom checkmate assert_character assert_file_exists assert_logical assert_subset
#' @importFrom tidyr unnest
#' @importFrom tibble remove_rownames
#' @importFrom tidyselect everything
#' @importFrom imager as.cimg as.pixset split_connected resize
#' @importFrom glue glue
#' @importFrom stats setNames
#' @importFrom R6 R6Class
#' @return a `ggbrain_images` R6 class containing fields related to a set of NIfTI images imported into R
#' @export
ggbrain_images <- R6::R6Class(
  classname = "ggbrain_images",
  private = list(
    pvt_imgs = list(), # image data
    pvt_img_labels = list(), # list of data.frames containing labels for a label image
    pvt_img_names = NULL, # names of images
    pvt_img_volumes = list(), # list of volumes to be read for each image (for now, should be scalar)
    pvt_dims = NULL, # x, y, z extent
    pvt_pixdim = NULL, # voxel sizes in mm (x, y, z)
    pvt_affine = NULL, # 4x4 affine matrix defining voxel-to-world transformation
    pvt_zero_tol = 1e-6, # threshold for what constitutes a non-zero voxel
    pvt_nz_range = NULL, # the range of slices in x, y, and z that contain non-zero voxels
    pvt_slices = NULL, # allows caching of slices for + approach
    pvt_contrasts = NULL, # allows caching of contrasts for + approach

    refresh_image_invariants = function() {
      private$pvt_nz_range <- NULL
      private$pvt_img_names <- names(private$pvt_imgs)
      if (length(private$pvt_img_names) == 0L) private$pvt_img_names <- NULL
      private$pvt_img_volumes <- private$pvt_img_volumes[
        intersect(names(private$pvt_img_volumes), private$pvt_img_names)
      ]
      private$pvt_img_labels <- private$pvt_img_labels[
        intersect(names(private$pvt_img_labels), private$pvt_img_names)
      ]

      if (length(private$pvt_imgs) == 0L) {
        private$pvt_dims <- NULL
        private$pvt_pixdim <- NULL
        private$pvt_affine <- NULL
        return(invisible(NULL))
      }

      reference <- private$pvt_imgs[[1L]]
      private$pvt_dims <- dim(reference)
      private$pvt_pixdim <- nifti_pixdim_mm(reference)
      private$pvt_affine <- nifti_affine_mm(reference)

      invisible(NULL)
    },

    # Coordinate along a cardinal world axis, with the other voxel indices at one.
    axis_world = function(axis, index) {
      private$pvt_affine[axis, 4L] + (index - 1) * private$pvt_affine[axis, axis]
    },

    set_images = function(images = NULL, volumes = NULL) {
      if (is.null(images)) return(NULL) # skip out
      if (is.null(volumes)) volumes <- 1L # just read first volume as default

      # for now, enforce that volumes applies to all elements of images
      checkmate::assert_integerish(volumes, len=1L, lower=1L)

      if (checkmate::test_character(images)) {
        checkmate::assert_file_exists(images)
        if (is.null(names(images))) {
          warning(
            "The images vector does not contain any names. ",
            "This may lead to weird behaviors downstream if 'underlay' and 'overlay' are requested."
          )
          names(images) <- make.unique(basename(images))
        } else if (any(names(images) == "")) {
          which_empty <- names(images) == ""
          names(images)[which_empty] <- make.unique(basename(images[which_empty]))
        }

        img_list <- sapply(images, function(ff) {
          img <- RNifti::readNifti(ff, volumes = volumes)

          # round very small values to zero
          if (!is.null(private$pvt_zero_tol) && private$pvt_zero_tol > 0) {
            img[img > -1 * private$pvt_zero_tol & img < private$pvt_zero_tol] <- 0
          }

          return(img)
        }, simplify = FALSE)
      } else if (checkmate::test_list(images)) {
        checkmate::assert_named(images, type = "unique") # unique names
        sapply(images, function(x) checkmate::assert_class(x, "niftiImage") ) # enforce RNifti objects
        img_list <- images
      } else {
        stop("images must be a character vector of NIfTI file paths or a named list of niftiImage objects.")
      }

      img_dims <- cbind(sapply(img_list, dim), extant=private$pvt_dims) # xyz x images matrix augmented by stored dims
      dim_match <- apply(img_dims, 1, function(row) {
        length(unique(row)) == 1L
      })

      if (!all(dim_match)) {
        dim_details <- paste0(
          colnames(img_dims), ": ",
          apply(img_dims, 2, paste, collapse = "x"),
          collapse = "; "
        )
        stop("Image dimensions do not match one another (", dim_details, ")")
      }

      # Check voxel sizes match (with tolerance for floating-point comparison)
      # For 3D images, pixdim() returns a 3-element vector; for 4D, 4-element
      # We want all spatial dimensions (excluding the first qfac element from the NIfTI header)
      pixdims <- sapply(img_list, nifti_pixdim_mm)
      if (is.vector(pixdims)) {
        pixdims <- matrix(pixdims, ncol = 1, dimnames = list(NULL, names(img_list))) # handle single image case
      }
      if (!is.null(private$pvt_pixdim)) {
        pixdims <- cbind(pixdims, extant = private$pvt_pixdim)
      }
      
      # Only check for matching if we have more than one image/column
      if (ncol(pixdims) > 1) {
        pixdim_tol <- 1e-4 # tolerance for voxel size comparison (in mm)
        pixdim_match <- apply(pixdims, 1, function(row) {
          max(row) - min(row) < pixdim_tol
        })

        if (!all(pixdim_match)) {
          pixdim_details <- paste0(
            colnames(pixdims), ": (",
            apply(round(pixdims, 4), 2, paste, collapse = ", "),
            ")",
            collapse = "; "
          )
          stop(
            "Voxel sizes do not match between images. Images must have the same resolution. ",
            "Voxel sizes (pixdim): ", pixdim_details
          )
        }
      }

      # Check affine matrices match (with tolerance)
      # The affine (sform/xform) defines how voxel coordinates map to world coordinates
      affines <- lapply(img_list, nifti_affine_mm)
      if (!is.null(private$pvt_affine)) {
        affines <- c(affines, list(extant = private$pvt_affine))
      }
      
      # Only check for matching if we have more than one affine
      if (length(affines) > 1) {
        affine_tol <- 1e-4 # tolerance for affine comparison
        ref_affine <- affines[[1]]
        affine_mismatch <- FALSE
        for (i in seq_along(affines)[-1]) {
          if (max(abs(affines[[i]] - ref_affine)) > affine_tol) {
            affine_mismatch <- TRUE
            break
          }
        }

        if (affine_mismatch) {
          format_affine <- function(mat) {
            rows <- apply(round(mat, 4), 1, function(r) paste(sprintf("%8.4f", r), collapse = " "))
            paste0("  ", rows, collapse = "\n")
          }
          affine_details <- paste(
            vapply(names(affines), function(nm) {
              paste0(nm, ":\n", format_affine(affines[[nm]]))
            }, character(1L)),
            collapse = "\n"
          )
          stop(
            "Affine matrices do not match between images. Images must be in the same space/orientation.\n",
            affine_details
          )
        }
      }

      replaced_names <- intersect(names(img_list), names(private$pvt_imgs))
      if (length(replaced_names) > 0L) {
        private$pvt_img_labels[replaced_names] <- NULL
      }
      private$pvt_imgs[names(img_list)] <- img_list
      private$pvt_img_volumes[names(img_list)] <- volumes
      private$refresh_image_invariants()
    }
  ),
  active = list(
    #' @field zero_tol the (positive) numeric value that should be treated as indistinguishable from zero.
    #'   This value is used to set small values in the images to exactly zero for proper masking. Default 1e-6
    zero_tol = function(value) {
      if (missing(value)) {
        private$pvt_zero_tol
      } else {
        checkmate::assert_number(value, lower=0) # force positive number
        private$pvt_zero_tol <- value
        private$refresh_image_invariants()
      }
    },
    #' @field slices a character vector of cached slice specifications to be used in $get_slices()
    slices = function(value) {
      if (missing(value)) {
        private$pvt_slices
      } else {
        checkmate::assert_character(value) # probably need better validation...
        private$pvt_slices <- value
      }
    },
    #' @field contrasts a character vector of cached contrast specifications to be used in $get_slices()
    contrasts = function(value) {
      if (missing(value)) {
        private$pvt_contrasts
      } else {
        checkmate::assert_character(value, names = "unique", null.ok = TRUE)
        private$pvt_contrasts <- value
      }
    }
  ),
  public = list(
    #' @description create ggbrain_images object consisting of one or more NIfTI images
    #' @param images a character vector of file names containing NIfTI images to read
    #' @param volumes the volumes to be read from each element of \code{images}. By default, this is 1, in which case the first volume is
    #'   used, which is appropriate for all 3-D images. For 4-D images, \code{volumes} gives you more flexibility over the volume to display.
    #' @param labels A named list of data.frames mapping integer values in atlas/mask elements of \code{images}
    #'   to categorical labels and/or numeric parcel-level columns. Each data.frame must include a \code{value}
    #'   column. A single data.frame is accepted when only one image is passed.
    #' @param filter A named list of filter expressions to be applied to particular images. The names of the list correspond to the names
    #'   of the \code{images} provided. Each element of the list can either be a character vector denoting a filtering expression
    #'   (e.g., \code{'value < 100'}) or a numeric vector denoting values of the image that should be retained (e.g., \code{c(5, 10, 12)}).
    initialize = function(images = NULL, volumes = NULL, labels = NULL, filter = NULL) {
      private$set_images(images, volumes)
      img_names <- self$get_image_names()
      if (!is.null(labels)) {
        # if user provides a data.frame as label input, this works in the case of a single image, which is assumed to correspond
        if (checkmate::test_data_frame(labels) && length(images) == 1L) {
          labels <- list(labels) %>% setNames(img_names)
        }
        checkmate::assert_list(labels, names = "unique")
        do.call(self$add_labels, labels)
      }

      # apply filters (if any) regardless of whether labels are provided
      if (!is.null(filter)) {
        if (!is.list(filter) && length(img_names) == 1L) {
          filter <- list(filter) %>% setNames(img_names)
        } else {
          checkmate::assert_list(filter, names = "unique")
          checkmate::assert_subset(names(filter), img_names)
        }
        self$filter_images(filter)
      }
    },

    #' @description method to add another ggbrain_images object to this one
    #' @param obj the ggbrain_images object to combine with this one
    add = function(obj) {
      checkmate::assert_class(obj, "ggbrain_images")
      # nothing to add
      if (is.null(obj$get_image_names())) {
        return(self)
      } else if (!is.null(self$get_image_names()) && !identical(obj$dim(), self$dim())) {
        stop(glue::glue("Dimensions of existing object ({paste(self$dim(), collapse=',')})",
                  " do not match object to add ({paste(obj$dim(), collapse=',')})"))
      }

      # Check voxel sizes match when combining objects
      if (!is.null(self$get_image_names()) && !is.null(private$pvt_pixdim)) {
        obj_pixdim <- nifti_pixdim_mm(obj$get_images(drop = FALSE)[[1]])
        pixdim_tol <- 1e-4
        # Ensure same length before comparison (handles 3D vs 4D edge cases)
        min_len <- min(length(obj_pixdim), length(private$pvt_pixdim))
        if (any(abs(obj_pixdim[1:min_len] - private$pvt_pixdim[1:min_len]) > pixdim_tol)) {
          stop(glue::glue("Voxel sizes of existing object ({paste(round(private$pvt_pixdim, 4), collapse=',')})",
                    " do not match object to add ({paste(round(obj_pixdim, 4), collapse=',')})"))
        }
      }

      # Check affine matrices match when combining objects
      if (!is.null(self$get_image_names()) && !is.null(private$pvt_affine)) {
        obj_affine <- nifti_affine_mm(obj$get_images(drop = FALSE)[[1]])
        affine_tol <- 1e-4
        if (max(abs(obj_affine - private$pvt_affine)) > affine_tol) {
          stop("Affine matrices do not match between existing object and object to add. ",
               "Images must be in the same space/orientation.")
        }
      }

      if (!identical(obj$zero_tol, self$zero_tol)) {
        new_tol <- min(obj$zero_tol, self$zero_tol)
        message(glue::glue("Using lesser of zero tolerances ({new_tol}) in combined object"))
        self$zero_tol <- new_tol
      }

      # add any slice and contrast specifications from other object
      self$add_slices(obj$slices)
      self$add_contrasts(obj$contrasts)

      # get image list (list of Niftis) of object to be added
      self$add_images(obj$get_images(drop=FALSE))

      # use do.call to build a named ... list of arguments
      do.call(self$add_labels, obj$get_labels())

      # pvt_img_labels = list(), # list of data.frames containing labels for a label image
      return(self)
    },

    #' @description add a lookup table data.frame that connects an integer-valued image with categorical labels and/or numeric ROI data
    #' @param ... named arguments containing data.frame objects for each image to be annotated. The argument name should
    #'   match the image name and each data.frame must contain a \code{value} column matching integer codes in the image,
    #'   alongside any categorical label columns (character/factor) or numeric parcel-level columns.
    #' @details
    #'
    #'   As a result of $add_labels, the $get_slices method joins the supplied table onto each slice by \code{value},
    #'   making both categorical labels and numeric ROI columns available for aesthetic mapping and contrast expressions.
    #'   In addition, \code{slice_labels} records region centers of mass joined with the lookup table for each slice.
    add_labels = function(...) {
      label_args <- list(...)

      # return unchanged object if no input labels found
      if (is.null(label_args) || length(label_args) == 0L) return(self)
      label_names <- names(label_args)
      if (is.null(label_names) || any(label_names == "")) {
        stop("All arguments must be named, with the name referring to the image to be labeled.")
      }

      # all label arguments must match an image name
      checkmate::assert_subset(label_names, private$pvt_img_names)
      sapply(label_args, function(x) checkmate::assert_data_frame(x) )
      sapply(label_args, function(x) checkmate::assert_subset("value", names(x)))

      for (x in seq_along(label_args)) {
        cur_vals <- private$pvt_img_labels[[ label_names[x] ]]
        if (!is.null(cur_vals)) {
          message(glue::glue("Image {label_names[x]} has labels, which will replaced"))
        }

        # A row without an atlas ID cannot annotate a parcel. Drop it before any
        # joins (including center-of-mass and fallback label lookups).
        label_args[[x]] <- dplyr::filter(label_args[[x]], !is.na(value))

        # Each atlas code must map to a single row to avoid many-to-many joins in get_slices().
        dup_vals <- unique(label_args[[x]]$value[duplicated(label_args[[x]]$value)])
        if (length(dup_vals) > 0L) {
          shown <- paste(dup_vals[seq_len(min(length(dup_vals), 10L))], collapse = ", ")
          extra <- if (length(dup_vals) > 10L) sprintf(" (and %d more)", length(dup_vals) - 10L) else ""
          stop(sprintf(
            "Duplicate 'value' entries in labels for image '%s': %s%s. Each atlas value must map to a single row.",
            label_names[x], shown, extra
          ), call. = FALSE)
        }

        # encode categorical label columns and all joined table columns separately
        cat_cols <- vapply(label_args[[x]], function(v) inherits(v, c("character", "ordered", "factor")), logical(1L))
        label_cols <- names(label_args[[x]])[cat_cols]
        table_cols <- setdiff(names(label_args[[x]]), c("value", "dim1", "dim2", "image"))
        attr(label_args[[x]], "label_columns") <- if (length(label_cols) > 0L) label_cols else NULL
        attr(label_args[[x]], "table_columns") <- if (length(table_cols) > 0L) table_cols else NULL

        private$pvt_img_labels[[ label_names[x] ]] <- label_args[[x]]
      }

      return(self)
    },

    #' @description add one or more images to this ggbrain_images object
    #' @param images a character vector of file names containing NIfTI images to read
    #' @param volumes a number indicating the volume within the \code{images} to read. At present, this must
    #'   be a single number -- perhaps in the future, it could be a vector so that many timepoints in a 4-D image could
    #'   be displayed.
    add_images = function(images = NULL, volumes=NULL) {
      private$set_images(images, volumes)
      return(self)
    },

    #' @description add an in-memory array as a new image

    #' @param arr A 3D array to add as an image
    #' @param name The name for this image
    #' @param reference Optional reference NIfTI image for header information. If NULL, uses the first
    #'   existing image in the object as reference.
    #' @details This is useful for adding computed/derived images (like cluster masks) without writing
    #'   to disk. The array dimensions must match existing images.
    add_array_as_image = function(arr, name, reference = NULL) {
      checkmate::assert_string(name)
      checkmate::assert_array(arr, d = 3L)
      if (!is.null(private$pvt_dims) && !identical(dim(arr), private$pvt_dims)) {
        stop(glue::glue(
          "Array dimensions {paste(dim(arr), collapse='x')} do not match existing images {paste(private$pvt_dims, collapse='x')}"
        ))
      }
      if (is.null(reference)) {
        if (length(private$pvt_imgs) == 0L) {
          stop("No reference image available. Either add images first or provide a reference.")
        }
        reference <- private$pvt_imgs[[1L]]
      }

      nii_img <- RNifti::asNifti(arr, reference = reference)
      private$set_images(setNames(list(nii_img), name))
      return(self)
    },

    #' @description filters an image based on an expression such as a subsetting operation
    #' @param filter a character string or numeric vector of the filter to apply
    #' @details if expr is a numeric vector, only values in this set will be retained. If a character
    #'   string expression is used, it should use the variable name \code{'value'} to refer to the numeric
    #'   values to be filtered, such as \code{'value > 10'}.
    filter_images = function(filter = NULL) {
      checkmate::assert_named(filter, type="unique")
      if (checkmate::test_character(filter) || checkmate::test_numeric(filter)) {
        filter <- as.list(filter)
      }
      checkmate::assert_list(filter, names = "unique")
      checkmate::assert_subset(names(filter), private$pvt_img_names)

      for (ii in seq_along(filter)) {
        img_name <- names(filter)[ii]

        # image to modify
        value <- private$pvt_imgs[[img_name]]

        # A character vector denotes multiple expressions; a numeric vector is one value set.
        if (checkmate::test_list(filter[[ii]])) {
          f_ii <- filter[[ii]]
        } else if (checkmate::test_character(filter[[ii]])) {
          f_ii <- as.list(filter[[ii]])
        } else if (checkmate::test_numeric(filter[[ii]])) {
          f_ii <- list(filter[[ii]])
        } else {
          stop("Each image filter must be a character expression, numeric vector, or list of filters.")
        }

        # each image can have multiple filters
        for (jj in seq_along(f_ii)) {
          expr <- f_ii[[jj]]

          if (checkmate::test_character(expr)) {
            checkmate::assert_string(expr)
            keep <- eval(parse(text = expr), envir = list(value = value))
            checkmate::assert_logical(keep, len = length(value))
            value[is.na(keep) | !keep] <- 0
          } else if (checkmate::test_numeric(expr)) {
            value[!value %in% expr] <- 0
          } else {
            stop("Each image filter must be a character expression or numeric vector.")
          }
        }
        private$pvt_imgs[[img_name]] <- value
        # A later filter can fail after this image has already changed.
        private$pvt_nz_range <- NULL
      }

      return(self)
    },

    #' @description return the 3D dimensions of the images contained in this object
    dim = function() {
      private$pvt_dims
    },

    #' @description return the names of the images contained in this object
    get_image_names = function() {
      private$pvt_img_names
    },

    #' @description return the RNifti objects of one or more images contained in this object
    #' @param img_names The names of images to return. Use \code{$get_image_names()} if you're uncertain
    #'   about what is available.
    #' @param drop If TRUE, a single image is returned as an RNifti object, rather than a single-element list
    #'   containing that object.
    get_images = function(img_names = NULL, drop = TRUE) {
      checkmate::assert_logical(drop, len=1L)
      if (is.null(img_names)) {
        ret <- private$pvt_imgs
      } else {
        checkmate::assert_subset(img_names, private$pvt_img_names)
        ret <- private$pvt_imgs[img_names]
      }

      if (length(ret) == 1L && isTRUE(drop)) {
        ret <- ret[[1L]] # unlist
      }

      return(ret)
    },

    #' @description return the NIfTI headers for one or more images contained in this object
    #' @param img_names The names of images whose header are returned. Use \code{$get_image_names()} if you're uncertain
    #'   about what is available.
    #' @param drop If TRUE, a single header is returned as an niftiHeader object, rather than a single-element list
    #'   containing that object.
    get_headers = function(img_names = NULL, drop = TRUE) {
      checkmate::assert_logical(drop, len=1L)
      if (is.null(img_names)) {
        ret <- private$pvt_imgs
      } else {
        checkmate::assert_subset(img_names, private$pvt_img_names)
        ret <- private$pvt_imgs[img_names]
      }

      ret <- sapply(ret, RNifti::niftiHeader, simplify=FALSE)

      if (length(ret) == 1L && isTRUE(drop)) {
        ret <- ret[[1L]] # unlist
      }

      return(ret)
    },

    #' @description method for removing one or more images from the ggbrain_images object
    #' @param img_names names of images to remove from object
    remove_images = function(img_names) {
      checkmate::assert_character(img_names)
      good_imgs <- intersect(private$pvt_img_names, img_names)
      bad_imgs <- setdiff(img_names, private$pvt_img_names)

      if (length(good_imgs) > 0L) {
        message(glue::glue("Removing images: {paste(good_imgs, collapse=', ')}"))
        private$pvt_imgs[good_imgs] <- NULL
        private$refresh_image_invariants()
      }

      if (length(bad_imgs) > 0L) {
        warning(glue::glue("Could not find these images to remove: {paste(bad_imgs, collapse=', ')}"))
      }

      return(self)
    },

    #' @description winsorize the tails of a set of images to pull in extreme values
    #' @param img_names The names of images in the ggbrain_images object to be winsorized
    #' @param quantiles The lower and upper quantiles used to define the thresholds for winsorizing.
    winsorize_images = function(img_names, quantiles = c(.001, .999)) {
      checkmate::assert_numeric(quantiles, lower = 0, upper = 1, len = 2)
      stopifnot(quantiles[1] < quantiles[2])
      checkmate::assert_character(img_names)
      checkmate::assert_subset(img_names, private$pvt_img_names)
      private$pvt_imgs[img_names] <- lapply(private$pvt_imgs[img_names], function(img) {
        valid <- is.finite(img) & abs(img) > private$pvt_zero_tol
        if (!any(valid)) return(img)

        vals <- img[valid]
        if (quantiles[1] > 0) {
          lthresh <- quantile(vals, quantiles[1], na.rm = TRUE)
          img[valid & img < lthresh] <- lthresh
        }

        if (quantiles[2] < 1) {
          uthresh <- quantile(vals, quantiles[2], na.rm = TRUE)
          img[valid & img > uthresh] <- uthresh
        }

        return(img)
      })
      private$refresh_image_invariants()
      return(self)
    },

    #' @description method to set values less than \code{threshold} to NA
    #' @param img_names The names of images in the ggbrain_images object whose values should be set to NA
    #' @param threshold The threshold value whose absolute value used to determine which voxels to set to NA.
    #'   If \code{NULL}, use the pvt_zero_tol field (default 1e-6).
    na_images = function(img_names, threshold = NULL) {
      if (is.null(img_names) || length(img_names) == 0L) return(self) #nothing to do
      checkmate::assert_character(img_names)
      checkmate::assert_subset(img_names, private$pvt_img_names)
      if (is.null(threshold)) {
        threshold <- private$pvt_zero_tol
      }

      private$pvt_imgs[img_names] <- lapply(private$pvt_imgs[img_names], function(img) {
        img[abs(img) < threshold] <- NA
        return(img)
      })

      private$refresh_image_invariants()
      return(self)
    },

    #' @description print a summary of the ggbrain_images object
    summary = function() {
      cat("\nImage dimensions:\n")
      print(private$pvt_dims)
      cat("\nImages in object:\n")
      print(private$pvt_imgs)
    },

    #' @description return the indices of non-zero voxels
    #' @param img_names The names of images in the ggbrain_images object whose non-zero indices should be looked up
    #' @details Note that this function looks for non-zero voxels in any of the images specified by \code{img_names}.
    get_nz_indices = function(img_names = NULL) {
      # Only the union across all images is shared with percentage slice lookup.
      all_images <- is.null(img_names)
      if (all_images) {
        if (!is.null(private$pvt_nz_range)) return(private$pvt_nz_range)
        img_names <- private$pvt_img_names
      } else {
        checkmate::assert_subset(img_names, private$pvt_img_names)
      }

      # find voxels in each image that are different from zero
      img_nz <- lapply(private$pvt_imgs[img_names], function(img) {
        abs(img) > private$pvt_zero_tol
      })

      img_any <- Reduce("|", img_nz)
      nz_pos <- which(img_any, arr.ind = TRUE)
      bounds <- if (nrow(nz_pos) == 0L) {
        lapply(private$pvt_dims, function(n) c(1L, n))
      } else {
        lapply(1:3, function(j) range(nz_pos[, j]))
      }
      names(bounds) <- c("i", "j", "k")
      if (all_images) private$pvt_nz_range <- bounds
      bounds
    },

    #' @description adds one or more slices to the cached slices that will be retrieved by
    #'   $get_slices() when no \code{slices} argument is passed.
    #' @param slices a character vector containing one or more slices to be extracted by \code{$get_slices}.
    #'   Uses the syntax `"<xyz>=<number>"`. Example: `c("x=10", "y=50%")`
    add_slices = function(slices = NULL) {
      if (!is.null(slices)) {
        checkmate::assert_character(slices)
        private$pvt_slices <- c(private$pvt_slices, slices)
      }
      return(self)
    },

    #' @description adds one or more contrasts to the cached contrasts that will be retrieved by
    #'   $get_slices() when no \code{contrasts} argument is passed.
    #' @param contrasts a character vector containing one or more contrasts to be extracted by \code{$get_slices}.
    #'   Uses the syntax `"<img_name>[subset_expression] + <img_name>"`.
    add_contrasts = function(contrasts = NULL) {
      if (!is.null(contrasts)) {
        checkmate::assert_character(contrasts)
        private$pvt_contrasts <- merge_contrast_definitions(private$pvt_contrasts, contrasts)
      }
      return(self)
    },

    #' @description remove all cached slice settings
    reset_slices = function() {
      private$pvt_slices <- NULL
      return(self)
    },

    #' @description get slice data for one or more slices based on their coordinates
    #' @param slices a vector of slice positions
    #' @param img_names a character vector of images contained in the ggbrain_images object to be sliced
    #' @param contrasts a named character vector of contrasts evaluated on the native volume grid before slicing
    #' @param fill_labels if TRUE, the numeric value of the image will be used for any value that does not
    #'   have a corresponding label in the labels data.frame. Default: FALSE
    #' @param make_square If TRUE, center all slices on a common grid using the maximum height and width.
    #' @param remove_null_space If TRUE, trim empty outer rows and columns to the bounding box of the visible data.
    #' @param target_resolution Optional target voxel size in mm for resampling slices. If provided, slices
    #'   will be resampled to this resolution using the specified interpolation method.
    #' @param categorical_images Additional image names to resample with nearest-neighbor interpolation, such as cluster IDs.
    #' @param volume_callback Optional function receiving the named native volumes before slicing.
    #' @param opacity_images Image names whose unmasked values should be retained for opacity mappings.
    #' @param resample_interpolation Integer specifying the interpolation method for imager::resize.
    #'   1=nearest, 3=linear, 5=cubic (default), 6=lanczos.
    #' @details This function always returns a data.frame where each row represents a slice requested
    #'   by the user. The $slice_data element is a list-column where each element is itself a list
    #'   of slice data for a given layer/image (e.g., underlay or overlay) . The $slice_matrix
    #'   is a list-column where each element is a list of 2-D matrices, one per layer/image.
    #'  @return a ggbrain_slices object containing the requested slices and contrasts
    get_slices = function(slices = NULL, img_names = NULL, contrasts = NULL, fill_labels = FALSE,
      make_square = TRUE, remove_null_space = TRUE, target_resolution = NULL, resample_interpolation = 5L,
      categorical_images = character(0), opacity_images = character(0), volume_callback = NULL) {

      if (is.null(slices)) {
        if (!is.null(private$pvt_slices)) {
          slices <- private$pvt_slices # use cached slice settings
        } else {
          stop("No slices have been provided and none are in the $slices field. Cannot determine what to extract.")
        }
      }

      checkmate::assert_character(contrasts, names = "unique", null.ok = TRUE)
      if (!is.null(private$pvt_contrasts)) {
        contrasts <- merge_contrast_definitions(private$pvt_contrasts, contrasts)
      }

      all_img_names <- self$get_image_names()
      if (!is.null(img_names)) {
        checkmate::assert_subset(img_names, all_img_names)
      } else {
        img_names <- all_img_names # all in the set
      }
      checkmate::assert_character(contrasts, names="unique", null.ok = TRUE)
      checkmate::assert_logical(make_square, len=1L)
      checkmate::assert_logical(remove_null_space, len = 1L)
      checkmate::assert_number(target_resolution, lower = 1e-4, finite = TRUE, null.ok = TRUE)
      checkmate::assert_integerish(resample_interpolation, lower = 1L, upper = 6L, len = 1L)

      checkmate::assert_subset(categorical_images, all_img_names)
      checkmate::assert_subset(opacity_images, union(all_img_names, names(contrasts)))

      input_img_names <- img_names
      overlap <- character()
      # Keep derived volumes local to this extraction. Avoid NIfTI conversion,
      # which can lose logical type, missing measurements or numeric precision.
      volumes <- private$pvt_imgs[img_names]
      labels <- private$pvt_img_labels
      measured <- logical_masks <- discrete_contrasts <- character()
      category_levels <- list()
      if (length(contrasts)) {
        overlap <- intersect(names(contrasts), img_names)
        if (length(overlap)) warning("Contrasts overwrite input images: ", paste(overlap, collapse = ", "))
        evaluate <- volume_evaluator(self, contrasts, allow_categories = TRUE)
        for (nm in names(contrasts)) {
          result <- evaluate(nm)
          category_levels[[nm]] <- result$levels
          values <- result$values
          if (is.numeric(values) && any(!is.finite(values))) values[!is.finite(values)] <- NA_real_
          volumes[[nm]] <- values
          labels[[nm]] <- result$labels
          if (result$measured) measured <- c(measured, nm)
          if (result$discrete) discrete_contrasts <- c(discrete_contrasts, nm)
          if (is.logical(result$values)) logical_masks <- c(logical_masks, nm)
        }
        # Release cached input arrays and lookup columns before display resampling.
        evaluate <- result <- values <- NULL
        img_names <- names(volumes)
        categorical_images <- union(categorical_images, union(logical_masks, discrete_contrasts))
      }
      if (!is.null(volume_callback)) volume_callback(volumes)
      label_imgs <- intersect(img_names, names(labels))

      slice_df <- self$lookup_slices(slices)
      coords <- slice_df %>%
        group_by(slice_index) %>%
        group_split()

      slc <- lapply(coords, function(slc) {
        lapply(volumes, slice_volume, slc$slice_number, slc$plane, drop = TRUE)
      })

      volumes <- NULL

      # track how voxel indices map onto display coordinates for each slice
      slice_maps <- lapply(slc, function(ilist) {
        m <- ilist[[1]]
        list(row_idx = seq_len(nrow(m)), col_idx = seq_len(ncol(m)))
      })

      # remove blank space from matrices if requested (this must come before making the slices square)
      if (isTRUE(remove_null_space)) {
        # Crop using pre-contrast input images so contrasts that are nonzero in
        # background air (e.g., case_when(..., TRUE ~ "other") or a + 1) do not defeat cropping.
        crop_inputs <- if (length(overlap)) private$pvt_imgs[input_img_names] else NULL
        for (si in seq_along(slc)) {
          ilist <- slc[[si]]
          crop_list <- if (is.null(crop_inputs)) {
            ilist[input_img_names]
          } else {
            lapply(crop_inputs, slice_volume, coords[[si]]$slice_number, coords[[si]]$plane, drop = TRUE)
          }
          img_nz <- lapply(flatten_list_once(crop_list), function(img) {
            abs(img) > private$pvt_zero_tol
          })

          img_any <- Reduce("|", img_nz)
          # An empty slice has no bounding box. Keep its native grid.
          if (!any(img_any, na.rm = TRUE)) next
          rows <- which(rowSums(img_any, na.rm = TRUE) > 0L)
          cols <- which(colSums(img_any, na.rm = TRUE) > 0L)
          good_rows <- seq.int(min(rows), max(rows))
          good_cols <- seq.int(min(cols), max(cols))

          slc[[si]] <- lapply(ilist, function(mat) {
            mat[good_rows, good_cols, drop = FALSE]
          })

          slice_maps[[si]]$row_idx <- slice_maps[[si]]$row_idx[good_rows]
          slice_maps[[si]]$col_idx <- slice_maps[[si]]$col_idx[good_cols]
        }
      }

      # Opacity images use the same display grid and retain valid zero values.
      opacity_slices <- lapply(slc, `[`, intersect(opacity_images, img_names))

      # Save the cropped voxel extent before resizing and padding the display grid.
      for (si in seq_along(slice_maps)) {
        axes <- switch(slice_df$plane[si], sagittal = 2:3, coronal = c(1L, 3L), axial = 1:2)
        smap <- slice_maps[[si]]
        slice_maps[[si]]$voxel_bounds <- list(range(smap$row_idx), range(smap$col_idx))
        slice_maps[[si]]$pixel_spacing <- private$pvt_pixdim[axes]
      }

      # Resample slices to target resolution if requested (both upsampling and downsampling supported)
      if (!is.null(target_resolution)) {
        discrete_images <- union(label_imgs, categorical_images)
        for (si in seq_along(slc)) {
          source_dims <- dim(slc[[si]][[1L]])
          spacing <- slice_maps[[si]]$pixel_spacing
          target_dims <- resampled_dimensions(source_dims * spacing, target_resolution)
          if (all(source_dims == target_dims)) next

          slice_maps[[si]]$pixel_spacing <- spacing * source_dims / target_dims
          target_x <- target_dims[1L]
          target_y <- target_dims[2L]
          smap <- slice_maps[[si]]
          x_grid <- resample_axis(source_dims[1L], target_x, resample_interpolation)
          y_grid <- resample_axis(source_dims[2L], target_y, resample_interpolation)
          slice_maps[[si]]$row_idx <- smap$row_idx[1L] + (x_grid - 1)
          slice_maps[[si]]$col_idx <- smap$col_idx[1L] + (y_grid - 1)
          nearest_x <- floor(x_grid + 0.5)
          nearest_y <- floor(y_grid + 0.5)

          resize_matrix <- function(mat, method) {
            # Explicit dimensions ensure imager uses the requested interpolation method.
            resized <- imager::resize(imager::as.cimg(mat), size_x = target_x,
                                      size_y = target_y, interpolation_type = method)
            matrix(resized, nrow = target_x, ncol = target_y)
          }

          resize_slice <- function(mat, method, preserve_zeros = FALSE) {
            if (method == 1L) return(mat[nearest_x, nearest_y, drop = FALSE])

            finite <- is.finite(mat)
            valid <- finite & (preserve_zeros | abs(mat) > private$pvt_zero_tol)
            outside_val <- if (preserve_zeros) NA_real_ else 0
            if (!any(valid)) return(matrix(outside_val, nrow = target_x, ncol = target_y))

            mat[!valid] <- 0
            result <- resize_matrix(mat, method)
            if (!all(valid)) {
              w_lin <- resize_matrix(1 * valid, 3L)
              inside <- w_lin >= 0.5
              if (method == 3L) {
                # Normalize by the bilinear support so zero/missing background does not pull values toward zero.
                ok <- inside & w_lin > sqrt(.Machine$double.eps)
                result[ok] <- result[ok] / w_lin[ok]
                result[!ok] <- outside_val
              } else {
                # Keep higher-order interpolation in the strict interior, and fall back to
                # non-ringing support-normalized bilinear interpolation where the stencil touches background.
                w_hi <- resize_matrix(1 * valid, method)
                boundary <- inside & (w_lin < 1 - 1e-6 | abs(w_hi - 1) > 1e-4)
                if (any(boundary)) {
                  res_lin <- resize_matrix(mat, 3L)
                  ok_b <- boundary & w_lin > sqrt(.Machine$double.eps)
                  result[ok_b] <- res_lin[ok_b] / w_lin[ok_b]
                  result[boundary & !ok_b] <- outside_val
                }
                result[!inside] <- outside_val
              }
            }

            # Higher-order interpolation can overshoot bounds on a [0, 1] opacity image.
            if (preserve_zeros && any(valid)) {
              bounds <- range(mat[valid])
              result[] <- pmin(bounds[2L], pmax(bounds[1L], result))
            }
            result
          }

          ilist <- slc[[si]]
          methods <- setNames(ifelse(names(ilist) %in% discrete_images, 1L, resample_interpolation), names(ilist))
          slc[[si]] <- Map(resize_slice, ilist, methods, names(ilist) %in% measured)
          opacity_slices[[si]] <- Map(resize_slice, opacity_slices[[si]], methods[names(opacity_slices[[si]])],
                                     MoreArgs = list(preserve_zeros = TRUE))
        }
      }

      # whether to make all images have the same square dimensions
      if (isTRUE(make_square)) {
        slc_dims <- sapply(flatten_list_once(slc), dim)
        square_dims <- apply(slc_dims, 1, max)

        pad_to_square <- function(idx, out_len) {
          d_diff <- out_len - length(idx)
          d_off <- if (d_diff > 1L) round(d_diff / 2) else 0L
          out <- rep(NA_integer_, out_len)
          out[seq_along(idx) + d_off] <- idx
          out
        }

        # for each slice and image within slice, center the matrix in the target output dims
        for (si in seq_along(slc)) {
          slc[[si]] <- lapply(slc[[si]], function(mat) {
            default_val <- if (is.logical(mat)) NA else NA_real_
            center_matrix(square_dims, mat, default_value = default_val, drop_zeros = FALSE)
          })
          opacity_slices[[si]] <- lapply(opacity_slices[[si]], function(mat) {
            default_val <- if (is.logical(mat)) NA else NA_real_
            center_matrix(square_dims, mat, default_value = default_val, drop_zeros = FALSE)
          })

          slice_maps[[si]]$row_idx <- pad_to_square(slice_maps[[si]]$row_idx, square_dims[1])
          slice_maps[[si]]$col_idx <- pad_to_square(slice_maps[[si]]$col_idx, square_dims[2])
        }
      }

      # look up labels for each slice
      if (length(label_imgs)) {

        # Compute centroids in display coordinates after cropping, resizing and padding.
        com_stats <- lapply(seq_along(slc), function(i) {
          lapply(slc[[i]][label_imgs], slice_centroids_cpp, slice_index = i)
        })
      } else {
        com_stats <- NULL
        label_imgs <- NULL
      }

      # FALSE and measured zeros are data. Only intensity images mask zero.
      intensity <- setdiff(img_names, c(measured, logical_masks))
      slc <- lapply(slc, function(panel) {
        panel[intensity] <- lapply(panel[intensity], function(mat) {
          mat[!is.na(mat) & abs(mat) < private$pvt_zero_tol] <- NA_real_
          mat
        })
        panel
      })

      # create a list of image data.frames for each slice
      slc_nestlist <- lapply(slc, function(dd) {
        # each element of dd is a square matrix for a given image
        sapply(names(dd), function(lname) {
          #df <- reshape2::melt(dd[[lname]], varnames = c("dim1", "dim2"))
          df <- mat2df(dd[[lname]]) # use internal melt, which is faster
          if (lname %in% logical_masks) df$value <- as.logical(df$value)
          if (lname %in% measured) attr(df, "measured_statistic") <- TRUE
          df$image <- lname
          return(df)
        }, USE.NAMES = TRUE, simplify = FALSE)
      })

      # generate a labeled copy of the data using the number -> label conversion
      if (!is.null(label_imgs)) {
        for (ii in seq_along(slc_nestlist)) {
          this_slc <- slc_nestlist[[ii]]
          which_lab <- intersect(names(this_slc), label_imgs)

          for (label_name in which_lab) {
            this_img <- this_slc[[label_name]]
            this_com <- com_stats[[ii]][[label_name]]

            # always set 0 to NA in labeled image
            this_img$value[this_img$value == 0] <- NA

            # get labels data.frame
            lb <- labels[[label_name]]

            # which columns in the data.frame are categorical labels vs all joined table columns
            label_columns <- attr(lb, "label_columns")
            table_columns <- attr(lb, "table_columns")
            if (is.null(table_columns)) {
              table_columns <- setdiff(names(lb), c("value", "dim1", "dim2", "image"))
            }

            # in the fill_labels == TRUE case, fill in labels that are present in the label data.frame, but
            # add a default label (the value) for any values in the image that lack a label
            if (isTRUE(fill_labels)) {
              # fill in missing labels, keeping the numeric values in string form
              all_vals <- sort(unique(this_img$value))
              all_df <- data.frame(value = all_vals, label = as.character(all_vals))

              # replace numeric value column with labeled character/factor column
              for (ll in label_columns) {
                was_factor <- is.factor(lb[[ll]])
                orig_levels <- if (was_factor) levels(lb[[ll]]) else NULL
                # keep the non-matching rows from all_df as defaults, then bind the hand-labeled areas
                lb_ll <- lb %>%
                  select(all_of(c("value", ll))) %>%
                  dplyr::rename(label = !!ll) %>%
                  dplyr::mutate(label = as.character(label))

                comb_df <- all_df %>%
                  dplyr::anti_join(lb_ll, by = "value") %>%
                  dplyr::bind_rows(lb_ll) %>%
                  dplyr::arrange(value)

                mapped_vals <- comb_df$label[match(this_img$value, comb_df$value)]
                if (was_factor) {
                  extra_levels <- setdiff(unique(mapped_vals[!is.na(mapped_vals)]), orig_levels)
                  mapped_vals <- factor(mapped_vals, levels = c(orig_levels, extra_levels))
                }
                this_img[[ll]] <- mapped_vals
              }

              # preserve any non-label (e.g., numeric/logical) columns from the lookup table
              extra_cols <- setdiff(table_columns, label_columns)
              if (length(extra_cols) > 0L) {
                this_img <- this_img %>%
                  dplyr::left_join(dplyr::select(lb, all_of(c("value", extra_cols))), by = "value")
              }

              this_img <- this_img %>%
                dplyr::select(dim1, dim2, value, image, everything())
            } else {
              this_img <- this_img %>% left_join(lb, by = "value") # this will have NA labels for any values that lack a match in lb
            }

            # also label CoM data.frame
            if (!is.null(this_com)) this_com <- this_com %>% left_join(lb, by="value")

            attr(this_img, "label_columns") <- if (length(label_columns) > 0L) label_columns else NULL
            attr(this_img, "table_columns") <- if (length(table_columns) > 0L) table_columns else NULL

            attr(this_img, "categorical_fill_column") <- attr(lb, "categorical_fill_column")
            levels <- category_levels[[label_name]]
            if (length(levels)) {
              attr(this_img, "categorical_fill_column") <- "label"
              attr(this_img, "categorical_fill_levels") <- levels
            }
            slc_nestlist[[ii]][[label_name]] <- this_img
            com_stats[[ii]][[label_name]] <- this_com # update com stats
          }
        }
      }

      for (si in seq_along(opacity_slices)) {
        for (image_name in names(opacity_slices[[si]])) {
          attr(slc_nestlist[[si]][[image_name]], "opacity_values") <- opacity_slices[[si]][[image_name]]
        }
      }

      # can use unnest_longer to get a slices and images/layers on the rows
      slice_df$slice_data <- slc_nestlist
      #xx <- slice_df %>% tidyr::unnest_longer(slice_data)

      # always keep slices as a list of 2D matrices (one per layer/image)
      slice_df$slice_matrix <- slc
      slice_df$slice_labels <- com_stats

      # attach orientation metadata so downstream code can annotate panels without the source images
      orientation_labels <- self$get_orientation_labels()
      slice_df$orientation_labels <- rep(list(orientation_labels), nrow(slice_df))

      # store voxel/world mapping per slice for annotation helpers (e.g., crosshairs)
      slice_df$slice_grid <- lapply(seq_len(nrow(slice_df)), function(idx) {
        plane <- slice_df$plane[idx]
        smap <- slice_maps[[idx]]
        if (is.null(smap)) return(NULL)

        if (plane == "sagittal") {
          dim1_world <- private$axis_world(2L, smap$row_idx)
          dim2_world <- private$axis_world(3L, smap$col_idx)
          slice_coord <- private$axis_world(1L, slice_df$slice_number[idx])
        } else if (plane == "coronal") {
          dim1_world <- private$axis_world(1L, smap$row_idx)
          dim2_world <- private$axis_world(3L, smap$col_idx)
          slice_coord <- private$axis_world(2L, slice_df$slice_number[idx])
        } else { # axial
          dim1_world <- private$axis_world(1L, smap$row_idx)
          dim2_world <- private$axis_world(2L, smap$col_idx)
          slice_coord <- private$axis_world(3L, slice_df$slice_number[idx])
        }

        list(
          plane = plane,
          slice_number = slice_df$slice_number[idx],
          coord_inputs = slice_df$coord_inputs[[idx]],
          slice_coord_world = slice_coord,
          pixel_spacing = smap$pixel_spacing,
          nearest = !is.null(target_resolution) && resample_interpolation == 1L,
          pixel_aspect = unname(smap$pixel_spacing[2L] / smap$pixel_spacing[1L]),
          voxel_bounds = smap$voxel_bounds,
          dim1_vox = smap$row_idx,
          dim2_vox = smap$col_idx,
          dim1_world = dim1_world,
          dim2_world = dim2_world,
          dim1_len = length(smap$row_idx),
          dim2_len = length(smap$col_idx)
        )
      })

      attr(slice_df, "contrast_definitions") <- as.list(contrasts)
      ggbrain_slices$new(slice_df)
    },

    #' @description get_slices_inplane is mostly an internal funciton for getting one or more slices from a given plane
    #' @param imgs The names of images to slice
    #' @param slice_numbers The numbers of slices in the specified plant to grab
    #' @param plane The image plane to slice. Must be "coronal", "sagittal", or "axial"
    #' @param drop if TRUE, a single slice is returned as a 2D matrix instead of a 3D matrix with a singleton first dimension
    #' @return A 3D matrix of slices x dim1 x dim2
    get_slices_inplane = function(imgs = NULL, slice_numbers, plane, drop=FALSE) {
      if (is.null(imgs)) {
        imgs <- private$pvt_img_names
      } else if (!checkmate::test_subset(imgs, private$pvt_img_names)) {
        stop(glue::glue("The img input to $get_slice() must be one of: {paste(private$pvt_img_names, collapse=', ')}"))
      }

      slice_numbers <- checkmate::assert_integerish(slice_numbers, lower = 1, coerce = TRUE)
      checkmate::assert_subset(plane, c("sagittal", "coronal", "axial"))
      #return named list of slices for the images requested
      sapply(imgs, function(iname) {
        dat <- private$pvt_imgs[[iname]]
        slice_volume(dat, slice_numbers, plane, drop)
      }, simplify = FALSE)
    },

    #' @description return a list of data.frames containing labels for a given image
    #' @details the names of the list correspond directly with the names of the images
    get_labels = function() {
      return(private$pvt_img_labels)
    },

    #' @description internal helper to determine anatomical orientation labels for the first image
    #' @return a list with elements x, y, z giving the orientation codes (e.g., c(\"L\", \"R\"))
    get_orientation_labels = function() {
      if (length(private$pvt_imgs) == 0L) return(NULL)
      img <- private$pvt_imgs[[1L]]

      ori <- tryCatch(RNifti::orientation(img), error = function(e) NULL)
      if (is.null(ori)) return(NULL)
      if (length(ori) == 1L && nchar(ori) == 3L) {
        ori <- strsplit(ori, "")[[1]]
      }
      if (length(ori) != 3L) return(NULL)

      # Each element corresponds to x, y, z axes of the image; provide both low/high labels per axis
      # RNifti uses the sign: left/right, posterior/anterior, inferior/superior along x/y/z respectively for standard orientations
      axis_labels <- lapply(seq_along(ori), function(i) {
        code <- toupper(ori[i])
        # orientation code denotes the + axis direction; negative end is its opposite
        opposites <- c(L = "R", R = "L", P = "A", A = "P", I = "S", S = "I")
        if (!code %in% names(opposites)) return(c(NA_character_, NA_character_))

        c(opposites[[code]], code)
      })

      names(axis_labels) <- c("x", "y", "z")
      return(axis_labels)
    },

    #' @description internal function to lookup which slices to display along each axis based on their quantile,
    #'   xyz coordinate, or ijk coordinate
    #' @param slices A character vector of coordinates for slices to display
    #' @param ignore_null_space If TRUE, any coordinates specified as quantiles (e.g., x = 50%)
    #'   use the quantiles of only the non-zero slices (ignoring blank sliaces)
    lookup_slices = function(slices, ignore_null_space = TRUE) {
      checkmate::assert_character(slices)
      img_dims <- self$dim()

      # World-coordinate lookup below assumes each voxel axis follows its matching world axis.
      if (any(noncardinal_axes(private$pvt_affine))) {
        warning("Image axes are permuted or oblique. For anatomical planes, world-coordinate labels, ",
                "and crosshairs, reorient the images to a common cardinal grid.")
      }

      slc_range_full <- list(i = seq_len(img_dims[1]), j = seq_len(img_dims[2]), k = seq_len(img_dims[3]))

      # translate ijk to xyz for each axis
      xcoords <- private$axis_world(1L, slc_range_full$i)
      ycoords <- private$axis_world(2L, slc_range_full$j)
      zcoords <- private$axis_world(3L, slc_range_full$k)

      # helper subfunction to lookup slice number, plane, and label for any ijk, xyz, or % input
      get_slice_num <- function(coord_str) {
        res <- tolower(trimws(strsplit(coord_str, "\\s*=\\s*", perl = TRUE)[[1]]))
        axis <- res[1]
        number <- res[2]
        is_pct <- grepl("[\\d.]+%", number, perl = TRUE)
        if (isTRUE(is_pct)) {
          number <- as.numeric(sub("%", "", number, fixed=TRUE))
          checkmate::assert_number(number, lower = 0, upper = 100)
          number <- number/100 # convert to quantile
        } else {
          number <- as.numeric(number)
        }

        # determine plane of slice to display
        plane <- switch(
          axis,
          i = "sagittal",
          j = "coronal",
          k = "axial",
          x = "sagittal",
          y = "coronal",
          z = "axial",
          stop(glue::glue("Cannot interpret input: {coord_str}"))
        )

        # determine world or voxel coordinate system
        coord <- switch(
          axis,
          i = "voxel", j = "voxel", k = "voxel",
          x = "world", y = "world", z = "world",
          stop(glue::glue("Cannot interpret input: {coord_str}"))
        )

        axis_label <- switch(plane, sagittal = "x", coronal = "y", axial = "z")

        # validate input and lookup slice
        if (isTRUE(is_pct)) {
          slc_range <- if (isTRUE(ignore_null_space)) self$get_nz_indices() else slc_range_full
          rr <- switch(plane, sagittal = slc_range$i, coronal = slc_range$j, axial = slc_range$k)
          slc_num <- round(quantile(rr, number))
        } else {
          if (coord == "world") { # xyz
            coords <- switch(plane, sagittal = xcoords, coronal = ycoords, axial = zcoords)
            coord_tol <- 1e-4
            checkmate::assert_number(number, lower = min(coords) - coord_tol, upper = max(coords) + coord_tol)
            slc_num <- which.min(abs(number - coords))
          } else if (coord == "voxel") { #ijk
            coords <- switch(plane, sagittal = slc_range_full$i, coronal = slc_range_full$j, axial = slc_range_full$k)
            checkmate::assert_integerish(number, lower=min(coords), upper=max(coords), len=1L)
            slc_num <- round(number)
          }
        }

        # slc_num is the slice number in the plane of interest
        if (axis_label == "x") {
          slc_coords <- xcoords[slc_num]
        } else if (axis_label == "y") {
          slc_coords <- ycoords[slc_num]
        } else if (axis_label == "z") {
          slc_coords <- zcoords[slc_num]
        }

        slc_coords <- round(slc_coords, 1) # for display
        # Keep each input with its resolved voxel. Vector names need not be positions.
        data.frame(coord_input = coord_str, coord_label = paste(axis_label, "=", slc_coords),
                   plane = plane, slice_number = slc_num)
      }

      slice_df <- lapply(slices, get_slice_num) %>%
        bind_rows() %>%
        # Keep the first input for panel settings, but all aliases for annotations.
        mutate(coord_inputs = list(unique(coord_input)), .by = c(plane, slice_number)) %>%
        distinct(plane, slice_number, .keep_all = TRUE) %>% # remove duplicate slice positions
        tibble::remove_rownames() %>% # unneeded labels
        mutate(slice_index = seq_len(n())) %>%
        select(slice_index, coord_input, coord_label, plane, slice_number, coord_inputs)

      return(slice_df)
    }
  )

)

#' summary S3 method for ggbrain_images objects
# summary.ggbrain_images <- function(gg, args) {
#   gg$summary()
# }


#'addition operator for combining ggbrain_images objects
#' @param o1 first ggbrain_images object
#' @param o2 second ggbrain_images object
#' @return combined ggbrain_images object
#' @details note that the addition does not modify either existing object. Rather,
#'   the first object is cloned and the second is added to it. If you want to add one
#'   ggbrain_images object to another in place (i.e., modifying the extant object), use
#'   the $add() method.
#' @export
`+.ggbrain_images` <- function(o1, o2) {
  if (!is.null(o1$dim()) && !is.null(o2$dim()) && !identical(o1$dim(), o2$dim())) {
    stop("ggbrain_images objects must have the same dimensions to be added together")
  }

  # always work from copy
  oc <- o1$clone(deep = TRUE)

  # add objects using add method
  oc$add(o2)
}


# testing
# test <- data.frame(value=100, label="hello")
#
# i1 <- ggbrain_images$new(images=c(underlay = "template_brain.nii.gz"))
# i1$add_slices("x=10")
# i1$add_labels(underlay=test)
# 
# i2 <- ggbrain_images$new(images=c(atlas = "template_brain.nii.gz"))
# i2$add_slices("y=10")
# i2$add_labels(atlas=test)
# 
# ic <- i1+i2
# ic$slices
# ic$get_labels()
# ic$get_images()
# ic$get_nz_indices()

#i1$add(i2) # add by reference
