# Run from the package root: Rscript data-raw/prepare-pe-context.R
library(RNifti)

extdata <- "inst/extdata"
native <- readNifti(file.path(extdata, "signed_pe_ptfce_fwe_p05.nii.gz"))
native_ijk <- arrayInd(seq_along(native), dim(native))
world <- voxelToWorld(native_ijk, native)

resample_context <- function(source_file, destination_file, categorical = FALSE) {
  source <- readNifti(file.path(extdata, source_file))
  ijk <- worldToVoxel(world, source)

  # Extend the input by one zero voxel on either side of each axis.
  stopifnot(all(ijk >= 0), all(sweep(ijk, 2L, dim(source) + 1L, "<")))
  padded <- array(0, dim(source) + 2L)
  padded[seq_len(dim(source)[1]) + 1L,
         seq_len(dim(source)[2]) + 1L,
         seq_len(dim(source)[3]) + 1L] <- source
  ijk <- ijk + 1

  if (categorical) {
    values <- padded[round(ijk)]
    stopifnot(setequal(unique(values), unique(as.vector(source))))
  } else {
    lower <- floor(ijk)
    fraction <- ijk - lower
    corners <- as.matrix(expand.grid(0:1, 0:1, 0:1))
    values <- numeric(nrow(ijk))
    for (corner in seq_len(nrow(corners))) {
      offset <- corners[corner, ]
      index <- sweep(lower, 2L, offset, "+")
      weight <- fraction
      weight[, offset == 0] <- 1 - weight[, offset == 0]
      values <- values + padded[index] * weight[, 1] * weight[, 2] * weight[, 3]
    }
  }

  header <- niftiHeader(native)
  header$intent_code <- 0L
  header$descrip <- "ggbrain context resampled to Hallquist et al. (2024) PE grid"
  image <- asNifti(array(values, dim(native)), reference = header)
  destination <- file.path(extdata, destination_file)
  writeNifti(image, destination, datatype = if (categorical) "int16" else "float32")
  saved <- readNifti(destination)
  stopifnot(identical(dim(saved), dim(native)), isTRUE(all.equal(xform(saved), xform(native))),
            all(is.finite(saved)))
}

resample_context("mni_template_2009c_2mm.nii.gz", "mni_template_2009c_pe_grid.nii.gz")
resample_context("Schaefer_200_7networks_2009c_2mm.nii.gz",
                 "Schaefer_200_7networks_2009c_pe_grid.nii.gz", categorical = TRUE)
