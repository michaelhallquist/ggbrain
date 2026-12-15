#' Select slice locations from a named cluster statistic
#'
#' Pass this selector to [slices()] to request one plane per selected cluster.
#' Clusters are ranked by decreasing voxel count. Clusters on the same plane
#' share a panel. Slice selection does not filter layers, crosshairs or reports.
#'
#' @param stat Name assigned by [define()] to a [cluster_voxels()] or [subcluster_voxels()] result.
#' @param n Maximum number of clusters to use for slice selection (positive integer or `Inf`).
#' @param plane One of `"axial"`, `"sagittal"`, `"coronal"` or `"z"`, `"x"`, `"y"`.
#' @param at Use the center of mass rounded to the nearest native voxel
#'   (`"center_of_mass"`), the strongest absolute statistic (`"peak"`), or
#'   the cluster voxel nearest its center in millimeters (`"nearest"`).
#'   The center can fall outside an irregular cluster. Peak and nearest ties
#'   use the first voxel in array order, with i varying fastest.
#' @return A slice selector resolved when the plot is rendered.
#' @examples
#' path <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#' p <- ggbrain() + images(c(z = path)) +
#'   define(clusters := cluster_voxels(z, min_clust_size = 40)) +
#'   slices(cluster_slices("clusters", n = 3, at = "peak")) +
#'   geom_brain("z") +
#'   geom_outline("clusters", mapping = ggplot2::aes(group = cluster_id), color = "white")
#' @importFrom utils head
#' @export
cluster_slices <- function(stat, n = 10, plane = "axial",
                           at = c("center_of_mass", "peak", "nearest")) {
  checkmate::assert_string(stat, min.chars = 1L)
  n <- validate_cluster_n(n)
  plane <- tolower(plane)
  checkmate::assert_choice(plane, c("axial", "sagittal", "coronal", "x", "y", "z"))
  axis <- switch(plane, sagittal = , x = "i", coronal = , y = "j", "k")
  structure(list(stat = stat, n = n, axis = axis, at = match.arg(at)), class = "cluster_slices_spec")
}

# A render shares native locations between selectors and crosshairs. Cache
# nearest-voxel searches locally so adding more panels never repeats them.
cluster_location_resolver <- function(stats) {
  cache <- list()
  function(stat, at) {
    if (!is.null(cache[[stat]][[at]])) return(cache[[stat]][[at]])
    result <- get_cluster_stat(stats, stat)
    info <- result$info
    centers <- as.matrix(info[c("com_i", "com_j", "com_k")])
    ijk <- switch(at,
      center_of_mass = round(centers),
      peak = as.matrix(result$report$clusters[c("peak_i", "peak_j", "peak_k")]),
      nearest = nearest_cluster_voxels(result$labels, centers, result$affine_mm)
    )
    points <- data.frame(i = ijk[, 1L], j = ijk[, 2L], k = ijk[, 3L])
    cache[[stat]][[at]] <<- points
    points
  }
}

nearest_cluster_voxels <- function(labels, centers, affine_mm) {
  indices <- which(!is.na(labels))
  by_cluster <- split(indices, factor(labels[indices], levels = seq_len(nrow(centers))))
  # Convert voxel offsets to millimeters, including anisotropy and affine shear.
  linear <- affine_mm[1:3, 1:3, drop = FALSE]
  selected <- vapply(seq_along(by_cluster), function(i) {
    voxels <- by_cluster[[i]]
    offsets <- sweep(arrayInd(voxels, dim(labels)), 2L, centers[i, ], "-")
    voxels[which.min(rowSums((offsets %*% t(linear))^2))]
  }, numeric(1))
  arrayInd(selected, dim(labels))
}

resolve_cluster_slice_text <- function(val, arg_name, unique_selected, selected, requested_n) {
  m <- length(unique_selected)
  if (is.null(val)) return(rep(list(NULL), m))
  if (length(val) == 1L) {
    out <- if (is.na(val)) NULL else val
    return(rep(list(out), m))
  }
  if (length(val) == m) {
    picked <- val
  } else if (length(val) == length(selected) || (is.finite(requested_n) && length(val) == requested_n)) {
    picked <- val[match(unique_selected, selected)]
  } else {
    stop(sprintf("%s must have length 1 or match the number of resolved slices (%d), not %d.",
                 arg_name, m, length(val)), call. = FALSE)
  }
  lapply(picked, function(x) if (is.na(x)) NULL else x)
}

resolve_slices <- function(slices, locations) {
  # Expand selectors in place so explicit and selected panels keep their order.
  # Coordinate names such as "recursive" must not become arguments to c().
  do.call(c, lapply(unname(slices), function(panel) {
    spec <- panel$coordinate
    if (!inherits(spec, "cluster_slices_spec")) return(list(panel))
    points <- locations(spec$stat, spec$at)
    if (is.finite(spec$n) && nrow(points) < spec$n) {
      warning(sprintf("Only %d cluster(s) found for '%s' (requested %d).", nrow(points), spec$stat, spec$n))
    } else if (nrow(points) == 0L) {
      warning(sprintf("Only 0 cluster(s) found for '%s'.", spec$stat))
    }
    selected <- if (is.finite(spec$n)) head(points[[spec$axis]], spec$n) else points[[spec$axis]]
    unique_selected <- unique(selected)
    if (!length(unique_selected)) return(list())
    titles <- resolve_cluster_slice_text(panel$title, "title", unique_selected, selected, spec$n)
    subtitles <- resolve_cluster_slice_text(panel$subtitle, "subtitle", unique_selected, selected, spec$n)
    lapply(seq_along(unique_selected), function(i) {
      out <- panel
      out$coordinate <- sprintf("%s = %d", spec$axis, unique_selected[i])
      out$title <- titles[[i]]
      out$subtitle <- subtitles[[i]]
      out
    })
  }))
}
