#' Partition connected components by a peak-seeded watershed
#'
#' Use inside [define()] to subdivide a [cluster_voxels()] result on its
#' native grid. Subclusters are descriptive regions within the original mask.
#' They do not have separate significance tests.
#'
#' @param x Name of a [cluster_voxels()] definition, unquoted or a string.
#' @param stat Optional image, named contrast or numeric volume expression
#'   (unquoted or a string). Defaults to the values used for the parent.
#'   For a binary mask, supply a continuous statistic to distinguish peaks.
#'   The expression must yield finite numbers within the selected parents.
#'   The original parent membership and side are retained even at zero.
#' @param method Partitioning method. Currently only `"watershed"` is supported.
#' @param min_prominence Minimum fall in absolute statistic from a peak to
#'   the highest saddle connecting it to a stronger peak, in statistic units.
#'   Zero keeps all distinct local maxima before distance filtering.
#' @param min_peak_dist Minimum Euclidean distance in mm between seeds in the
#'   same parent. Stronger peaks take priority. Use zero to disable.
#' @param min_size Minimum basin size in voxels. Smaller basins merge across
#'   the strongest shared boundary. A parent smaller than this stays intact.
#' @param parents Optional vector of parent cluster indices (size ranks).
#'   By default, subdivide all parents.
#'
#' @details
#' Each selected parent inherits its original connectivity. The watershed
#' processes neighboring voxel pairs in descending order of their lower
#' absolute statistic, breaking ties by higher endpoint and then array order.
#' Equal peaks favor the first voxel in array order. A flat maximum has one
#' seed. The strongest peak always survives seed selection. Regions grow
#' until they meet another seeded region. Every selected voxel belongs to
#' exactly one connected region, with no watershed gaps.
#'
#' As with [cluster_voxels()], the integer image and `cluster_index` rank
#' regions globally by decreasing extent. Additional columns available to
#' layers and [cluster_table()] are `parent_index`, `subcluster_index`
#' (size rank within parent), and `subcluster_id` (e.g. 1a, 1b, ..., 1aa).
#' Peak and mean values summarize the signed `stat` within the final region.
#' The reported absolute maximum can differ from its seed after filtering.
#'
#' @return A deferred specification for [define()].
#' @seealso [cluster_slices()], [annotate_crosshairs()], [format_cluster_table()]
#' @examples
#' mask <- system.file("extdata", "absolute_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#' raw <- system.file("extdata", "absolute_pe_unthresholded.nii.gz", package = "ggbrain")
#' brain <- ggbrain() + images(c(corrected = mask, z = raw)) +
#'   define(clusters := cluster_voxels(corrected, nn = 1, min_clust_size = 20)) +
#'   define(regions := subcluster_voxels(clusters, stat = z, parents = 1,
#'                                       min_prominence = 3, min_size = 50))
#' cluster_table(brain, stat = "regions")
#' p <- brain + slices(cluster_slices("regions", n = 3, at = "peak")) +
#'   geom_brain("regions", ggplot2::aes(fill = subcluster_id))
#' @export
subcluster_voxels <- function(x, stat = NULL, method = "watershed", min_prominence = 0,
                              min_peak_dist = 12, min_size = 1L, parents = NULL) {
  if (missing(x)) stop("Supply the name of a cluster_voxels() definition.")
  parent <- substitute(x)
  if (is.symbol(parent)) parent <- as.character(parent)
  checkmate::assert_string(parent, min.chars = 1L)
  if (make.names(parent) != parent) stop("Supply a valid parent cluster name.")
  expr <- substitute(stat)
  if (is.character(expr) && length(expr) == 1L && !is.na(expr)) expr <- trimws(expr)
  if (!is.null(expr) && !is.character(expr)) expr <- paste(deparse(expr, backtick = TRUE), collapse = " ")
  checkmate::assert_string(expr, min.chars = 1L, null.ok = TRUE)
  checkmate::assert_choice(method, "watershed")
  checkmate::assert_number(min_prominence, lower = 0, finite = TRUE)
  checkmate::assert_number(min_peak_dist, lower = 0, finite = TRUE)
  min_size <- checkmate::assert_count(min_size, positive = TRUE, coerce = TRUE)
  parents <- checkmate::assert_integerish(parents, lower = 1, any.missing = FALSE, min.len = 1L,
                                         unique = TRUE, null.ok = TRUE, coerce = TRUE)
  # Only used for dependency ordering. Evaluate stat separately from the mask.
  definition <- paste0("list(", paste(c(parent, expr), collapse = ", "), ")")
  structure(list(definition = definition, parent = parent, stat = expr, method = method,
                 min_prominence = min_prominence, min_peak_dist = min_peak_dist,
                 min_size = min_size, parents = parents),
            class = c("ggbrain_subcluster_spec", "ggbrain_cluster_spec"))
}

subcluster_suffix <- function(i) {
  out <- character(length(i))
  while (any(i > 0L)) {
    keep <- i > 0L
    out[keep] <- paste0(letters[(i[keep] - 1L) %% 26L + 1L], out[keep])
    i <- (i - 1L) %/% 26L
  }
  out
}

compute_subclusters_3d <- function(img, spec, parent, contrasts, nn) {
  labels <- parent$labels
  if (!is.null(spec$parents)) {
    if (!all(spec$parents %in% parent$info$cluster_id)) stop("Unknown parent cluster index in 'parents'.")
    labels[!labels %in% spec$parents] <- NA_integer_
  }
  idx <- which(!is.na(labels))
  values <- parent$values
  if (!is.null(spec$stat)) {
    # Parent membership is fixed. Do not turn undefined statistics into
    # zero-valued saddles as we would for background in a new mask.
    inputs <- merge_contrast_definitions(img$contrasts, contrasts)
    values <- volume_evaluator(img, inputs, na_to_zero = FALSE)(spec$stat)$values
    if (!is.numeric(values) || any(!is.finite(values[idx]))) {
      stop("'stat' must be numeric and finite within the selected parent clusters.")
    }
  }
  ijk <- arrayInd(idx, dim(labels))
  if (length(idx)) {
    xyz <- matrix(RNifti::voxelToWorld(ijk, parent$affine_mm), ncol = 3L)
    seeds <- watershed_3d_cpp(labels, abs(values[idx]), xyz, nn, spec$min_prominence,
                              max(0, spec$min_peak_dist - distance_roundoff_mm(spec$min_peak_dist)),
                              spec$min_size)
    # First voxel in array order breaks extent ties, as for connected components.
    representatives <- unique(seeds)
    ids <- match(seeds, representatives)
    size <- tabulate(ids)
    # Coordinate sums can exceed the integer limit for large regions.
    storage.mode(ijk) <- "double"
    centers <- rowsum(ijk, ids, reorder = FALSE) / size
    parent_index <- labels[idx[representatives]]
    labels[idx] <- ids
  } else {
    size <- parent_index <- integer()
    centers <- matrix(numeric(), 0L, 3L)
  }
  info <- data.frame(cluster_id = seq_along(size), size = size, com_i = centers[, 1L],
                     com_j = centers[, 2L], com_k = centers[, 3L],
                     side = parent$info$side[parent_index], parent_index = parent_index)
  list(info = info, labels = labels, values = values, reference_image = parent$reference_image)
}
