#' Find 3D connected components in a binary volume
#'
#' @param mask A 3D logical array (TRUE for voxels of interest)
#' @param min_size Minimum cluster size to retain
#' @param nn Neighborhood connectivity (1=6-conn, 2=18-conn, 3=26-conn)
#' @param return_labels If TRUE, attaches the labeled volume (after size filtering) as an attribute
#'   named \code{labeled_volume}.
#' @return A data.frame with columns: cluster_id, size, com_i, com_j, com_k
#' @keywords internal
find_3d_clusters <- function(mask, min_size = 1, nn = 3, return_labels = FALSE) {
  checkmate::assert_array(mask)
  checkmate::assert_logical(as.vector(mask))

  dims <- dim(mask)
  if (length(dims) != 3) {
    stop("mask must be a 3D array")
  }

  result <- label_3d_components_cpp(
    mask,
    nn = nn,
    min_size = min_size,
    return_labels = return_labels
  )
  cluster_df <- result$clusters
  if (isTRUE(return_labels)) attr(cluster_df, "labeled_volume") <- result$labels

  return(cluster_df)
}


#' Find 3D connected components separately by positive and negative sign
#'
#' @param mask A 3D logical array (TRUE for voxels of interest)
#' @param values A 3D numeric array used to separate positive and negative tails
#' @param min_size Minimum cluster size to retain
#' @param nn Neighborhood connectivity (1=6-conn, 2=18-conn, 3=26-conn)
#' @param return_labels If TRUE, attaches the labeled volume (after size filtering) as an attribute
#'   named \code{labeled_volume}.
#' @param zero_tol Tolerance for treating voxel values as zero
#' @return A data.frame with columns: cluster_id, side, size, com_i, com_j, com_k
#' @keywords internal
find_bisided_3d_clusters <- function(mask, values, min_size = 1, nn = 3, return_labels = FALSE, zero_tol = 1e-6) {
  checkmate::assert_array(mask)
  checkmate::assert_array(values)
  checkmate::assert_logical(as.vector(mask))
  if (!identical(dim(mask), dim(values))) {
    stop("mask and values must have the same dimensions")
  }

  dims <- dim(mask)
  labeled <- array(0L, dim = dims)
  next_id <- 1L
  cluster_parts <- list()

  side_masks <- list(
    positive = mask & values > zero_tol,
    negative = mask & values < -zero_tol
  )

  for (side_name in names(side_masks)) {
    side_info <- find_3d_clusters(side_masks[[side_name]], min_size = min_size, nn = nn, return_labels = return_labels)
    if (nrow(side_info) == 0L) next

    old_ids <- side_info$cluster_id
    new_ids <- seq.int(next_id, length.out = nrow(side_info))

    if (isTRUE(return_labels)) {
      side_labeled <- attr(side_info, "labeled_volume")
      labeled_voxels <- side_labeled > 0L
      if (any(labeled_voxels)) {
        id_map <- integer(max(old_ids))
        id_map[old_ids] <- new_ids
        labeled[labeled_voxels] <- id_map[side_labeled[labeled_voxels]]
      }
    }

    side_info$cluster_id <- new_ids
    side_info$side <- side_name
    cluster_parts <- c(cluster_parts, list(side_info))
    next_id <- next_id + nrow(side_info)
  }

  if (length(cluster_parts) == 0L) {
    cluster_df <- data.frame(
      cluster_id = integer(0),
      size = integer(0),
      com_i = numeric(0),
      com_j = numeric(0),
      com_k = numeric(0),
      side = character(0)
    )
    if (isTRUE(return_labels)) attr(cluster_df, "labeled_volume") <- labeled
    return(cluster_df)
  }

  cluster_df <- do.call(rbind, cluster_parts)
  cluster_df <- cluster_df[, c("cluster_id", "size", "com_i", "com_j", "com_k", "side")]
  if (isTRUE(return_labels)) attr(cluster_df, "labeled_volume") <- labeled
  return(cluster_df)
}


#' Native 3D connected component labeling using iterative component traversal
#'
#' @param mask A 3D logical array
#' @param nn Neighborhood connectivity (1=6-conn, 2=18-conn, 3=26-conn)
#' @return A 3D integer array with cluster labels (0 = background)
#' @keywords internal
label_3d_components <- function(mask, nn = 3) {
  result <- label_3d_components_cpp(
    mask,
    nn = nn,
    min_size = 1L,
    return_labels = TRUE
  )
  result$labels
}


#' Get backward neighbor offsets for two-pass connected component labeling
#'
#' @param nn Connectivity level (1, 2, or 3)
#' @return A matrix of backward neighbor offsets (n x 3)
#' @keywords internal
get_backward_neighbor_offsets <- function(nn) {
  # For two-pass algorithm, we only need neighbors that come before current voxel
  # in raster scan order (i varies fastest, then j, then k)

  # 6-connectivity: only 3 backward face neighbors
  face_offsets <- rbind(
    c(-1, 0, 0),   # i-1
    c(0, -1, 0),   # j-1
    c(0, 0, -1)    # k-1
  )

  if (nn == 1) {
    return(face_offsets)
  }

  # 18-connectivity: add backward edge neighbors
 edge_offsets <- rbind(
    c(-1, -1, 0), c(-1, 1, 0),   # edges in k plane with i-1
    c(-1, 0, -1), c(-1, 0, 1),   # edges in j plane with i-1 (only k-1 is backward for second)
    c(0, -1, -1), c(0, -1, 1),   # edges in i plane with j-1 (only k-1 is backward for second)
    c(1, -1, 0),                 # edge with j-1, i+1 (j-1 makes it backward)
    c(1, 0, -1),                 # edge with k-1, i+1
    c(0, 1, -1)                  # edge with k-1, j+1
  )

  # Filter to only truly backward neighbors
  edge_offsets_backward <- rbind(
    c(-1, -1, 0),
    c(-1, 0, -1),
    c(0, -1, -1),
    c(-1, 1, 0),   # i-1 makes it backward
    c(-1, 0, 1),   # i-1 makes it backward (but we need k to have been visited... skip)
    c(1, -1, 0),   # j-1 makes it backward
    c(1, 0, -1),   # k-1 makes it backward
    c(0, 1, -1)    # k-1 makes it backward
  )

  if (nn == 2) {
    return(rbind(face_offsets, edge_offsets_backward))
  }

  # 26-connectivity: add backward corner neighbors
  corner_offsets_backward <- rbind(
    c(-1, -1, -1),
    c(-1, -1, 1),  # i-1, j-1 backward
    c(-1, 1, -1),  # i-1, k-1 backward
    c(-1, 1, 1),   # i-1 backward
    c(1, -1, -1),  # j-1, k-1 backward
    c(1, -1, 1),   # j-1 backward
    c(1, 1, -1)    # k-1 backward
  )

  return(rbind(face_offsets, edge_offsets_backward, corner_offsets_backward))
}


#' Get neighbor offsets for 3D connectivity (all directions)
#'
#' @param nn Connectivity level (1, 2, or 3)
#' @return A matrix of neighbor offsets (n x 3)
#' @keywords internal
get_neighbor_offsets <- function(nn) {
  # 6-connectivity: faces only
  face_offsets <- rbind(
    c(-1, 0, 0), c(1, 0, 0),
    c(0, -1, 0), c(0, 1, 0),
    c(0, 0, -1), c(0, 0, 1)
  )

  if (nn == 1) {
    return(face_offsets)
  }

  # 18-connectivity: faces + edges
  edge_offsets <- rbind(
    c(-1, -1, 0), c(-1, 1, 0), c(1, -1, 0), c(1, 1, 0),
    c(-1, 0, -1), c(-1, 0, 1), c(1, 0, -1), c(1, 0, 1),
    c(0, -1, -1), c(0, -1, 1), c(0, 1, -1), c(0, 1, 1)
  )

  if (nn == 2) {
    return(rbind(face_offsets, edge_offsets))
  }

  # 26-connectivity: faces + edges + corners
  corner_offsets <- rbind(
    c(-1, -1, -1), c(-1, -1, 1), c(-1, 1, -1), c(-1, 1, 1),
    c(1, -1, -1), c(1, -1, 1), c(1, 1, -1), c(1, 1, 1)
  )

  return(rbind(face_offsets, edge_offsets, corner_offsets))
}
