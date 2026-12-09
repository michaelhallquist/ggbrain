#' Select slices through clusters in a 3D brain image
#'
#' @description This function identifies connected clusters in a brain image (after applying
#'   an optional definition/contrast) and returns slice coordinates for the largest
#'   clusters. Slices can pass through the center of mass, the peak, or the voxel
#'   nearest the center of mass within each cluster.
#'
#' @param stat Name registered with \code{stat_clusters()} on the plot. Use in
#'   \code{slices()} without images, layer, definition or clustering parameters.
#'   Only the selected slices and optional outlines are limited by \code{nclusters}.
#' @param images A ggbrain_images object or a named character vector of image file paths.
#'   Supply only for immediate computation.
#' @param layer The name of a geom_brain layer whose definition should be used for clustering.
#'   Mutually exclusive with \code{definition}. When using \code{layer}, the function returns
#'   a deferred specification that is resolved during rendering when layer definitions are available.
#' @param definition A definition string (same syntax as geom_brain) specifying the image/contrast
#'   to use for clustering. Examples: \code{"overlay"}, \code{"overlay[overlay > 2.5]"},
#'   \code{"overlay[abs(overlay) > 2.5]"}, or \code{"a - b"}. A named contrast created
#'   upstream with \code{define()} can also be referenced when \code{cluster_slices()} is
#'   used within a \code{ggbrain()} pipeline. Mutually exclusive with \code{layer}.
#' @param nclusters Maximum number of clusters to return slices for. Clusters are sorted by
#'   size (descending), and the top \code{nclusters} are selected. Default: 10
#' @param min_clust_size Minimum cluster size in voxels. Clusters smaller than this are ignored. Default: 1
#' @param plane The plane for slice selection: \code{"axial"} (z), \code{"sagittal"} (x),
#'   or \code{"coronal"} (y). Default: \code{"axial"}
#' @importFrom utils head
#' @param nn Neighborhood connectivity for defining clusters. Must be 1, 2, or 3:
#'   \itemize{
#'     \item \code{nn=1}: 6-connectivity (faces touching only)
#'     \item \code{nn=2}: 18-connectivity (faces and edges touching)
#'     \item \code{nn=3}: 26-connectivity (faces, edges, and corners touching)
#'   }
#'   Default: 3 (most inclusive)
#' @param sided Sidedness for clustering thresholded images. \code{"bisided"} (default)
#'   clusters positive and negative surviving voxels separately, matching AFNI's
#'   \code{3dClusterize -bisided} behavior. \code{"two_sided"} allows all surviving voxels
#'   to connect regardless of sign.
#' @param outline Logical. If \code{TRUE}, a cluster outline mask is generated and automatically
#'   added as a \code{geom_outline()} layer during rendering. Default: \code{FALSE}
#' @param outline_color A single color string for all cluster outlines. If \code{NULL} (default),
#'   distinct colors are assigned to each cluster using the "Dark 3" HCL palette. Mutually
#'   exclusive with \code{outline_scale}.
#' @param outline_size Integer specifying the outline thickness in pixels. Default: 1
#' @param outline_scale A ggplot2 scale object (e.g., \code{scale_fill_manual}) to use for
#'   cluster outline colors. Mutually exclusive with \code{outline_color}.
#' @param outline_show_legend Logical. Whether to show a legend for cluster outlines. If
#'   \code{NULL} (default), a legend is shown when multiple clusters are mapped to distinct
#'   colors (i.e., when \code{outline_color} is \code{NULL}) or when \code{outline_scale}
#'   is supplied. No legend is shown by default when a fixed \code{outline_color} is used.
#' @param slice_at Location within each cluster used to select a slice.
#'   \code{"center_of_mass"} (default) uses the cluster's center of mass. On an oblique axis, the slice is selected in voxel coordinates.
#'   \code{"peak"} uses the voxel with the largest absolute value in the clustering
#'   image or contrast. \code{"nearest"} uses the cluster voxel closest to the
#'   center of mass by Euclidean distance in world coordinates.
#'
#' @return If \code{images} is provided along with \code{definition}, returns a list.
#'   Pass its \code{$coordinates} character vector to \code{slices()} and use
#'   \code{$cluster_data} to inspect cluster sizes and centers. For \code{"peak"} and
#'   \code{"nearest"}, the table also reports the selected voxel indices
#'   (\code{slice_i}, \code{slice_j}, \code{slice_k}) and its signed \code{slice_value}.
#'   When outlines are requested, \code{$labeled_volume} contains the selected cluster
#'   IDs. If \code{layer} is specified or \code{images} is omitted, returns a deferred
#'   specification object (class \code{"cluster_slices_spec"}) that is resolved during rendering.
#'
#' @details
#'   The function performs 3D connected component labeling on the thresholded/masked image
#'   to identify distinct clusters. Clusters are ranked by size for all slice locations.
#'   The \code{"peak"} and \code{"nearest"} options always select a voxel inside the
#'   cluster and return its slice in voxel coordinates. For a negative cluster,
#'   \code{"peak"} selects the most negative voxel. Ties use the
#'   first voxel in array order (\code{i} varies fastest). For a logical definition,
#'   all included voxels have value 1. Use a masked numeric definition such as
#'   \code{"overlay[abs(overlay) > 3]"} to select peaks by statistic magnitude.
#'
#'   Contrast definitions can be supplied in two ways:
#'   \enumerate{
#'     \item Put the complete image, arithmetic, logical, or masking expression directly in
#'       \code{definition}, such as \code{"(a - b)[abs(a - b) > 2]"}. This inline pathway
#'       works for both immediate calls with \code{images} and deferred calls inside a
#'       \code{ggbrain()} pipeline.
#'     \item Add a named contrast upstream with \code{define()}, then reference that name in
#'       \code{definition}. For example, use \code{define(difference := a - b)} followed by
#'       \code{cluster_slices(definition = "difference")}. This pathway is resolved during
#'       rendering and keeps the same named contrast available to other layers such as
#'       \code{geom_brain("difference")}.
#'   }
#'
#'   When \code{outline = TRUE}, a thin outline mask is also generated for the selected clusters.
#'   This outline can be automatically added as a \code{geom_outline()} layer during rendering so
#'   that clusters are highlighted on each slice. By default, distinct colors are assigned to each
#'   cluster using a categorical palette, but a single fixed \code{outline_color} (without a legend)
#'   or a custom \code{outline_scale} (e.g., \code{scale_fill_manual()}) can also be provided. The
#'   outline thickness can be controlled via \code{outline_size}.
#'
#'   The neighborhood connectivity parameter (\code{nn}) controls how voxels are considered
#'   connected:
#'   \itemize{
#'     \item \code{nn=1} (6-connectivity): Only voxels sharing a face are connected
#'     \item \code{nn=2} (18-connectivity): Voxels sharing a face or edge are connected
#'     \item \code{nn=3} (26-connectivity): Voxels sharing a face, edge, or corner are connected
#'   }
#'
#' @examples
#' \dontrun{
#'   # Pathway 1: put the complete expression directly in cluster_slices()
#'   t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
#'   overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#'
#'   inline_plot <- ggbrain() +
#'     images(c(underlay = t1, overlay = overlay)) +
#'     slices(cluster_slices(
#'       definition = "overlay[abs(overlay) > 2.5]",
#'       nclusters = 4,
#'       min_clust_size = 50,
#'       plane = "axial"
#'     )) +
#'     geom_brain("underlay") +
#'     geom_brain(definition = "overlay[abs(overlay) > 2.5]")
#'
#'   # Pathway 2: define a reusable contrast upstream, then reference its name
#'   defined_plot <- ggbrain() +
#'     images(c(underlay = t1, overlay = overlay)) +
#'     define(active := overlay[abs(overlay) > 2.5]) +
#'     slices(cluster_slices(
#'       definition = "active",
#'       nclusters = 4,
#'       min_clust_size = 50,
#'       plane = "axial"
#'     )) +
#'     geom_brain("underlay") +
#'     geom_brain("active")
#' }
#'
#' @importFrom checkmate assert_count assert_choice assert_string assert_class
#' @export
cluster_slices <- function(images = NULL, layer = NULL, definition = NULL,
                           nclusters = 10, min_clust_size = 1, plane = "axial", nn = 3,
                           outline = FALSE, outline_color = NULL, outline_size = 1L,
                           outline_scale = NULL, outline_show_legend = NULL,
                           sided = c("bisided", "two_sided"),
                           slice_at = c("center_of_mass", "peak", "nearest"), stat = NULL) {
  if (!is.null(stat)) {
    checkmate::assert_string(stat, min.chars = 1L)
    if (!is.null(images) || !is.null(layer) || !is.null(definition)) {
      stop("Use 'stat' without 'images', 'layer' or 'definition'.")
    }
    if (!missing(nn) || !missing(sided) || !missing(min_clust_size)) {
      stop("Set nn, sided and min_clust_size in stat_clusters().")
    }
  }
  # Validate mutually exclusive arguments
  if (!is.null(layer) && !is.null(definition)) {
    stop("Specify either 'layer' or 'definition', not both.")
  }
  if (is.null(stat) && is.null(layer) && is.null(definition)) {
    stop("Must specify either 'layer' (name of a geom_brain layer) or 'definition' (a contrast string).")
  }

  # Validate other arguments
  checkmate::assert_count(nclusters, positive = TRUE)
  checkmate::assert_count(min_clust_size, positive = TRUE)
  plane <- tolower(plane)
  checkmate::assert_choice(plane, c("axial", "sagittal", "coronal", "x", "y", "z"))
  plane <- switch(plane, x = "sagittal", y = "coronal", z = "axial", plane)
  checkmate::assert_choice(nn, c(1L, 2L, 3L))
  sided <- normalize_cluster_sided(sided)
  slice_at <- match.arg(slice_at)
  checkmate::assert_logical(outline, len = 1L)
  checkmate::assert_integerish(outline_size, lower = 1L, len = 1L)
  checkmate::assert_character(outline_color, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_class(outline_scale, "Scale", null.ok = TRUE)
  checkmate::assert_logical(outline_show_legend, len = 1L, null.ok = TRUE)

  if (!is.null(outline_color) && length(outline_color) > 1L) {
    stop("outline_color must be a single value when using cluster_slices(outline = TRUE).")
  }
  if (!is.null(outline_scale) && !is.null(outline_color)) {
    stop("outline_color and outline_scale are mutually exclusive. Use outline_color for a fixed outline, or outline_scale with mapped outlines.")
  }

  # Determine if we can compute now or must defer
  can_compute_now <- !is.null(images) && !is.null(definition)

  if (can_compute_now) {
    # We have everything needed - compute slice locations now
    ret <- compute_cluster_slices(images, definition, nclusters, min_clust_size, plane, nn,
      outline = outline, outline_color = outline_color, outline_size = outline_size,
      outline_scale = outline_scale, outline_show_legend = outline_show_legend, sided = sided,
      slice_at = slice_at)
  } else {
    # Return a deferred specification to be resolved during render()
    ret <- structure(
      list(
        stat = stat,
        layer = layer,
        definition = definition,
        nclusters = nclusters,
        min_clust_size = min_clust_size,
        plane = plane,
        nn = nn,
        sided = sided,
        slice_at = slice_at,
        outline = outline,
        outline_color = outline_color,
        outline_size = outline_size,
        outline_scale = outline_scale,
        outline_show_legend = outline_show_legend
      ),
      class = "cluster_slices_spec"
    )
  }

  return(ret)
}


#' Internal function to compute cluster slice locations
#'
#' @param images A ggbrain_images object or named character vector of image paths
#' @param definition The definition/contrast string to apply
#' @param nclusters Maximum number of clusters
#' @param min_clust_size Minimum cluster size in voxels
#' @param plane The plane for slice selection
#' @param nn Neighborhood connectivity (1, 2, or 3)
#' @param sided Sidedness for clustering thresholded images. See \code{cluster_slices()}.
#' @param analysis Optional precomputed native clustering result.
#' @inheritParams cluster_slices
#' @param contrasts Optional named character strings containing numeric/logical contrast expressions.
#' @return A list with elements: coordinates (character vector of slice coords) and
#'   cluster_data (data.frame with cluster details). When outlines are requested, the list
#'   also includes \code{labeled_volume} (cluster ids restricted to the top clusters),
#'   \code{outline_palette} (colors for each cluster), \code{outline_scale} (ggplot2 scale, if provided),
#'   \code{outline_size} (integer), and \code{outline_show_legend} (logical).
#' @keywords internal
compute_cluster_slices <- function(images, definition, nclusters, min_clust_size, plane, nn,
  outline = FALSE, outline_color = NULL, outline_size = 1L, outline_scale = NULL, outline_show_legend = NULL,
  sided = c("bisided", "two_sided"), contrasts = NULL, slice_at = "center_of_mass", analysis = NULL) {
  sided <- normalize_cluster_sided(sided)
  select_voxel <- slice_at != "center_of_mass"
  return_labels <- isTRUE(outline) || select_voxel

  # 1. Get the ggbrain_images object
  if (inherits(images, "character")) {
    img_obj <- ggbrain_images$new(images)
  } else if (inherits(images, "ggbrain_images")) {
    img_obj <- images$clone(deep = TRUE)
  } else {
    stop("images must be a character vector of file paths or a ggbrain_images object")
  }

  if (is.null(analysis)) {
    analysis <- compute_clusters_3d(img_obj, definition, contrasts, min_clust_size, nn, sided, return_labels)
  }
  cluster_info <- analysis$info
  labeled_volume <- analysis$labels
  contrast_values <- analysis$values
  reference_image <- analysis$reference_image

  if (nrow(cluster_info) == 0) {
    warning("No clusters found meeting the size criterion. Returning empty slice specification.")
    cluster_data <- data.frame(
      cluster_id = integer(0), size = integer(0), cluster_index = integer(0),
      side = character(0),
      com_i = numeric(0), com_j = numeric(0), com_k = numeric(0),
      com_x = numeric(0), com_y = numeric(0), com_z = numeric(0),
      slice_coord = character(0), outline_color = character(0), stringsAsFactors = FALSE
    )
    if (select_voxel) {
      cluster_data$slice_i <- integer(0)
      cluster_data$slice_j <- integer(0)
      cluster_data$slice_k <- integer(0)
      cluster_data$slice_value <- numeric(0)
    }
    return(list(
      coordinates = character(0),
      cluster_data = cluster_data,
      labeled_volume = NULL,
      outline_palette = NULL,
      outline_size = outline_size,
      reference_image = reference_image
    ))
  }

  # 4. Select top clusters by size
  cluster_info <- cluster_info[order(-cluster_info$size), ]
  top_clusters <- head(cluster_info, nclusters)
  top_clusters$cluster_index <- seq_len(nrow(top_clusters))
  if (nrow(top_clusters) < nclusters) {
    warning(glue::glue(
      "Only {nrow(top_clusters)} cluster(s) found (requested {nclusters}). Consider thresholding or lowering min_clust_size."
    ))
  }

  # 5. Get the NIfTI header for coordinate transformation
  nii_head <- img_obj$get_headers(img_names = reference_image, drop = TRUE)

  # 6. Convert voxel coordinates to world coordinates
  # Center of mass in voxel space (1-indexed for R)
  com_voxels <- as.matrix(top_clusters[, c("com_i", "com_j", "com_k")])
  affine_mm <- nifti_affine_mm(nii_head)
  com_world <- RNifti::voxelToWorld(com_voxels, affine_mm)
  if (is.null(dim(com_world))) {
    com_world <- matrix(com_world, ncol = 3, byrow = TRUE)
  }

  # Add world coordinates to cluster data
  top_clusters$com_x <- com_world[, 1]
  top_clusters$com_y <- com_world[, 2]
  top_clusters$com_z <- com_world[, 3]

  # Use voxel indices for in-cluster locations so rounding millimeters cannot move the slice.
  coord_idx <- switch(plane, sagittal = 1, coronal = 2, axial = 3)
  if (select_voxel) {
    if (slice_at == "peak" && !is.null(analysis$report)) {
      peaks <- analysis$report$clusters
      voxels <- as.matrix(peaks[top_clusters$cluster_index, c("peak_i", "peak_j", "peak_k")])
    } else {
      indices <- select_cluster_voxels(
        labeled_volume, top_clusters$cluster_id, contrast_values, com_voxels, affine_mm, slice_at
      )
      voxels <- arrayInd(indices, dim(labeled_volume))
    }
    top_clusters$slice_i <- voxels[, 1L]
    top_clusters$slice_j <- voxels[, 2L]
    top_clusters$slice_k <- voxels[, 3L]
    top_clusters$slice_value <- as.numeric(contrast_values[voxels])
    slice_coords <- sprintf("%s = %d", c("i", "j", "k")[coord_idx], voxels[, coord_idx])
  } else {
    extent <- (img_obj$dim()[coord_idx] - 1) * affine_mm[coord_idx, coord_idx]
    bounds <- sort(affine_mm[coord_idx, 4L] + c(0, extent))
    world <- com_world[, coord_idx]
    coord_vals <- round(world, 1)
    # Keep reporting millimeters on cardinal grids, including centers at a rounded edge.
    coord_vals <- pmin(bounds[2L], pmax(bounds[1L], coord_vals))
    slice_coords <- sprintf("%s = %s", c("x", "y", "z")[coord_idx], coord_vals)

    # An oblique plane cannot be selected by one world coordinate. Also avoid
    # clamping an unrounded center outside the affine bounds beyond float32 noise.
    use_voxel <- noncardinal_axes(affine_mm)[coord_idx] |
      world < bounds[1L] - 1e-4 | world > bounds[2L] + 1e-4
    slice_coords[use_voxel] <- sprintf("%s = %d", c("i", "j", "k")[coord_idx],
                                       round(com_voxels[use_voxel, coord_idx]))
  }

  top_clusters$slice_coord <- slice_coords

  # If requested, build a labeled volume for the selected clusters only
  if (isTRUE(outline) && !is.null(labeled_volume)) {
    vol_dims <- dim(labeled_volume)
    keep_ids <- top_clusters$cluster_id
    if (length(keep_ids) == 0L) {
      labeled_volume <- NULL
    } else {
      labeled_volume[!(labeled_volume %in% keep_ids)] <- NA_integer_
      id_map <- setNames(seq_along(keep_ids), keep_ids)
      labeled_volume <- id_map[as.character(labeled_volume)]
      labeled_volume <- array(as.integer(labeled_volume), dim = vol_dims)
    }
  } else {
    labeled_volume <- NULL
  }

  outline_palette <- NULL
  if (isTRUE(outline) && nrow(top_clusters) > 0L && is.null(outline_scale)) {
    n_pal <- nrow(top_clusters)
    if (is.null(outline_color)) {
      outline_palette <- grDevices::hcl.colors(n_pal, palette = "Dark 3")
    } else if (length(outline_color) == 1L) {
      outline_palette <- rep(outline_color, n_pal)
    }
    top_clusters$outline_color <- outline_palette[seq_len(nrow(top_clusters))]
  }

  # Remove duplicates from slice_coords for plotting (but keep full cluster data)
  unique_coords <- unique(slice_coords)

  return(list(
    coordinates = unique_coords,
    cluster_data = top_clusters,
    labeled_volume = labeled_volume,
    outline_palette = outline_palette,
    outline_size = outline_size,
    outline_scale = outline_scale,
    outline_show_legend = outline_show_legend,
    reference_image = reference_image
  ))
}


select_cluster_voxels <- function(labels, cluster_ids, values, centers, affine_mm, slice_at) {
  indices <- which(labels %in% cluster_ids)
  by_cluster <- split(indices, factor(labels[indices], levels = cluster_ids))
  if (slice_at == "peak") {
    return(vapply(by_cluster, function(voxels) voxels[which.max(abs(values[voxels]))], numeric(1)))
  }

  # Convert voxel offsets to millimeter offsets, including anisotropy and affine shear.
  linear_transform <- affine_mm[1:3, 1:3, drop = FALSE]
  vapply(seq_along(by_cluster), function(i) {
    voxels <- by_cluster[[i]]
    offsets <- sweep(arrayInd(voxels, dim(labels)), 2L, centers[i, ], "-")
    distance_squared <- rowSums((offsets %*% t(linear_transform))^2)
    voxels[which.min(distance_squared)]
  }, numeric(1))
}


normalize_cluster_sided <- function(sided) {
  if (length(sided) > 1L) sided <- sided[[1L]]
  sided <- match.arg(sided, c("bisided", "bi_sided", "bi-sided", "two_sided", "two-sided", "2sided", "2-sided"))
  if (sided %in% c("bisided", "bi_sided", "bi-sided")) {
    "bisided"
  } else {
    "two_sided"
  }
}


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


#' Check if an object is a cluster_slices_spec
#'
#' @param x Object to check
#' @return TRUE if x is a cluster_slices_spec, FALSE otherwise
#' @keywords internal
is_cluster_slices_spec <- function(x) {
  inherits(x, "cluster_slices_spec")
}


#' Resolve a deferred cluster_slices_spec
#'
#' @param stats Named list of resolved cluster statistics.
#' @param spec A cluster_slices_spec object
#' @param images A ggbrain_images object
#' @param layers A list of ggbrain_layer objects (optional, for layer reference)
#' @param contrasts Optional named character contrast definitions.
#' @return A list with elements: coordinates (character vector) and cluster_data (data.frame)
#' @keywords internal
resolve_cluster_slices <- function(spec, images, layers = NULL, contrasts = NULL, stats = list()) {
  checkmate::assert_class(spec, "cluster_slices_spec")
  checkmate::assert_class(images, "ggbrain_images")

  # Determine the definition to use
  if (!is.null(spec$layer)) {
    # Look up definition from layers
    if (is.null(layers)) {
      stop("Cannot resolve layer reference without layers provided")
    }

    layer_names <- sapply(layers, function(l) l$name)
    layer_idx <- which(layer_names == spec$layer)

    if (length(layer_idx) == 0) {
      stop(glue::glue(
        "Layer '{spec$layer}' not found. Available layers: {paste(layer_names, collapse=', ')}"
      ))
    }

    definition <- layers[[layer_idx[1]]]$definition
  } else {
    definition <- spec$definition
  }

  # Now compute the cluster slices (returns list with coordinates and cluster_data)
  # For clusterized layers, always request a labeled volume (outline mask) even if outline is FALSE.
  outline_flag <- if (identical(spec$action, "clusterized")) TRUE else isTRUE(spec$outline)
  compute_cluster_slices(
    images = images,
    analysis = if (!is.null(spec$stat)) get_cluster_stat(stats, spec$stat),
    definition = definition,
    nclusters = spec$nclusters,
    min_clust_size = spec$min_clust_size,
    plane = spec$plane,
    nn = spec$nn,
    sided = spec$sided %||% "bisided",
    outline = outline_flag,
    outline_color = spec$outline_color,
    outline_size = spec$outline_size,
    outline_scale = spec$outline_scale,
    outline_show_legend = spec$outline_show_legend,
    contrasts = contrasts,
    slice_at = spec$slice_at %||% "center_of_mass"
  )
}
