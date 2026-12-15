#' Define connected regions on the native voxel grid
#'
#' Use this operation on the right of an assignment in \code{define()} to name
#' a membership image and its cluster properties. Clusters are computed on the native grid before slice selection and interpolation.
#' Each render or table call computes the components once per statistic. A named
#' result acts like a labelled image, with missing values outside retained clusters.
#' Its integer values are the \code{cluster_index} in \code{\link{cluster_table}()},
#' ranked by decreasing size with ties broken by component ID.
#'
#' Map \code{cluster_id} (factor), \code{cluster_label} (ID and voxel count),
#' \code{rank} (integer), \code{side},
#' \code{hemisphere}, \code{voxels}, \code{volume_mm3}, \code{peak_value},
#' \code{mean_value}, peak and center coordinates (\code{peak_x}, \code{com_x},
#' and corresponding y and z), or peak indices (\code{peak_i}, \code{peak_j},
#' \code{peak_k}). In expressions prefix columns with the statistic name,
#' e.g. \code{regions.voxels}. Filtering preserves the original IDs.
#'
#' @param x An unquoted image name, named contrast or numeric/logical volume
#'   expression. A literal string can also supply the expression.
#'   Subset a signed image to retain its values for peak and mean calculations.
#' @param min_clust_size Smallest component to retain, in voxels.
#' @param nn Connectivity by face (1), face or edge (2), or face, edge or corner (3).
#' @param sided Separate positive and negative components (\code{"bisided"}) or
#'   connect adjacent voxels regardless of sign (\code{"two_sided"}).
#' @return A deferred clustering specification for \code{define(regions := cluster_voxels(x))}.
#' @seealso \code{\link{subcluster_voxels}()}, \code{\link{cluster_slices}()}, \code{\link{annotate_crosshairs}()}
#' @examples
#' path <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#' brain <- ggbrain() + images(c(z = path)) +
#'   define(regions := cluster_voxels(z[z != 0], min_clust_size = 40, nn = 1))
#' cluster_table(brain, stat = "regions")
#' p <- brain + slices(cluster_slices(stat = "regions", n = 3, at = "peak")) +
#'   geom_brain("regions")
#' @export
cluster_voxels <- function(x, min_clust_size = 1L, nn = 3L,
                           sided = c("bisided", "two_sided")) {
  if (missing(x)) stop("Supply an image or volume expression to cluster_voxels().")
  expr <- substitute(x)
  definition <- if (is.character(expr)) expr else paste(deparse(expr, backtick = TRUE), collapse = " ")
  checkmate::assert_string(definition, min.chars = 1L)
  checkmate::assert_count(min_clust_size, positive = TRUE)
  checkmate::assert_choice(nn, 1:3)
  structure(
    list(definition = definition, min_clust_size = min_clust_size, nn = nn, sided = match.arg(sided)),
    class = "ggbrain_cluster_spec"
  )
}

validate_cluster_n <- function(n) {
  if (identical(unname(n), Inf)) return(Inf)
  if (!checkmate::test_count(n, positive = TRUE)) {
    stop("n must be a positive integer or Inf.")
  }
  # test_count() tolerates floating-point error just below an integer.
  as.integer(round(n))
}

compute_clusters_3d <- function(img_obj, definition, contrasts, min_clust_size, nn, sided) {
  evaluated <- evaluate_definition_3d(img_obj, definition, contrasts = contrasts)
  contrast_values <- evaluated$values
  masked_vol <- evaluated$mask
  reference_image <- evaluated$reference_image

  if (identical(sided, "bisided")) {
    cluster_info <- find_bisided_3d_clusters(
      masked_vol, contrast_values, min_size = min_clust_size, nn = nn,
      return_labels = TRUE, zero_tol = img_obj$zero_tol
    )
  } else {
    cluster_info <- find_3d_clusters(
      masked_vol, min_size = min_clust_size, nn = nn, return_labels = TRUE
    )
    cluster_info$side <- rep("two_sided", nrow(cluster_info))
  }

  labeled_volume <- attr(cluster_info, "labeled_volume")
  attr(cluster_info, "labeled_volume") <- NULL
  list(info = cluster_info, labels = labeled_volume, values = contrast_values,
       reference_image = reference_image)
}

get_cluster_stat <- function(stats, name) {
  if (is.null(stats[[name]])) stop("Unknown cluster statistic '", name, "'. Define it with define(regions := cluster_voxels(image)) first.")
  stats[[name]]
}

resolve_cluster_stats <- function(x, img) {
  specs <- x$ggb_cluster_stats
  if (!length(specs)) return(list())
  contrasts <- merge_contrast_definitions(img$contrasts, x$ggb_contrasts, as_list = TRUE) %||% list()
  images <- img$get_image_names()
  conflicts <- intersect(names(specs), c(images, names(contrasts)))
  if (length(conflicts)) stop("Statistic name already used by an image or contrast: ", paste(conflicts, collapse = ", "))

  # Sort contrasts and statistics together so a contrast can bridge two statistics.
  definitions <- c(contrasts, lapply(specs, `[[`, "definition"))
  ordered <- contrast_updates(list(), definitions, images, stats = names(specs))
  stats <- list()
  for (nm in intersect(names(ordered), names(specs))) {
    sp <- specs[[nm]]
    if (inherits(sp, "ggbrain_subcluster_spec")) {
      parent_spec <- specs[[sp$parent]]
      if (is.null(parent_spec) || inherits(parent_spec, "ggbrain_subcluster_spec")) {
        stop("Parent '", sp$parent, "' must name a cluster_voxels() definition.")
      }
      result <- compute_subclusters_3d(img, sp, stats[[sp$parent]], x$ggb_contrasts, parent_spec$nn)
    } else {
      result <- compute_clusters_3d(img, sp$definition, x$ggb_contrasts, sp$min_clust_size, sp$nn, sp$sided)
    }
    info <- result$info
    info <- info[order(-info$size, info$cluster_id), , drop = FALSE]
    # Translate component IDs to the same size ranks used in reports and slices.
    result$labels <- array(match(as.vector(result$labels), info$cluster_id), dim = img$dim())
    info$cluster_id <- seq_len(nrow(info))
    if ("parent_index" %in% names(info)) {
      info$subcluster_index <- as.integer(stats::ave(info$cluster_id, info$parent_index, FUN = seq_along))
      info$subcluster_id <- if (nrow(info)) {
        paste0(info$parent_index, subcluster_suffix(info$subcluster_index))
      } else character()
    }
    result$info <- info
    result$affine_mm <- nifti_affine_mm(img$get_headers(result$reference_image, drop = TRUE))
    result$report <- summarize_clusters(result)
    lookup <- as.data.frame(result$report$clusters)
    lookup$value <- lookup$rank <- lookup$cluster_index
    lookup$cluster_id <- factor(lookup$rank)
    display_id <- lookup$subcluster_id %||% lookup$rank
    if (!is.null(lookup$subcluster_id)) {
      lookup$subcluster_id <- factor(display_id, levels = display_id)
    }
    labels <- sprintf("%s: %d %s", display_id, lookup$voxels,
                      ifelse(lookup$voxels == 1L, "voxel", "voxels"))
    lookup$cluster_label <- factor(labels, levels = labels)
    lookup$label <- as.character(display_id)
    attr(lookup, "categorical_fill_column") <- if (is.null(lookup$subcluster_id)) "cluster_id" else "subcluster_id"
    img$add_array_as_image(result$labels, name = nm,
                           reference = img$get_images(result$reference_image, drop = TRUE))
    do.call(img$add_labels, setNames(list(lookup), nm))
    stats[[nm]] <- result
  }
  stats
}
