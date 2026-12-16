#' Annotate crosshairs at world coordinates or cluster locations
#'
#' All arms of a crosshair draw together at the position of this call in
#' the [ggbrain()] specification. Add crosshairs after the anatomical layer
#' and before an overlay to let the overlay cover the lines.
#'
#' @param xyz A numeric matrix, data.frame, or named numeric vector with elements \code{x}, \code{y},
#'   and \code{z} giving world-space coordinates (in mm) at which to draw crosshairs (e.g.,
#'   \code{c(x = 0, y = 0, z = 20)} or \code{data.frame(x = 0, y = 0, z = NA)}).
#' @param color Line color. By default, crosshairs inherit the panel's text color.
#'   Unless you set `text_color`, this is `"gray10"` on light backgrounds and
#'   `"gray90"` on dark backgrounds, based on each panel's `bg_color`.
#' @param linewidth Width of the central line, excluding its outline. Defaults to 0.65.
#' @param alpha Line opacity from 0 (transparent) to 1 (opaque). Defaults to 0.7.
#' @param linetype Line type. Defaults to `"solid"`.
#' @param tol Tolerance (in mm) for matching a coordinate to a displayed slice along its
#'   slicing axis (and as a minimum in-plane edge tolerance) when using `xyz`. Default: 1.
#' @param ... Additional arguments passed to `ggplot2::annotate` for the crosshair segments.
#' @param stat Name assigned by [define()] to a [cluster_voxels()] or [subcluster_voxels()] result. Supply either `stat` or `xyz`.
#' @param at Location for each retained cluster, independent of slice selection.
#'   Defaults to `"peak"`. See [cluster_slices()] for `"center_of_mass"` and `"nearest"`.
#' @param n Maximum number of clusters to mark when using `stat`, ranked by decreasing
#'   voxel count (positive integer or `Inf`). Defaults to `Inf` (mark every retained cluster).
#' @param gap Radius in image millimeters to leave clear around the focus. The
#'   default of 6 leaves a 12 mm opening. Arms shorter than the gap are omitted.
#'   Use a smaller radius for tight crops or `gap = 0` for intersecting lines.
#' @param outline_width Width of a contrasting border on each side of the line,
#'   in the same units as `linewidth`. Defaults to 0.15. Set to 0 to disable
#'   the border. The border is white for dark lines and black for light lines.
#'
#' @details
#' Crosshairs are drawn on slices whose slicing axis (e.g., z for axial) falls within
#' `tol` mm of the requested coordinate. If the coordinate on the slicing axis is `NA`,
#' the crosshair is shown on all slices along that axis where the remaining two axes match.
#' For example, `c(x = 0, y = 0, z = NA)` will show a crosshair on every axial slice where
#' x/y = 0 falls within the displayed slice bounds (within half a voxel or `tol` mm of the
#' nearest displayed voxel). In-plane coordinates outside a slice's displayed extent are
#' omitted rather than clamped to the slice edge. Coordinates are provided in world space
#' to match the `slices()` API.
#'
#' Each selected cluster location is marked on every displayed slice through its native
#' voxel. When `n` is finite, only the `n` largest clusters are marked (matching the size
#' ranking of [cluster_slices()] and [cluster_table()]). Multiple clusters can contribute
#' crosshairs to one slice. On a continuously resampled grid, the center can lie
#' between display pixels. With nearest-neighbor resizing, the crosshair is
#' centered on the displayed block of pixels for the closest voxel.
#'
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#'
#' # Show crosshairs on any axial slice at x/y = 0
#' gg_obj <- ggbrain() +
#'   images(c(underlay = t1)) +
#'   slices(c("z = 20", "z = 40")) +
#'   geom_brain("underlay") +
#'   annotate_crosshairs(c(x = 0, y = 0, z = NA))
#'
#' @return A `ggb` object with action "add_annotations"
#' @export
annotate_crosshairs <- function(xyz = NULL, color = NULL, linewidth = 0.65, alpha = 0.7,
                                linetype = "solid", tol = 1, ..., at = NULL, stat = NULL,
                                n = Inf, gap = 6, outline_width = 0.15) {
  n <- validate_cluster_n(n)
  if (!is.null(stat)) {
    checkmate::assert_string(stat, min.chars = 1L)
    at <- at %||% "peak"
    checkmate::assert_choice(at, c("peak", "center_of_mass", "nearest"))
  } else {
    if (!is.null(at)) stop("Supply a named 'stat' when using 'at'.")
    if (is.finite(n)) stop("Supply a named 'stat' when using 'n'.")
  }
  checkmate::assert_number(tol, lower = 0, finite = TRUE)
  checkmate::assert_number(gap, lower = 0, finite = TRUE)
  checkmate::assert_number(outline_width, lower = 0, finite = TRUE)
  if (!is.null(at) && !is.null(xyz)) {
    stop("Arguments 'xyz' and 'stat' are mutually exclusive.")
  }
  if (is.null(xyz) && is.null(at)) return(ggb$new())

  extra <- list(...)
  if (outline_width > 0) extra$outline_width <- outline_width
  if ("colour" %in% names(extra)) {
    color <- extra$colour
    extra$colour <- NULL
  }
  checkmate::assert_string(color, null.ok = TRUE)

  if (!is.null(xyz)) {
    if (is.matrix(xyz)) {
      xyz <- as.data.frame(xyz)
    } else if (is.atomic(xyz) && !is.array(xyz)) {
      if (!is.numeric(xyz) && !all(is.na(xyz))) {
        stop("Vector 'xyz' must contain numeric coordinates (with optional NAs).")
      }
      if (is.null(names(xyz)) || !all(c("x", "y", "z") %in% names(xyz))) {
        stop("Vector 'xyz' must be named with elements 'x', 'y', and 'z' (e.g., c(x = 0, y = 0, z = 20)).")
      }
      checkmate::assert_names(names(xyz), type = "unique")
      xyz <- as.data.frame(as.list(xyz[c("x", "y", "z")]), stringsAsFactors = FALSE)
    }
    checkmate::assert_data_frame(xyz)
    checkmate::assert_subset(c("x", "y", "z"), names(xyz))
    xyz <- xyz[, c("x", "y", "z"), drop = FALSE]
    xyz[] <- lapply(xyz, as.numeric)
  }

  params <- list(
    xyz = xyz,
    at = at,
    stat = stat,
    n = n,
    color = color,
    linewidth = linewidth,
    alpha = alpha,
    linetype = linetype,
    gap = gap,
    tol = tol,
    extra = extra
  )

  ggb$new(annotations = list(list(crosshair_params = params)), action = "add_annotations")
}

# Internal helper: build crosshair annotations for a given slice
crosshair_annotations_for_slice <- function(slices_obj, slice_index, xyz, color = NULL, linewidth = 0.65, alpha = 0.7,
                                            linetype = "solid", tol = 1, extra = NULL, ijk = NULL, gap = 6) {
  grid <- slices_obj$slice_grid[[slice_index]]
  positions <- ijk %||% xyz
  if (is.null(grid) || NROW(positions) == 0L) return(NULL)

  # Both coordinate systems store the slicing and in-plane axes in the same order.
  axes <- switch(
    grid$plane,
    sagittal = c(1L, 2L, 3L),
    coronal = c(2L, 1L, 3L),
    axial = c(3L, 1L, 2L),
    stop("Unknown plane: ", grid$plane)
  )
  axis_vals <- positions[[axes[1L]]]
  in_plane_tol <- function(vec, tol_val) {
    vals <- unique(vec[!is.na(vec)])
    if (length(vals) >= 2L) {
      diffs <- sort(abs(diff(vals)))
      step <- diffs[(length(diffs) + 1L) %/% 2L]
      max(step / 2, tol_val) + 1e-4
    } else {
      tol_val + 1e-4
    }
  }

  if (is.null(ijk)) {
    axis_match <- is.na(axis_vals) | abs(axis_vals - grid$slice_coord_world) <= tol
    dim1 <- grid$dim1_world
    dim2 <- grid$dim2_world
    dim1_tol <- in_plane_tol(dim1, tol)
    dim2_tol <- in_plane_tol(dim2, tol)
  } else {
    axis_match <- axis_vals == grid$slice_number
    dim1 <- grid$dim1_vox
    dim2 <- grid$dim2_vox
    # A peak may lie between resampled centres or in a single-pixel slice.
    # Check against the source crop before projecting to display coordinates.
    bounds <- grid$voxel_bounds %||% list(range(dim1, na.rm = TRUE), range(dim2, na.rm = TRUE))
    axis_match <- axis_match &
      positions[[axes[2L]]] >= bounds[[1L]][1L] & positions[[axes[2L]]] <= bounds[[1L]][2L] &
      positions[[axes[3L]]] >= bounds[[2L]][1L] & positions[[axes[3L]]] <= bounds[[2L]][2L]
    dim1_tol <- NULL
    dim2_tol <- NULL
  }
  keep <- which(axis_match)
  if (!length(keep)) return(NULL)

  display_index <- function(vec, target, max_dist = NULL) {
    valid <- which(!is.na(vec))
    if (!length(valid)) return(NA_real_)
    vals <- vec[valid]
    dists <- abs(vals - target)
    best <- which.min(dists)
    if (!is.null(max_dist) && dists[best] > max_dist) return(NA_real_)
    # Padding has no coordinates. Keep its offset and center even-sized blocks
    # between their middle pixels. Continuous axes can run in either direction.
    if (isTRUE(grid$nearest) || vals[1L] == vals[length(vals)]) {
      return(mean(valid[vals == vals[best]]))
    }
    stats::approx(vals, valid, xout = target, rule = 2)$y
  }

  base_args <- list(
    color = color,
    linewidth = linewidth,
    alpha = alpha,
    linetype = linetype,
    allow_oob = TRUE
  )
  extra_args <- extra %||% list()
  if (length(extra_args) > 0L) {
    if ("colour" %in% names(extra_args)) {
      base_args$color <- extra_args$colour
      extra_args$colour <- NULL
    }
    if ("color" %in% names(extra_args)) {
      base_args$color <- extra_args$color
      extra_args$color <- NULL
    }
    reserved <- c("geom", "x", "xend", "y", "yend")
    extra_args[intersect(names(extra_args), reserved)] <- NULL
    overlap <- intersect(names(extra_args), names(base_args))
    if (length(overlap) > 0L) base_args[overlap] <- NULL
    seg_args <- c(base_args, extra_args)
  } else {
    seg_args <- base_args
  }
  seg_args <- seg_args[!vapply(seg_args, is.null, logical(1L))]
  seg_tbl <- tibble::as_tibble(seg_args)

  ann_list <- lapply(keep, function(idx) {
    dim1_target <- positions[[axes[2L]]][idx]
    dim2_target <- positions[[axes[3L]]][idx]

    if (is.na(dim1_target) || is.na(dim2_target)) return(NULL) # need both in-plane coords

    x_idx <- display_index(dim1, dim1_target, max_dist = dim1_tol)
    y_idx <- display_index(dim2, dim2_target, max_dist = dim2_tol)
    if (is.na(x_idx) || is.na(y_idx)) return(NULL)

    if (gap == 0) {
      segments <- tibble::tibble(
        geom = "segment", x = c(x_idx, 1), xend = c(x_idx, grid$dim1_len),
        y = c(1, y_idx), yend = c(grid$dim2_len, y_idx)
      )
    } else {
      # Start every arm at the opening so even dashed lines have a fixed phase.
      radius <- gap / grid$pixel_spacing
      segments <- tibble::tibble(
        geom = "segment",
        x = c(x_idx, x_idx, x_idx - radius[1L], x_idx + radius[1L]),
        xend = c(x_idx, x_idx, 1, grid$dim1_len),
        y = c(y_idx - radius[2L], y_idx + radius[2L], y_idx, y_idx),
        yend = c(1, grid$dim2_len, y_idx, y_idx)
      )
      # Omit arms that would run backwards or have zero length at a crop edge.
      visible <- c(segments$y[1] > 1, segments$y[2] < grid$dim2_len,
                   segments$x[3] > 1, segments$x[4] < grid$dim1_len)
      if (!any(visible)) return(NULL)
      segments <- segments[visible, ]
    }
    dplyr::bind_cols(segments, seg_tbl)
  })

  ret <- dplyr::bind_rows(ann_list)
  if (nrow(ret) == 0L) return(NULL)
  if (!is.null(extra_args$outline_width)) ret$geom <- "outlined_crosshair"
  ret
}

# Each annotation is one axis-aligned segment. Offset its edges in physical
# units so resizing the panel never changes their thickness or the focus gap.
GeomOutlinedCrosshair <- ggplot2::ggproto("GeomOutlinedCrosshair", ggplot2::GeomSegment,
  draw_panel = function(data, panel_params, coord, outline_width, arrow = NULL,
                        arrow.fill = NULL, lineend = "butt", linejoin = "round", na.rm = FALSE) {
    line <- ggplot2::GeomSegment$draw_panel(
      data, panel_params, coord, arrow = arrow, arrow.fill = arrow.fill,
      lineend = lineend, linejoin = linejoin, na.rm = na.rm
    )
    if (!inherits(line, "segments")) return(line)

    # Thin side strokes leave the translucent center untouched. Devices scale
    # dash lengths by line width, so offset full-width copies for broken lines.
    solid <- data$linetype %in% c("solid", "1")
    edge_width <- outline_width * ggplot2::.pt
    offset <- if (solid) (line$gp$lwd + edge_width) / 2 else edge_width
    # R graphics devices express line widths in multiples of 1/96 inch.
    shift <- grid::unit(c(-offset, offset) / 96, "inches")
    edge <- line
    edge$name <- paste0(line$name, ".outline")
    edge$arrow <- NULL
    if (solid) edge$gp$lwd <- edge_width
    contrast <- infer_text_color_from_bg(data$colour, light = "white", dark = "black", threshold = 0.179)
    edge$gp$col <- ggplot2::alpha(contrast, data$alpha)
    if (data$x == data$xend) {
      edge$x0 <- edge$x0 + shift
      edge$x1 <- edge$x1 + shift
    } else {
      edge$y0 <- edge$y0 + shift
      edge$y1 <- edge$y1 + shift
    }
    grid::grobTree(edge, line)
  }
)
