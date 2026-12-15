#' Annotate orientation labels (L/R/A/P/S/I) on each panel using NIfTI header info
#'
#' @param size Text size passed to ggplot2::annotate
#' @param color Text color passed to ggplot2::annotate. If NULL, defaults to the panel text color.
#' @param offset Offset to nudge labels away from the outer edge of the slice raster. Can be scalar or length 4
#'   (left, right, bottom, top). Numeric values are in pixel units; percentage strings (e.g., `"3%"`, `"10%"`)
#'   are interpreted relative to the slice raster width (left/right) or height (bottom/top). Use `0` to place
#'   labels flush against the outer pixel boundary, or negative values to nudge labels inward. Default: `"3%"`.
#' @param show Character vector controlling which orientation labels to display (case-insensitive).
#'   Accepts anatomical directions \code{c("A", "P", "I", "S", "L", "R")}, panel-edge keywords
#'   \code{"horizontal"} (left/right edges of each panel: P/A on sagittal, L/R on axial and coronal)
#'   and \code{"vertical"} (bottom/top edges: I/S on sagittal and coronal, P/A on axial), or
#'   \code{"all"} (default) to show all four edges. Keywords and anatomical directions may be combined
#'   (e.g., \code{c("horizontal", "S")}).
#' @param ... Additional arguments passed to ggplot2::annotate (e.g., fontface)
#' @param plane Optional character vector restricting orientation labels to specific anatomical planes:
#'   one or more of \code{"sagittal"}, \code{"coronal"}, \code{"axial"}, \code{"x"}, \code{"y"}, or \code{"z"}
#'   (case-insensitive). Default \code{NULL} applies to all planes.
#' @param slice_index Optional integer vector of panel indices (1-based, in slice wrapping order) to
#'   restrict orientation labels to specific slices (e.g., \code{slice_index = 1} to label only the
#'   first slice of a montage). Other slices in the same plane reserve matching space
#'   so the labels do not change the relative size of the images. Default \code{NULL} applies to all slices.
#'
#' @details
#' Uses RNifti::orientation on the first image in the ggbrain object (cached in the slices object) to infer axis labels and places
#' them along the edges of each panel. If orientation cannot be determined, no annotations are added.
#'
#' Multiple `annotate_orientation()` calls can be combined with `+` to apply different settings
#' across planes or slices (for example, `annotate_orientation(plane = "sagittal", show = c("P", "A")) + annotate_orientation(plane = "axial", show = c("L", "R"))`).
#'
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#'
#' # Mixed-plane plot: show horizontal edges (P/A on sagittal, L/R on axial)
#' p <- ggbrain() +
#'   images(c(underlay = t1)) +
#'   slices(c("x = -35", "z = 40")) +
#'   geom_brain("underlay") +
#'   annotate_orientation(show = "horizontal")
#'
#' # Label only the first slice of a montage
#' m <- ggbrain() +
#'   images(c(underlay = t1)) +
#'   slices(montage("axial", 4)) +
#'   geom_brain("underlay") +
#'   annotate_orientation(show = "horizontal", slice_index = 1)
#'
#' @return a `ggb` object with action "add_annotations"
#' @export
annotate_orientation <- function(size = 3, color = NULL, offset = "3%", show = "all", ...,
                                 plane = NULL, slice_index = NULL) {
  show <- normalize_orientation_show(show)
  plane <- normalize_orientation_plane(plane)
  if (!is.null(slice_index)) {
    # Round within integerish tolerance before deduplicating panel indices.
    slice_index <- unique(checkmate::assert_integerish(
      slice_index, lower = 1L, min.len = 1L, any.missing = FALSE, coerce = TRUE
    ))
  }
  params <- list(
    size = size,
    color = color,
    offset = offset,
    show = show,
    plane = plane,
    slice_index = slice_index,
    extra = list(...)
  )
  ggb$new(annotations = list(list(orientation_params = params)), action = "add_annotations")
}

normalize_orientation_show <- function(show) {
  checkmate::assert_character(show, any.missing = FALSE)
  show_up <- toupper(trimws(show))
  valid <- c("A", "P", "I", "S", "L", "R", "ALL", "HORIZONTAL", "VERTICAL")
  bad <- setdiff(show_up, valid)
  if (length(bad)) {
    stop("Invalid orientation labels in `show`: ", paste(bad, collapse = ", "))
  }
  show_up
}

normalize_orientation_plane <- function(plane) {
  if (is.null(plane)) return(NULL)
  checkmate::assert_character(plane, min.len = 1L, any.missing = FALSE)
  p <- tolower(trimws(plane))
  valid <- c("sagittal", "coronal", "axial", "x", "y", "z")
  bad <- setdiff(p, valid)
  if (length(bad)) {
    stop(
      "Invalid plane(s) in `plane`: ", paste(bad, collapse = ", "),
      ". Must be one or more of: sagittal, coronal, axial, x, y, z.",
      call. = FALSE
    )
  }
  unique(vapply(p, function(val) {
    switch(val, x = "sagittal", y = "coronal", z = "axial", val)
  }, character(1L), USE.NAMES = FALSE))
}

# internal helper: build orientation annotations as data.frame rows for a given panel
orientation_annotations_for_slice <- function(panel_index, slices_obj, size = 3, color = NULL, offset = "3%",
                                              show = "all", bg_color = NULL, plane = NULL, ...) {
  ori <- slices_obj$get_orientation_labels()
  if (is.null(ori)) return(NULL)

  # Use the same resolved plane as voxel extraction and crosshairs.
  slice_plane <- slices_obj$slice_grid[[panel_index]]$plane
  if (is.null(slice_plane) || is.na(slice_plane)) return(NULL)

  plane <- normalize_orientation_plane(plane)
  if (!is.null(plane) && !slice_plane %in% plane) return(NULL)

  slice_data <- slices_obj$slice_data[[panel_index]]
  dims <- slice_data[[1]]
  x_range <- range(dims$dim1, na.rm = TRUE)
  y_range <- range(dims$dim2, na.rm = TRUE)
  # Slice coordinates are pixel centers; raster tiles extend 0.5 units beyond each center.
  x_edge <- c(x_range[1] - 0.5, x_range[2] + 0.5)
  y_edge <- c(y_range[1] - 0.5, y_range[2] + 0.5)

  map <- switch(
    slice_plane,
    sagittal = c("y", "z"),
    coronal = c("x", "z"),
    axial = c("x", "y"),
    c(NA, NA)
  )
  if (any(is.na(map))) return(NULL)

  x_labels <- ori[[map[1]]]; y_labels <- ori[[map[2]]]
  if (any(is.na(c(x_labels, y_labels)))) return(NULL)

  offs <- rep(offset, length.out = 4)
  parse_off <- function(val, len) {
    if (is.character(val) && grepl("^\\s*-?[0-9.]+%\\s*$", val)) {
      pct <- as.numeric(sub("%", "", val)) / 100
      return(pct * len)
    }
    checkmate::assert_number(val, na.ok = FALSE)
    val
  }
  offs <- vapply(seq_along(offs), function(i) {
    len <- if (i <= 2) diff(x_edge) else diff(y_edge)
    parse_off(offs[[i]], len)
  }, numeric(1))
  if (is.null(color) || length(color) == 0L) color <- infer_text_color_from_bg(bg_color)

  ann_df <- tibble::tibble(
    label = c(x_labels[1], x_labels[2], y_labels[1], y_labels[2]),
    x = c(x_edge[1] - offs[1], x_edge[2] + offs[2], mean(x_edge), mean(x_edge)),
    y = c(mean(y_edge), mean(y_edge), y_edge[1] - offs[3], y_edge[2] + offs[4]),
    hjust = c(1, 0, 0.5, 0.5),
    vjust = c(0.5, 0.5, 1, 0),
    geom = "text",
    size = size,
    color = color,
    allow_oob = TRUE,
    ...
  )

  show <- normalize_orientation_show(show)
  if (length(show) > 0L && !any(show == "ALL")) {
    keep <- rep(FALSE, nrow(ann_df))
    if ("HORIZONTAL" %in% show) keep[1:2] <- TRUE
    if ("VERTICAL" %in% show) keep[3:4] <- TRUE
    letters_req <- intersect(show, c("A", "P", "I", "S", "L", "R"))
    if (length(letters_req) > 0L) keep <- keep | (ann_df$label %in% letters_req)
    ann_df <- ann_df[keep, , drop = FALSE]
  }
  if (nrow(ann_df) == 0L) return(NULL)

  ann_df
}
