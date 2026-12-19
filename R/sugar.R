# Sugar functions for making the ggbrain() + layers approach work

#' Create a ggbrain plot
#'
#' Combine images, slices, and layers with `+`. A complete plot displays
#' automatically at the console. Use `print(p)` in a loop or function, and
#' save with `ggplot2::ggsave("brain.pdf", plot = p)`. See [the plot methods][plot.ggb] for
#' drawing behavior and [figure composition][ggbrain_composition] for arranging plots.
#'
#' @section Drawing order:
#' ggbrain draws image layers, outlines, annotations and region text or labels
#' in the order you add them with `+`. Later marks can cover earlier ones.
#' For example, add [annotate_crosshairs()] between the anatomy and a thresholded
#' overlay to keep the activation colors visible where the lines cross them.
#' Move the crosshairs to the end to draw them above the overlay.
#'
#' A reusable group keeps its internal order. Slice targeting can omit a mark
#' from one panel while preserving its position on the others. Coordinates
#' placed in the caption stay outside the image. Images, definitions, slice
#' selection and figure settings do not occupy drawing positions.
#'
#' Default legends follow the layers from bottom to top. Mapped opacity stays
#' with its layer and explicit guide orders take precedence. Use
#' [ggbrain_build()] to inspect the sequence, including annotations.
#'
#' @section Targeting slices:
#' Use `slice_index`, `plane` or `coord` on any geom to restrict where it
#' draws. For example, `geom_brain("stat", plane = "axial")` draws on all
#' axial slices. Add `slice_index = 1:3` to draw only on axial slices among
#' the first three panels. Multiple values within one selector are alternatives.
#' A slice must match every selector supplied. Omit all three for every slice.
#'
#' [slices()] chooses the montage. Targeting a geom leaves the panels in
#' place, including panels with no visible layers. Only matching slices
#' evaluate that geom's aesthetic mappings and contribute to its automatic
#' scale limits. Native calculations in [define()] still use the full volume.
#' See [annotate_slice()] for coordinate matching and [ggbrain_build()] for
#' inspecting the result.
#'
#' @section Styling a figure:
#' Add any of the following with `+` before or after the brain layers. Each
#' addition returns a new specification that you can extend or save directly.
#'
#' * [ggplot2::labs()] accepts `title`, `subtitle` and `caption` for the whole
#'   figure. [ggplot2::ggtitle()] is shorthand for the title and subtitle.
#'   Use [slices()] for panel titles, subtitles and axes, and name the scale on the
#'   relevant layer for a legend title.
#' * [patchwork::plot_annotation()] also sets figure text and can tag panels.
#'   Each supplied field replaces its previous value, including the initial
#'   `ggbrain(title = ...)`. Omitted fields stay unchanged. Use `NULL` to
#'   remove a title, subtitle or caption.
#' * [ggplot2::theme()] applies to every panel and the figure in addition
#'   order. Complete themes such as [ggplot2::theme_minimal()] replace earlier
#'   settings. A slice's `theme_custom` takes precedence over shared themes.
#'   Use [theme_figure()] (or `patchwork::plot_annotation(theme = ...)`) to style
#'   only the overall figure/montage without affecting slice titles or panels,
#'   and [theme_slices()] to style all slice panels without affecting the
#'   overall figure title, subtitle, or caption.
#' * [patchwork::plot_layout()] arranges the selected slices. Legends are
#'   collected by default. Set `guides = "keep"` to keep them separate.
#'
#' Arrange complete figures with `a | b` or `a / b`. See
#' [figure composition][ggbrain_composition]. Use [render()] to access the
#' individual ggplots. After rendering, patchwork's own addition rules apply.
#' @param images a character vector or existing ggbrain_images object defining which
#'   images should be included in this plot
#' @param slices a set of slices to be added to the plot
#' @param title the overall title to be added to the plot
#' @param bg_color The background color of the overall plot
#' @param text_color The default text color of the overall plot (passes through to panels). If NULL,
#'   a high-contrast color is chosen based on \code{bg_color}.
#' @param base_size The base size of fonts used in the plot (cf. `theme_minimal`)
#' @return a `ggb` object containing basic information for a `ggbrain` plot such as background color,
#'   text color, and font size
#' @examples
#' img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
#' brain <- ggbrain(images = list(stat = img)) +
#'   slices("k=1", title = "Inferior") + slices("k=2", title = "Superior") +
#'   geom_brain("stat") +
#'   ggplot2::labs(title = "Two slices", caption = "Example data") +
#'   ggplot2::theme(legend.position = "bottom") +
#'   patchwork::plot_layout(ncol = 2) +
#'   patchwork::plot_annotation(tag_levels = "A")
#' brain + annotate_coordinates()
#' @export
ggbrain <- function(images = NULL, slices = NULL, title = NULL, bg_color="grey8", text_color=NULL, base_size = 14) {
  if (inherits(images, "ggbrain_images")) {
    img_obj <- images$clone(deep = TRUE) # work from copy
  } else {
    img_obj <- ggbrain_images$new(images)
  }

  if (!is.null(slices)) {
    img_obj$reset_slices()
    img_obj$add_slices(slices)
  }

  ggb_obj <- ggb$new(images = img_obj, title=title, bg_color=bg_color, text_color=text_color, base_size=base_size)

  return(ggb_obj)
}


### Lower-level sugar functions for adding plot elements
### Each returns a ggb object with the relevant action for adding it to the overall ggb object

add_labels <- function(...) {
  args <- list(...)
  ggb$new(labels = args, action = "add_image_labels")
}

#' Add images to a ggbrain object
#' @param images a character vector or ggbrain_images object containing NIfTI images to add to this plot
#' @param volumes a number indicating the volume within the \code{images} to display. At present, this must
#'   be a single number -- perhaps in the future, it could be a vector so that many timepoints in a 4-D image could
#'   be displayed.
#' @param labels a data.frame or named list of data.frame objects corresponding to integer-valued/atlas
#'   images. Each data.frame must contain a \code{value} column matching integer codes in the image and
#'   may include categorical label columns (character/factor) as well as numeric parcel-level columns
#'   (e.g., ROI statistics) for continuous fill, opacity, or contrast expressions. Rows with missing
#'   atlas codes are ignored. You can only provide a
#'   data.frame if there is a single image being added. If multiple images are added, the names of the
#'   \code{labels} list are used to align each table with its matching image.
#' @param filter a named list or character string specifying an expression of values to retain in the image,
#'   or a numeric vector of values to retain. Calls ggbrain_images$filter_image()
#' @return a `ggb` object with the relevant images and an action of 'add_images'
#' @examples
#'   t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1))
#' @export
images <- function(images = NULL, volumes = NULL, labels = NULL, filter = NULL) {
  if (inherits(images, "ggbrain_images")) {
    img_obj <- images$clone(deep = TRUE) # work from copy
    img_names <- img_obj$get_image_names()

    if (!is.null(labels)) {
      if (checkmate::test_data_frame(labels) && length(img_names) == 1L) {
        labels <- stats::setNames(list(labels), img_names)
      }
      checkmate::assert_list(labels, names = "unique")
      checkmate::assert_subset(names(labels), img_names)
      do.call(img_obj$add_labels, labels)
    }

    if (!is.null(filter)) {
      if (!is.list(filter) && length(img_names) == 1L) {
        filter <- stats::setNames(list(filter), img_names)
      } else {
        checkmate::assert_list(filter, names = "unique")
        checkmate::assert_subset(names(filter), img_names)
      }
      img_obj$filter_images(filter)
    }
  } else {
    img_obj <- ggbrain_images$new(images, volumes, labels, filter)
  }

  ret <- ggb$new(images = img_obj, action = "add_images")

  return(ret)
}

#' Adds slices to the ggbrain plot, including additional panel aesthetics
#' @param coordinates a character vector specifying the x, y, or z coordinates of the slices to be added.
#'   Can also be a \code{cluster_slices_spec} object from \code{cluster_slices()}, which will
#'   select locations from a named cluster statistic.
#' @param title a title for the slice panels added to the ggplot object using `ggplot2::labs()`.
#'   May be a single string reused across all slices or a character vector matching the number
#'   of slices (use `NA_character_` to omit the title on specific slices).
#' @param subtitle an optional subtitle for the slice panels added to the ggplot object using `ggplot2::labs()`.
#'   May be a single string reused across all slices or a character vector matching the number
#'   of slices (use `NA_character_` to omit the subtitle on specific slices).
#' @param bg_color the color used for the background of the panels. Default: \code{'gray10'} (nearly black)
#' @param text_color the color used for text displayed on the panels. If NULL (default), the plot's
#'   text color is used; when the plot text color is automatic, it is chosen for contrast against the panel background.
#' @param border_color the color used for drawing a border around on the panels. Default: \code{'gray60'}
#'   (though borders are not drawn by default).
#' @param border_size the size of the border line drawn around the panels. Default: NULL. If this value is
#'   greater than zero, a border of this size and with color \code{border_color} will be drawn around the panels.
#' @param xlab The label to place on x axis. Default is NULL.
#' @param ylab The label to place on y axis. Default is NULL.
#' @param theme_custom A [ggplot2::theme()] for these panels. Its settings take
#'   precedence over shared themes added to the [ggbrain()] specification.
#' @param clip Controls whether panel drawing is clipped to the panel box (\code{"off"} or \code{"on"}).
#'   Default is \code{NULL}, which uses the panel default (\code{"off"}). Set \code{clip = "on"} to
#'   clip annotations strictly to each panel's coordinate box.
#' @details When multiple coordinates are supplied (for example via `c(...)`, [montage()],
#'   or [cluster_slices()]), `title` and `subtitle` may be either length 1 (applied to every
#'   slice) or a character vector matching the number of slices; `NA` entries omit the label
#'   on those slices. Other panel attributes (`bg_color`, `border_color`, `theme_custom`, etc.)
#'   are shared across the slices added by this call; chain multiple `slices()` calls to vary
#'   them across groups of slices.
#'
#'   You can also pass the result of \code{cluster_slices()} to automatically select slices based on
#'   a cluster result named with \code{define()}.
#' @return a `ggb` object with the relevant slices and an action of 'add_slices'
#' @examples
#'   t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1)) +
#'     slices(c("x = 25%", "x = 75%"), title = c("Left", "Right"), border_color = "blue")
#' @export
slices <- function(coordinates = NULL, title = NULL, bg_color = NULL, text_color = NULL, border_color = NULL,
                   border_size = NULL, xlab = NULL, ylab = NULL, theme_custom = NULL, clip = NULL,
                   subtitle = NULL) {

  if (!is.null(clip)) checkmate::assert_choice(clip, c("off", "on"))

  validate_slice_text <- function(value, arg_name, n = NULL, max_n = NULL) {
    if (is.null(value)) return(NULL)
    checkmate::assert_character(value, min.len = 1L, .var.name = arg_name)
    if (length(value) == 1L && is.na(value)) {
      stop(sprintf("%s cannot be NA when supplied as a single value; use NULL to omit.", arg_name),
           call. = FALSE)
    }
    if (!is.null(n) && length(value) != 1L && length(value) != n) {
      stop(sprintf("%s must have length 1 or match the number of slices (%d), not %d.",
                   arg_name, n, length(value)), call. = FALSE)
    }
    if (!is.null(max_n) && is.finite(max_n) && length(value) > max_n) {
      stop(sprintf("%s must have length 1 or at most %d for this cluster_slices() selection, not %d.",
                   arg_name, max_n, length(value)), call. = FALSE)
    }
    value
  }

  slice_text_at <- function(value, i) {
    if (is.null(value)) return(NULL)
    out <- if (length(value) == 1L) value else value[[i]]
    if (is.na(out)) NULL else out
  }

  if (inherits(coordinates, "cluster_slices_spec")) {
    title <- validate_slice_text(title, "title", max_n = coordinates$n)
    subtitle <- validate_slice_text(subtitle, "subtitle", max_n = coordinates$n)
    slices <- list(list(
      coordinate = coordinates, title = title, subtitle = subtitle,
      bg_color = bg_color, text_color = text_color, border_color = border_color,
      border_size = border_size, xlab = xlab, ylab = ylab,
      theme_custom = theme_custom, clip = clip
    ))
  } else {
    checkmate::assert_character(coordinates)
    n <- length(coordinates)
    title <- validate_slice_text(title, "title", n = n)
    subtitle <- validate_slice_text(subtitle, "subtitle", n = n)
    slices <- lapply(seq_along(coordinates), function(i) {
      list(
        coordinate = coordinates[[i]],
        title = slice_text_at(title, i),
        subtitle = slice_text_at(subtitle, i),
        bg_color = bg_color, text_color = text_color, border_color = border_color,
        border_size = border_size, xlab = xlab, ylab = ylab,
        theme_custom = theme_custom, clip = clip
      )
    })
    if (!is.null(names(coordinates))) names(slices) <- names(coordinates)
  }

  ret <- ggb$new(slices = slices, action = "add_slices")
  return(ret)
}

#' Convenience function to add many slices in a montage along one of the 3D planes
#' @param plane a character string specifying the 3D plane: "sagittal", "axial", "coronal", "x", "y", or "z"
#' @param n number of slices to add in this plane. Default: 12
#' @param min the lowest quantile to be included in the montage (between 0 and 1). Default: 0.1
#' @param max the highest quantile to be included in the montage (between 0 and 1). Default: 0.9
#' @param min_coord the lowest spatial position (in image coordinate space) to be included in the montage.
#' @param max_coord the highest spatial position (in image coordinate space) to be included in the montage.
#' @details
#'   This can be used with `slices` to make a quick montage, such as `slices(montage("axial", 10)`.
#'
#'   Also note that use of standardized coordinates (in quantiles, using `min` and `max`) is mutually exclusive
#'   with the the image coordinate specifications `min_coord` and `max_coord.`
#' @return a character string containing the slice positions along the requested axis
#' @examples
#'   t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1)) +
#'     slices(montage("sagittal", 15))
#' @importFrom dplyr recode
#' @importFrom checkmate assert_integerish assert_subset assert_string assert_number
#' @export
montage <- function(plane = NULL, n = 12, min = 0.1, max = 0.9, min_coord = NULL, max_coord = NULL) {
  checkmate::assert_string(plane)
  plane <- tolower(plane)
  checkmate::assert_subset(plane, c("sagittal", "axial", "coronal", "x", "y", "z"))
  plane <- dplyr::recode(plane, sagittal = "x", coronal = "y", axial = "z") # convert to consistent x, y, z
  checkmate::assert_integerish(n, lower = 1, upper = 1e5)
  checkmate::assert_number(min, lower = 0, upper = 1)
  checkmate::assert_number(max, lower = 0, upper = 1)

  if (!is.null(min_coord) && !is.null(max_coord)) {
    checkmate::assert_number(min_coord)
    checkmate::assert_number(max_coord)
    v <- paste0(plane, " = ", round(seq(min_coord, max_coord, length.out = n), 3))
  } else {
    v <- paste0(plane, " = ", round(seq(min, max, length.out = n) * 100, 3), "%")
  }

  return(v)
}

#' Name a derived volume or a cluster analysis
#' @param contrasts One or more named contrast definitions. The preferred form is
#'   an unquoted expression, \code{<name> := <expression>}. Character strings
#'   using that syntax and named character vectors are retained for compatibility
#'   and for defining several results in one call.
#' @param ... Additional unquoted `name := expression` definitions.
#' @details
#' `define()` names a derived image that can subsequently be used by
#' `geom_brain()` or `geom_outline()`. A definition has two parts:
#'
#' - The left side of `:=` is a simple, unquoted name for the new contrast.
#' - The right side is an expression involving image names previously supplied
#'   to `images()`.
#'
#' For example, if `images()` includes images named `img1` and `img2`, use
#' `define(zdiff := img1 - img2)`, followed by `geom_brain("zdiff")`.
#' Standard arithmetic, comparison, and logical operators can be used. Bracket
#' expressions restrict values to matching voxels, for example
#' `define(pos := img1[img1 > 2])`.
#'
#' Use [cluster_voxels()] as the right-hand side to name a 3D membership image
#' with a table of region properties. For example,
#' `define(regions := cluster_voxels(active, nn = 1))` reads `active` from the
#' plot's native volumes. Clustering options in an unquoted call may use R
#' variables from the caller. In character definitions, supply literal options.
#' Use the name with [cluster_slices()] or [cluster_table()], or refer to joined
#' columns in another definition such as `define(large := active[regions.voxels >= 100])`.
#' The latter defines a filtered volume. Cluster reports refer to the original
#' membership and IDs established by `cluster_voxels()`. Use [subcluster_voxels()]
#' to partition those components into peak-based regions.
#'
#' Named and inline contrasts are evaluated on complete aligned volumes before
#' slicing and display resampling. For example, `img1[img1 > mean(img1)]` uses
#' the mean of the entire volume, including background zeros. Changing the
#' selected slices or [target_resolution()] does not change this threshold.
#' Interpolation can still change displayed pixel values near a boundary.
#' Aesthetic expressions inside `aes(fill = ..., alpha = ...)` are
#' evaluated after display resampling on each extracted slice, so place
#' nonlinear transforms (such as `abs(img1)`) in `define()` or a layer
#' `definition` when they should operate on native voxels.
#'
#' Categorical conjunctions use a constrained `case_when()` syntax:
#'
#' ```
#' define(overlap := case_when(
#'   img1 > 2 & img2 > 2 ~ "Both",
#'   img1 > 2 ~ "Image 1",
#'   img2 > 2 ~ "Image 2"
#' ))
#' ```
#'
#' Conditions are evaluated from top to bottom and the first match wins.
#' Category labels must be quoted strings and become factor levels. Unmatched
#' voxels remain missing unless a final `TRUE ~ "Other"` clause is supplied.
#' The legacy semicolon form is still accepted in character definitions and
#' follows the same first-match precedence.
#'
#' To define several results at once, use
#' `define(regions := cluster_voxels(z), parts := subcluster_voxels(regions))`
#' or a named character vector such as
#' `define(c(diff = "img1 - img2", sum = "img1 + img2"))`. The older character
#' form, `define("diff := img1 - img2")`, also remains supported.
#'
#' Defining a contrast does not draw it. Add a layer that refers to the contrast
#' name, such as `geom_brain("diff")`. Defining it separately is useful when the
#' same contrast is reused or further restricted in multiple layers.
#'
#' @examples
#'   # T1-weighted template
#'   t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
#'
#'   # signed reward prediction error map
#'   signed_pe <- system.file("extdata", "signed_pe_unthresholded.nii.gz", package = "ggbrain")
#'
#'   # unsigned (absolute value) prediction error map
#'   abspe <- system.file("extdata", "absolute_pe_unthresholded.nii.gz", package = "ggbrain")
#'
#'   # preferred unquoted syntax: symbols on the right refer to names in images()
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1, signed_pe = signed_pe, abspe = abspe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     define(signed_gt_abs := signed_pe - abspe) +
#'     geom_brain("signed_gt_abs")
#'
#'   # a defined contrast can be restricted when used by a layer
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1, signed_pe = signed_pe, abspe = abspe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     define(signed_gt_abs := signed_pe - abspe) +
#'     geom_brain(
#'       "signed_gt_abs[signed_gt_abs > 0]",
#'       fill_scale = ggplot2::scale_fill_distiller("Positive difference", palette = "Reds")
#'     )
#'
#'   # categorical conjunction with first-match precedence
#'   conjunction <- define(pe_type := case_when(
#'     signed_pe > 3 & abspe > 3 ~ "Both",
#'     signed_pe > 3 ~ "Signed PE",
#'     abspe > 3 ~ "Absolute PE"
#'   ))
#'
#'   # multiple definitions and legacy string syntax
#'   several <- define(c(
#'     difference = "signed_pe - abspe",
#'     total = "signed_pe + abspe"
#'   ))
#'   legacy <- define("difference := signed_pe - abspe")
#' @return A ggbrain component registering the named definitions.
#' @export
define <- function(contrasts = NULL, ...) {
  captured <- substitute(contrasts)
  unquoted <- rlang::is_call(captured, ":=")
  if (unquoted || ...length()) {
    calls <- c(list(captured), as.list(substitute(list(...)))[-1L])
    ids <- vapply(calls, function(expr) {
      if (!rlang::is_call(expr, ":=") || length(expr) != 3L || !is.symbol(expr[[2L]])) {
        stop("Unquoted define() syntax must use a simple name on the left side of :=")
      }
      as.character(expr[[2L]])
    }, character(1L))
    if (anyDuplicated(ids)) stop("Duplicate name in define().")
    names(calls) <- ids
    contrasts <- vapply(calls, function(expr) {
      paste(deparse(expr[[3L]], width.cutoff = 500L), collapse = " ")
    }, character(1L))
  }

  checkmate::assert_character(contrasts)

  ret <- ggb$new(contrasts = contrasts, action = "add_contrasts")
  # Reuse ordinary name/assignment parsing for both text and expression inputs.
  # Only a complete cluster operation defines reportable connected regions.
  for (name in names(ret$ggb_contrasts)) {
    value <- ret$ggb_contrasts[[name]]
    if (!grepl("cluster_voxels", value, fixed = TRUE)) next
    # Existing contrasts can include legacy semicolon syntax. Leave their
    # parsing to the contrast evaluator.
    rhs <- if (unquoted) calls[[name]][[3L]] else tryCatch(rlang::parse_expr(value), error = function(e) NULL)
    while (rlang::is_call(rhs, "(")) rhs <- rhs[[2L]]
    subcluster <- rlang::is_call(rhs, "subcluster_voxels", ns = c("", "ggbrain"))
    if (!subcluster && !rlang::is_call(rhs, "cluster_voxels", ns = c("", "ggbrain"))) next
    if (make.names(name) != name) stop("Cluster result must have a syntactically valid R name.")
    # Capture image symbols inside the constructor. Only the unquoted API
    # evaluates option expressions in the caller's environment.
    rhs[[1L]] <- if (subcluster) subcluster_voxels else cluster_voxels
    # Character definitions can supply a literal vector of parent ranks
    # without granting access to other functions or caller variables.
    options_env <- if (unquoted) parent.frame() else if (subcluster) {
      list2env(list(c = base::c, ":" = base::":"), parent = emptyenv())
    } else emptyenv()
    spec <- eval(rhs, envir = options_env)
    ret$ggb_cluster_stats[[name]] <- spec
    ret$ggb_contrasts[[name]] <- NULL
  }
  if (length(ret$ggb_cluster_stats)) {
    if (!length(ret$ggb_contrasts)) ret$ggb_contrasts <- NULL
    # A batch may contribute both contrasts and cluster specifications.
    ret$action <- NULL
  }
  return(ret)
}


#' Adds a raster layer to the ggbrain plot, displaying pixels from the specified layer definition
#'
#' @param definition a character string of the contrast or image definition used to define this layer.
#'   Can be a simple image name (e.g., 'underlay') or a contrast string (e.g., \code{'overlay[overlay > 5]'})
#' @param name the name of this layer, used for referencing in layer and panel modifications
#'   and as the default fill legend title when supplied. Otherwise the fill legend defaults to
#'   the mapped expression or layer definition.
#' @param fill A character string indicating the color used to fill all non-NA pixels in this layer. This is used to set
#'   the fill color, in distinction to color mapping via \code{aes(fill = <variable>)}.
#' @param fill_scale a ggplot scale_fill_* object used for mapping the fill column to the color of pixels in this layer.
#'   Cannot be combined with a fixed `fill`.
#' @param mapping A [ggplot2::aes()] mapping for `fill` and `alpha`. Each expression
#'   runs on the displayed pixels of one slice and returns one value per pixel
#'   or a single value to repeat. Use `value`, columns joined with `images(..., labels = ...)`,
#'   aligned images, named contrasts, or variables and functions from the calling
#'   environment. Layer columns take precedence over image names. Aligned images
#'   retain measured zeros and named contrasts retain their masks.
#'   Fill defaults to `value` or the category labels of a categorical contrast.
#'   A logical mask displays only its true pixels by default. Explicitly mapping
#'   `aes(fill = value)` shows both logical values or the numeric codes of a
#'   categorical contrast.
#'   Numeric results use a continuous scale. Character, logical and factor results
#'   use a discrete scale. Wrap literal colors in [I()] (for example, `aes(fill = I(color))`)
#'   to use an identity scale. Missing source pixels remain transparent.
#'   By default, mapped alpha gives literal opacity between 0 and 1.
#'   Set a constant color or opacity outside `aes()`. Each aesthetic can be
#'   either mapped or fixed. Use [geom_outline()] to map stroke color.
#' @param slice_index Optional vector of 1-based panel positions after duplicate
#'   slices are removed. Indices outside the montage raise an error at build time.
#' @param plane Optional vector of anatomical planes (`"sagittal"`, `"coronal"`,
#'   `"axial"` or `"x"`, `"y"`, `"z"`, case-insensitive).
#' @param coord Optional vector of slice coordinates, such as `"z = 20"`,
#'   `"x = 25%"` or `"k = 3"`. Matching follows [annotate_slice()]. The
#'   geom draws only where all supplied selectors match. With no selectors
#'   it draws on every slice. See [ggbrain()] for how this affects scales.
#' @param alpha_scale Optional ggplot2 scale for `aes(alpha = ...)`, such as
#'   [ggplot2::scale_alpha_continuous()] for a statistic or
#'   [ggplot2::scale_alpha_manual()] for categories. Set the input limits,
#'   transformation, output range, breaks, labels and guide on this scale.
#'   Output opacity must be between 0 and 1. Missing pixels remain transparent.
#'   Use `guide = "none"` on the scale to hide just the opacity key.
#'   Requires an alpha mapping and cannot be combined with fixed `alpha`
#'   or `alpha_cutoff`.
#' @param alpha_cutoff Positive statistic magnitude at which the layer is fully opaque.
#'   Opacity is `pmin(1, abs(statistic) / alpha_cutoff)^alpha_power` on every slice.
#'   The statistic defaults to the evaluated numeric fill after image cleanup, or `value` for fixed or categorical fills.
#'   Use `aes(alpha = z)` to supply a separate statistic. Missing values are transparent. The opacity key
#'   shows statistic magnitudes and is displayed when `show_legend = TRUE`.
#' @param alpha_power Positive, finite exponent for the fade below `alpha_cutoff`.
#'   The default of 2 gives quadratic fading. Use 1 for linear fading or a larger
#'   exponent to make weak statistics more transparent. At half the cutoff, powers
#'   of 1, 2 and 3 give 50%, 25% and 12.5% opacity, respectively.
#' @param limits Optional fill scale limits. Supply a 2-element numeric vector (allowing `NA` for automatic bounds)
#'   for continuous scales, or a character vector of category names for discrete scales
#' @param breaks if provided, a function to draw the breaks on the fill scale
#' @param show_legend if TRUE, show the fill and mapped opacity keys. Defaults to FALSE for `definition = "underlay"` and TRUE otherwise.
#' @param interpolate passes to geom_raster and controls whether the fill is interpolated over continuous space
#' @param unify_scales if TRUE, when this layer is reused across panels, unify the scales to match
#' @param alpha an optional number between 0 and 1 that sets a fixed alpha transparency for this layer.
#'   Defaults to `NULL` (fully opaque). Cannot be combined with `aes(alpha = ...)` or `alpha_cutoff`.
#' @param blur_edge retained for the common raster layer interface. Edge blurring is applied only by [geom_outline()].
#' @param fill_holes An optional positive integer specifying the size of holes (in pixels) inside clusters
#'   to be filled by nearest neighbor imputation. Default: 0.
#' @param remove_specks An optional positive integer specifying the size of specks (in pixels) to be removed from each slice prior
#'   to display. Specks are small clusters that may be distracting and contribute to a 'salt and pepper' appearance.
#' @param trim_threads the minimum number of neighboring pixels (including diagonals) that must be present to keep a pixel.
#'
#' @details Use [define()] for calculations on the native 3D grid before
#'   interpolation. Use `aes()` for display mappings after resampling. For example,
#'   `geom_brain("atlas", aes(fill = beta / se))` maps the ratio of two joined
#'   columns. The resulting values determine the scale limits and the split
#'   between positive and negative colors across the displayed slices.
#'
#'   Supply `fill_scale` and `alpha_scale` inside the geom so each image can
#'   have its own scales. By default each scale trains on the displayed slices
#'   after cleanup. Both halves of a signed fill share one opacity scale.
#'   With `unify_scales = FALSE`, automatic limits can differ by slice.
#'   Map `abs(z)` explicitly if opacity should depend on magnitude alone.
#' @return a ggb object populated with the relevant geom_brain and the action of 'add_layers'
#' @examples
#'   # For an atlas with beta, se and confidence columns in its lookup table
#'   estimates <- geom_brain("atlas", ggplot2::aes(fill = beta / se), name = "Estimate / SE")
#'   mask <- geom_brain("atlas", ggplot2::aes(alpha = confidence), fill = "navy")
#'   # Retain some color even for estimates close to zero
#'   faded <- geom_brain("atlas", ggplot2::aes(fill = beta, alpha = abs(beta / se)),
#'     alpha_scale = ggplot2::scale_alpha_continuous("Absolute z", range = c(0.2, 1)))
#'
#'   # T1-weighted template
#'   t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
#'
#'   # signed reward prediction error map
#'   signed_pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#'
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1, overlay = signed_pe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     geom_brain("underlay") +
#'     geom_brain(definition="overlay[overlay > 1]", fill_scale=ggplot2::scale_fill_viridis_c("pos z"))
#' @export
geom_brain <- function(definition = NULL, mapping = NULL, name = NULL, fill = NULL, fill_scale = NULL,
      limits = NULL, breaks = NULL, show_legend = TRUE, interpolate = FALSE, unify_scales = TRUE, alpha = NULL,
      blur_edge = NULL, fill_holes = NULL, remove_specks = NULL, trim_threads = NULL,
      alpha_cutoff = NULL, alpha_power = 2, alpha_scale = NULL,
      slice_index = NULL, plane = NULL, coord = NULL) {
  if (identical(definition, "underlay") && missing(show_legend)) show_legend <- FALSE

  layer <- ggbrain_layer_brain$new(
    definition = definition, mapping = mapping, name = name, fill = fill, fill_scale = fill_scale,
    limits = limits, breaks = breaks, show_legend = show_legend, interpolate = interpolate,
    unify_scales = unify_scales, alpha = alpha, blur_edge = blur_edge, fill_holes = fill_holes,
    remove_specks = remove_specks, trim_threads = trim_threads, alpha_cutoff = alpha_cutoff,
    alpha_power = alpha_power, alpha_scale = alpha_scale
  )
  layer$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(layers = layer, action = "add_layers")
}


#' Adds an outline layer to the ggbrain plot, displaying outlines from the non-missing pixels in the specified layer definition
#'
#' @inheritParams geom_brain slice_index plane coord
#' @param definition a character string of the contrast or image definition used to define this layer.
#'   Can be a simple image name (e.g., 'underlay') or a contrast string (e.g., \code{'overlay[overlay > 5]'})
#' @param name the name of this layer, used for referencing in layer and panel modifications
#' @param mapping A [ggplot2::aes()] mapping for `group` and `color`. Pixels with
#'   the same group form a region on each slice. With no explicit group, a discrete
#'   color groups pixels by category. A continuous color requires an explicit group.
#'   Each group must have one color value per slice. Missing groups are omitted.
#'   Both mappings can use layer columns, aligned images, or named contrasts.
#'   The default legend title uses the explicit layer name or the color expression.
#' @param color Fixed stroke color. Defaults to cyan when color is unmapped.
#'   Setting a fixed color outside `aes()` never creates a legend, matching `ggplot2`.
#' @param color_scale A layer-local ggplot2 color scale, such as
#'   [ggplot2::scale_color_manual()], [ggplot2::scale_color_identity()],
#'   [scale_color_lut()], or [scale_color_bisided()]. Requires a mapping in
#'   `aes(color = ...)` and cannot be combined with a fixed `color` or literal
#'   `aes(color = I(...))` colors.
#' @param size the size of outlines to be drawn in pixel units when `method = "raster"`. Default: 1
#' @param limits Numeric bounds for a continuous scale or category names in the
#'   desired order for a discrete scale.
#' @param breaks if provided, a function to draw the breaks on the color scale
#' @param show_legend if TRUE, show the mapped stroke color scale in the plot legend.
#'   Applies only when `color` is mapped in `aes()` (fixed `color` values do not add a
#'   legend). Discrete outline legends display hollow stroked boxes to distinguish
#'   contours from filled layers.
#' @param interpolate retained for the common raster layer interface. Boundary pixels are drawn as tiles.
#' @param unify_scales if TRUE, when this layer is reused across panels, unify the scales to match
#' @param alpha a number between 0 and 1 that sets the alpha transparency of this layer. Default: 1
#' @param blur_edge the standard deviation (sigma) of a Gaussian kernel applied to the edge of this layer to
#'   smooth it when `method = "raster"`. This makes the layer less jagged in appearance and is akin to antialiasing.
#' @param fill_holes An optional positive integer specifying the size of holes (in pixels) inside clusters
#'   to be filled by nearest neighbor imputation. Default: 0.
#' @param remove_specks An optional positive integer specifying the size of specks (in pixels) to be removed from each slice prior
#'   to display. Specks are small clusters that may be distracting and contribute to a 'salt and pepper' appearance.
#' @param trim_threads the minimum number of neighboring pixels (including diagonals) that must be present to keep a pixel.
#' @param dil_ero the number of pixels to dilate (> 0) or erode (< 0) the outline for display purposes. Default: 0L
#' @param colour Alternate spelling of `color`.
#' @param colour_scale Alternate spelling of `color_scale`.
#' @param method Outline algorithm: `"raster"` (default) traces pixel-aligned
#'   boundary tiles, whereas `"contour"` traces marching-squares vector
#'   paths via [isoband::isolines()] and draws them with [ggplot2::geom_path()].
#'   Contours join pixels that share an edge and keep corner-only contacts
#'   separate on the display grid. This does not affect 3D cluster membership.
#'   Use thinner strokes in small panels to keep narrow gaps visible.
#'   Use `"raster"` for pixel boundaries between adjacent atlas parcels.
#' @param linewidth Stroke width in mm when `method = "contour"`. Default: `0.5`.
#' @param linetype Line type (e.g., `"solid"`, `"dashed"`, `"dotted"`) when
#'   `method = "contour"`. Default: `"solid"`.
#'
#' @details An unmapped logical image outlines its TRUE pixels. Mapping the logical
#'   values to group or color can draw both TRUE and FALSE regions.
#'   With a fixed color and no grouping, the boundary follows the full
#'   nonmissing footprint without adding a legend (matching `ggplot2`).
#'   On an atlas, `aes(color = network)` traces networks, while
#'   `aes(group = value, color = network)` preserves parcel boundaries.
#'
#'   To include a single constant-colored outline in the legend, follow the
#'   standard `ggplot2` pattern of mapping a label string with a one-entry
#'   [ggplot2::scale_color_manual()] (for example,
#'   `geom_outline("mask", aes(color = "Mask boundary"), color_scale = ggplot2::scale_color_manual(NULL, values = "#1C302A"))`),
#'   or map a literal color with
#'   `color_scale = ggplot2::scale_color_identity(NULL, labels = "Mask boundary", guide = "legend")`.
#'   For literal per-group colors without a scale or legend, use `aes(color = I(...))`.
#' @return a ggb object populated with the geom_outline layer and the action of 'add_layers'
#' @examples
#'   # T1-weighted template
#'   t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
#'
#'   # signed reward prediction error map
#'   signed_pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#'
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1, overlay = signed_pe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     geom_brain("underlay") +
#'     geom_outline(definition="overlay[overlay > 2]", color="cyan")
#'
#'   # Smooth marching-squares vector contours with dashed linetype
#'   gg_contour <- ggbrain() +
#'     images(c(underlay = t1, overlay = signed_pe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     geom_brain("underlay") +
#'     geom_outline(
#'       "overlay[overlay > 2]",
#'       color = "black",
#'       method = "contour",
#'       linewidth = 0.4,
#'       linetype = "dashed"
#'     )
#'
#'   # Single-color outline with a hollow legend key (standard ggplot2 pattern)
#'   gg_keyed <- ggbrain() +
#'     images(c(underlay = t1, overlay = signed_pe)) +
#'     slices(c("x = 25%", "x = 75%")) +
#'     geom_brain("underlay") +
#'     geom_outline(
#'       "overlay[overlay > 2]",
#'       ggplot2::aes(color = "z > 2 boundary"),
#'       color_scale = ggplot2::scale_color_manual(NULL, values = "#1C302A")
#'     )
#' @export
geom_outline <- function(definition = NULL, mapping = ggplot2::aes(), name = NULL, color = NULL,
      color_scale = NULL, size = NULL, limits = NULL, breaks = NULL,
      show_legend = TRUE, interpolate = FALSE, unify_scales=TRUE, alpha = 1.0,
      blur_edge = NULL, fill_holes = NULL, remove_specks = NULL, trim_threads = NULL, dil_ero = 0L,
      colour = NULL, colour_scale = NULL, method = c("raster", "contour"),
      linewidth = NULL, linetype = NULL,
      slice_index = NULL, plane = NULL, coord = NULL) {

  method <- match.arg(method)
  if (!is.null(colour) && !is.null(color)) {
    stop("Supply either colour or color, not both.", call. = FALSE)
  }
  if (!is.null(colour_scale) && !is.null(color_scale)) {
    stop("Supply either colour_scale or color_scale, not both.", call. = FALSE)
  }
  colour <- colour %||% color
  colour_scale <- colour_scale %||% color_scale

  arglist <- named_list(definition, name, limits, breaks, show_legend, interpolate, unify_scales,
                        alpha, mapping, colour, colour_scale, size, blur_edge, fill_holes, remove_specks, trim_threads, dil_ero,
                        method, linewidth, linetype)

  # only pass through non-NULLs so that default arguments of layer are used when no input is provided
  arglist <- arglist[!sapply(arglist, is.null)]

  l_obj <- do.call(ggbrain_layer_outline$new, arglist)

  l_obj$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(layers = l_obj, action = "add_layers")
}

#' Variant of geom_text used for plotting region labels on slices
#' @inheritParams geom_brain slice_index plane coord
#' @param image The name of the image within the underlying ggbrain_slices object that contains the labeled data positions
#' @param mapping A [ggplot2::aes()] mapping. The default uses the column named
#'   `label`. Map `label` and optional `color` to columns or expressions in the
#'   region table (one row per region on each slice). A fixed `color` belongs
#'   outside `aes()`. Mapped colors share a scale across the displayed slices.
#' @param min_px The minimum number of pixels present on a slice that will result in a text label. Default: 1
#' @param color_scale A ggplot2 color scale for this layer's `aes(color = ...)`,
#'   such as [ggplot2::scale_color_manual()], [ggplot2::scale_color_gradient2()],
#'   or [scale_color_lut()]. The same scale applies across displayed slices.
#'   Only nonempty labels meeting `min_px` contribute to automatic limits.
#'   Layers without an explicit scale share the default text color scale.
#'   For literal colors use `aes(color = I(hex))` without a scale.
#' @param show_legend Whether this layer contributes to the color legend.
#'   By default mapped colors contribute a key. Use `FALSE` to hide it without
#'   changing the colors or the legends of other layers.
#' @param colour_scale Alternate spelling of `color_scale`.
#' @param ... All other parameters passed through to geom_text
#' @return a `ggb` object with the relevant ggbrain_label field and an action of "add_region_labels"
#' @examples
#' # For an atlas with parcel and network columns in its label table
#' parcel_text <- geom_region_text(
#'   "atlas", ggplot2::aes(label = parcel, color = network),
#'   color_scale = ggplot2::scale_color_brewer(palette = "Dark2"), show_legend = FALSE
#' )
#' parcel_boxes <- geom_region_label_repel("atlas", ggplot2::aes(label = parcel),
#'                                         color = "black", fill = "white")
#' @export
geom_region_text <- function(image, mapping = NULL, min_px = 1L, ...,
    color_scale = NULL, show_legend = NULL, colour_scale = NULL,
    slice_index = NULL, plane = NULL, coord = NULL) {
  l_obj <- ggbrain_label$new(geom = "text", image = image, mapping = mapping, min_px = min_px,
                             ..., color_scale = color_scale, show_legend = show_legend,
                             colour_scale = colour_scale)
  l_obj$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(region_labels = l_obj, action = "add_region_labels")
}

#' Draw boxed region labels on slices
#' @inheritParams geom_region_text
#' @param mapping A [ggplot2::aes()] mapping evaluated in the region table on
#'   each slice. Map `label` (default column `label`), `color` for the text and
#'   border, and `fill` for the background. Set fixed colors outside `aes()`.
#'   Use `aes(fill = I(hex))` for literal colors without a scale or legend.
#' @param fill_scale A ggplot2 fill scale for this layer's `aes(fill = ...)`,
#'   such as [ggplot2::scale_fill_manual()] or [ggplot2::scale_fill_gradient2()].
#'   By default, boxed labels share a fill scale separate from image fills
#'   and text colors. Only nonempty labels meeting `min_px` on selected slices
#'   train the scale. The resulting palette applies across those slices.
#' @param show_legend Whether to include mapped colors and fills in legends.
#'   Use `FALSE` to hide both or `guide = "none"` on one scale to hide only
#'   that guide.
#' @examples
#' geom_region_label(
#'   "atlas", ggplot2::aes(label = parcel, fill = network), color = "black",
#'   fill_scale = ggplot2::scale_fill_brewer("Network", palette = "Pastel1")
#' )
#' @param ... All other parameters passed through to geom_label
#' @return a `ggb` object with the relevant ggbrain_label field and an action of "add_region_labels"
#' @export
geom_region_label <- function(image, mapping = NULL, min_px = 1L, ...,
    color_scale = NULL, fill_scale = NULL, show_legend = NULL, colour_scale = NULL,
    slice_index = NULL, plane = NULL, coord = NULL) {
  l_obj <- ggbrain_label$new(geom = "label", image = image, mapping = mapping, min_px = min_px,
                             ..., color_scale = color_scale, fill_scale = fill_scale, show_legend = show_legend,
                             colour_scale = colour_scale)
  l_obj$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(region_labels = l_obj, action = "add_region_labels")
}

#' Place repelled text beside labeled regions on a slice
#' @details The starting position favors nearby space clear of named ROIs in
#'   `image` and labels in this layer. Leader lines point to the ROI center, or
#'   the nearest ROI pixel when the center falls outside the region. ggrepel
#'   adjusts the final boxes on the graphics device, so crowded panels can
#'   still have overlaps. Supply `nudge_x`, `nudge_y`, or `position` to
#'   choose the starting positions yourself. Use `nudge_x = 0` for the
#'   original center-based placement.
#' @param avoid_leader_lines Set to `TRUE` to try nearby positions when another
#'   label in the layer covers a straight leader line. This may lengthen leaders.
#'   Check the result at the intended export size. Defaults to `FALSE`.
#' @inheritParams geom_region_text
#' @param ... All other parameters passed through to geom_text_repel
#' @return a `ggb` object with the relevant ggbrain_label field and an action of "add_region_labels"
#' @export
geom_region_text_repel <- function(image, mapping = NULL, min_px = 1L, ...,
    color_scale = NULL, show_legend = NULL, avoid_leader_lines = FALSE, colour_scale = NULL,
    slice_index = NULL, plane = NULL, coord = NULL) {
  l_obj <- ggbrain_label$new(geom = "text_repel", image = image, mapping = mapping, min_px = min_px,
                             ..., color_scale = color_scale, show_legend = show_legend,
                             avoid_leader_lines = avoid_leader_lines, colour_scale = colour_scale)
  l_obj$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(region_labels = l_obj, action = "add_region_labels")
}

#' Place repelled boxed labels beside labeled regions on a slice
#' @inherit geom_region_text_repel details
#' @inheritParams geom_region_label
#' @inheritParams geom_region_text_repel avoid_leader_lines
#' @examples
#' geom_region_label_repel(
#'   "atlas", ggplot2::aes(label = parcel, fill = mean_z), color = "black",
#'   fill_scale = ggplot2::scale_fill_gradient2("Mean z", low = "skyblue", high = "salmon"),
#'   seed = 42
#' )
#' @param ... All other parameters passed through to geom_label_repel
#' @return a `ggb` object with the relevant ggbrain_label field and an action of "add_region_labels"
#' @export
geom_region_label_repel <- function(image, mapping = NULL, min_px = 1L, ...,
    color_scale = NULL, fill_scale = NULL, show_legend = NULL, avoid_leader_lines = FALSE, colour_scale = NULL,
    slice_index = NULL, plane = NULL, coord = NULL) {
  l_obj <- ggbrain_label$new(geom = "label_repel", image = image, mapping = mapping, min_px = min_px,
                             ..., color_scale = color_scale, fill_scale = fill_scale, show_legend = show_legend,
                             avoid_leader_lines = avoid_leader_lines, colour_scale = colour_scale)
  l_obj$slice_target <- build_slice_target(slice_index, plane, coord)
  ggb$new(region_labels = l_obj, action = "add_region_labels")
}

parse_slice_coord_spec <- function(coord_str, error = TRUE) {
  fail <- function(msg) {
    if (isTRUE(error)) stop(msg, call. = FALSE)
    return(NULL)
  }
  if (!checkmate::test_string(coord_str)) {
    return(fail("Slice coordinate specifications must be non-missing character strings."))
  }
  m <- regexec("^\\s*([ijkxyz])\\s*=\\s*(.+?)\\s*$", coord_str, ignore.case = TRUE, perl = TRUE)
  parts <- regmatches(coord_str, m)[[1L]]
  if (length(parts) != 3L) {
    return(fail(paste0(
      "Invalid slice coordinate '", coord_str,
      "'. Expected form '<axis> = <value>' (e.g., 'x = -35.1', 'z = 48.5', 'x = 25%', or 'k = 1')."
    )))
  }
  axis <- tolower(parts[2L])
  raw_val <- parts[3L]
  plane <- switch(
    axis,
    i = , x = "sagittal",
    j = , y = "coronal",
    k = , z = "axial"
  )

  if (grepl("%$", raw_val)) {
    num_str <- trimws(sub("%$", "", raw_val))
    num <- suppressWarnings(as.numeric(num_str))
    if (is.na(num) || !is.finite(num) || num < 0 || num > 100) {
      return(fail(paste0("Invalid percentage coordinate '", coord_str, "'. Percentage must be between 0% and 100%.")))
    }
    return(list(axis = axis, plane = plane, kind = "pct", value = num))
  }

  num <- suppressWarnings(as.numeric(raw_val))
  if (is.na(num) || !is.finite(num)) {
    return(fail(paste0("Invalid numeric value in slice coordinate '", coord_str, "'.")))
  }

  if (axis %in% c("i", "j", "k")) {
    if (abs(num - round(num)) > sqrt(.Machine$double.eps) || num < 1) {
      return(fail(paste0("Voxel index coordinate '", coord_str, "' must be a positive integer.")))
    }
    return(list(axis = axis, plane = plane, kind = "voxel", value = as.integer(round(num))))
  }

  list(axis = axis, plane = plane, kind = "world", value = num)
}

parse_slice_coord_targets <- function(coord) {
  if (is.null(coord)) return(NULL)
  checkmate::assert_character(coord, min.len = 1L, any.missing = FALSE)
  lapply(coord, parse_slice_coord_spec, error = TRUE)
}

match_slice_coord_targets <- function(slice_df, coord_targets) {
  if (is.null(coord_targets) || nrow(slice_df) == 0L) return(integer(0))
  specs <- lapply(seq_len(nrow(slice_df)), function(i) {
    inputs <- slice_df$slice_grid[[i]]$coord_inputs %||% slice_df$coord_input[i]
    lapply(unique(c(inputs, slice_df$coord_label[i])), parse_slice_coord_spec, error = FALSE)
  })
  world_vals <- vapply(seq_len(nrow(slice_df)), function(i) {
    sg <- slice_df$slice_grid[[i]]
    if (is.list(sg) && !is.null(sg$slice_coord_world) && length(sg$slice_coord_world) == 1L) {
      as.numeric(sg$slice_coord_world)
    } else {
      NA_real_
    }
  }, numeric(1L))

  matched <- rep(FALSE, nrow(slice_df))
  for (target in coord_targets) {
    same_plane <- slice_df$plane == target$plane
    if (!any(same_plane)) next

    if (identical(target$kind, "voxel")) {
      hit <- same_plane & !is.na(slice_df$slice_number) & (slice_df$slice_number == target$value)
    } else {
      matches <- function(sp) {
        !is.null(sp) && identical(sp$kind, target$kind) && identical(sp$plane, target$plane) &&
          abs(sp$value - target$value) <= 1e-6
      }
      hit <- vapply(specs, function(row) any(vapply(row, matches, logical(1L))), logical(1L))
      if (identical(target$kind, "world")) {
        hit <- hit | (!is.na(world_vals) & abs(world_vals - target$value) <= 1e-4)
      }
      hit <- same_plane & hit
    }
    matched <- matched | hit
  }
  slice_df$slice_index[matched]
}

#' Adds custom annotations to one or more panels on the ggbrain plot
#' @param slice_index Optional integer vector of slice indices (1-based, in slice wrapping order)
#'   to which this annotation is added. Default \code{NULL} does not restrict by index.
#' @param ... Additional parameters passed to [ggplot2::annotate()] such as \code{label}, \code{geom},
#'   \code{x}, \code{y}, \code{xmin}, \code{xmax}, etc.
#' @param plane Optional character vector restricting the annotation to specific anatomical planes:
#'   one or more of \code{"sagittal"}, \code{"coronal"}, \code{"axial"}, \code{"x"}, \code{"y"}, or \code{"z"}
#'   (case-insensitive). Default \code{NULL} does not restrict by plane.
#' @param coord Optional character vector of slice coordinates restricting the annotation to matching
#'   slices (e.g., \code{"x = -35.1"}, \code{c("x = -35.1", "z = 48.5")}, \code{"x = 25\%"}, or
#'   \code{"k = 1"}). World coordinates match normalized slice inputs, rounded coordinate labels, or
#'   exact slice world positions; voxel coordinates (\code{i}, \code{j}, \code{k}) match the resolved
#'   slice number on that plane. Default \code{NULL} does not restrict by coordinate.
#' @details
#'   Add the annotation before a layer to place it underneath that layer, or
#'   after the layer to place it on top. See [ggbrain()] for drawing order.
#'
#'   Target slices by position (\code{slice_index}), anatomical \code{plane}, or slice \code{coord}.
#'   Combining selectors intersects them (for example, \code{plane = "sagittal", slice_index = c(1, 2)}
#'   annotates sagittal slices among panels 1 and 2). Omitting all three selectors applies the
#'   annotation to every slice.
#'
#'   For annotation coordinates such as `x`, `y`, or `xmin`, you may pass in a number. In this case, the value specifies the pixel
#'     position along the relevant axis (e.g., `x=26`). In addition, convenience values of 'left', 'right', and 'middle' can be used
#'     for the x axis, and 'top', 'bottom', and 'middle' for the y axis. 'middle' uses the midpoint of the coordinate range.
#'
#'   Use `"q1"` through `"q100"` for percentile positions along the relevant axis. For example,
#'   `x = "q25"` uses the 25th percentile. Decimal fractions also work, so `"q0.25"` is
#'   equivalent to `"q25"` and `"q1.0"` is equivalent to `"q100"`.
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#' p <- ggbrain() +
#'   images(c(underlay = t1)) +
#'   slices(c("x = -35", "z = 40")) +
#'   geom_brain("underlay") +
#'   annotate_slice(coord = "x = -35", x = "left", y = "top", label = "Sagittal", hjust = 0, vjust = 1) +
#'   annotate_slice(plane = "axial", x = "right", y = "top", label = "Axial", hjust = 1, vjust = 1)
#' @return a `ggb` object with the relevant annotations field and an action of "add_annotations"
#' @export
annotate_slice <- function(slice_index = NULL, ..., plane = NULL, coord = NULL) {
  target <- build_slice_target(slice_index = slice_index, plane = plane, coord = coord)
  ann <- c(list(...), list(slice_target = list(target)))
  ggb$new(annotations = list(ann), action = "add_annotations")
}

build_slice_target <- function(slice_index = NULL, plane = NULL, coord = NULL) {
  if (!is.null(slice_index)) {
    if (is.character(slice_index)) {
      stop(
        "`slice_index` must be positive integer slice index(es). ",
        "Use `coord = ...` or `plane = ...` to target slices by coordinate or plane.",
        call. = FALSE
      )
    }
    slice_index <- unique(checkmate::assert_integerish(
      slice_index, lower = 1L, min.len = 1L, any.missing = FALSE, coerce = TRUE
    ))
  }
  list(
    slice_index = slice_index,
    plane = normalize_orientation_plane(plane),
    coord = parse_slice_coord_targets(coord)
  )
}

#' Adds the coordinate labels to each panel based on the location of the slice along the slicing axis (e.g., z = 15)
#' @param x For panel placement, the x position of the coordinate label. If numeric, it is assumed to be the pixel position along the x axis (e.g., 26).
#'   Use `"left"`, `"right"`, or `"middle"` for the left edge, right edge, or midpoint of the coordinate range,
#'   or `"q[1-100]"` for a quantile-based position along the x axis.
#' @param y For panel placement, the y position of the coordinate label. If numeric, it is assumed to be the pixel position along the y axis (e.g., 26).
#'   Use `"top"`, `"bottom"`, or `"middle"` for the top edge, bottom edge, or midpoint of the coordinate range,
#'   or `"q[1-100]"` for a quantile-based position along the y axis.
#' @param ... For panel placement, additional arguments passed to [ggplot2::annotate()].
#'   For captions, styling options are `color` (or `colour`), `size` (in mm, as for panel text),
#'   `family`, `fontface`, `hjust`, and `lineheight`.
#' @param placement `"panel"` (default) draws the label in the image panel. `"caption"`
#'   puts a right-aligned caption below each image panel and ignores `x` and `y`.
#' @param slice_index Optional integer vector of 1-based slice positions to label.
#'   Default `NULL` does not restrict by position.
#' @param plane Optional character vector of anatomical planes to label: `"sagittal"`, `"coronal"`,
#'   or `"axial"` (or axis aliases `"x"`, `"y"`, `"z"`, case-insensitive). Default `NULL` does not
#'   restrict by plane.
#' @param coord Optional character vector of slice coordinates to label (for example,
#'   `"x = -35.1"`, `"z = 48.5"`, `"x = 25%"`, or `"k = 1"`), matching the same rules as
#'   [annotate_slice()]. Default `NULL` does not restrict by coordinate.
#' @details With panel placement, `y = "top"` and `y = "bottom"` reserve a band of
#'   background for text or label annotations. `x = "left"` and `x = "right"` inset
#'   the label and supply inward horizontal justification by default. Use a caption
#'   for narrow panels or large text, where the panel band may be too small.
#'
#'   Restrict coordinate labels to a subset of slices with `slice_index`, `plane`, or `coord`.
#'   Combining selectors intersects them; omitting all three labels every slice.
#'
#'   For quantile positions, `"q1"` means 1% and `"q1.0"` means 100% (equivalent to `"q100"`).
#' @return a `ggb` object with the action 'add_annotations', used in a `ggbrain` addition chain
#' @export
annotate_coordinates <- function(x = "right", y = "bottom", ..., placement = c("panel", "caption"),
                                 slice_index = NULL, plane = NULL, coord = NULL) {
  placement <- match.arg(placement)
  target <- build_slice_target(slice_index = slice_index, plane = plane, coord = coord)
  args <- list(...)
  if (placement == "caption") {
    allowed <- c("color", "colour", "size", "family", "fontface", "hjust", "lineheight")
    if (length(args)) checkmate::assert_names(names(args), type = "unique", subset.of = allowed)
    x <- y <- NA_character_
  }
  annotation <- c(
    list(label = ".coord_label", x = x, y = y, coord_placement = placement, slice_target = list(target)),
    args
  )
  ggb$new(annotations = list(annotation), action = "add_annotations")
}

combine_scoped_theme <- function(dots, fn_name) {
  if (!length(dots)) return(ggplot2::theme())
  nms <- names(dots)
  if (is.null(nms)) nms <- rep("", length(dots))

  res <- NULL
  explicit_leg <- ggplot2::theme()
  append_theme <- function(th) {
    explicit_leg <<- merge_explicit_legend(explicit_leg, th)
    if (is.null(res)) res <<- th else res <<- res + th
  }

  i <- 1L
  n <- length(dots)
  while (i <= n) {
    if (!nzchar(nms[i])) {
      el <- dots[[i]]
      if (!inherits(el, "theme")) {
        stop("Unnamed arguments to ", fn_name, "() must be ggplot2 theme objects.", call. = FALSE)
      }
      append_theme(el)
      i <- i + 1L
    } else {
      j <- i
      while (j <= n && nzchar(nms[j])) j <- j + 1L
      chunk <- dots[i:(j - 1L)]
      append_theme(do.call(ggplot2::theme, chunk))
      i <- j
    }
  }
  if (isTRUE(attr(res, "complete")) && length(explicit_leg)) {
    attr(res, "ggbrain_explicit_legend") <- explicit_leg
  }
  res
}

scoped_theme <- function(th, scope = c("figure", "slice")) {
  scope <- match.arg(scope)
  cls <- if (scope == "figure") "ggbrain_figure_theme" else "ggbrain_slice_theme"
  structure(list(theme = th), class = c(cls, "ggbrain_scoped_theme"))
}

scoped_theme_component <- function(th, scope) {
  obj <- ggb$new()
  obj$ggb_plot$components <- list(scoped_theme(th, scope))
  obj
}

#' Style the overall figure or slice panels separately
#'
#' Adding a plain [ggplot2::theme()] to a [ggbrain()] montage styles both the
#' overall figure annotation (montage title, subtitle, caption, background) and
#' every slice panel. Use `theme_figure()` to style only the figure/montage
#' annotation without overwriting per-slice titles or panel themes, and
#' `theme_slices()` to style all slice panels without altering the figure title,
#' subtitle, or caption.
#'
#' @param ... Named arguments forwarded to [ggplot2::theme()], existing
#'   [ggplot2::theme()] objects (unnamed), or a combination merged in argument
#'   order.
#' @details
#' Both functions compose with `+` on [ggbrain()] specifications and reusable
#' components, and on [figure compositions][ggbrain_composition].
#'
#' * On a montage, `theme_figure()` is equivalent to
#'   `patchwork::plot_annotation(theme = ...)` for figure framing (titles,
#'   subtitles, captions, backgrounds, margins) and also styles collected
#'   legends (`legend.*` elements) without overwriting per-slice titles or panel
#'   themes.
#' * On a montage, `theme_slices()` applies to every slice panel in addition
#'   order (beneath any per-slice `slices(..., theme_custom = ...)` override)
#'   and never touches the figure annotation.
#' * On a composition, `+ theme_figure()` styles the outer composition
#'   annotation (and collected legends when `plot_layout(guides = "collect")` is
#'   active), `& theme_figure()` styles the outer and child figure
#'   annotations without touching slice panels, and `+ theme_slices()` or
#'   `& theme_slices()` styles slice panels across child montages without
#'   touching montage or outer figure titles.
#'
#' @return A `ggb` specification component carrying the scoped theme.
#' @examples
#' img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
#' p <- ggbrain(images = list(stat = img)) +
#'   slices("k = 1", title = "Inferior") +
#'   slices("k = 2", title = "Superior") +
#'   geom_brain("stat") +
#'   ggplot2::labs(title = "B  Prediction-error slices") +
#'   theme_slices(plot.title = ggplot2::element_text(size = 9.5, hjust = 0.5)) +
#'   theme_figure(plot.title = ggplot2::element_text(size = 11, face = "bold", hjust = 0))
#' @name theme_figure
#' @export
theme_figure <- function(...) {
  th <- combine_scoped_theme(list(...), "theme_figure")
  scoped_theme_component(th, "figure")
}

#' @rdname theme_figure
#' @export
theme_slices <- function(...) {
  th <- combine_scoped_theme(list(...), "theme_slices")
  scoped_theme_component(th, "slice")
}

#' Render a ggbrain plot for use with ggplot2 and patchwork
#'
#' Both `render(p)` and `p + render()` return a visible patchwork. A single
#' specification produces one ggplot per slice. In a [composition][ggbrain_composition],
#' each complete montage occupies one position with its own annotations and
#' legends. To edit individual slices, render the original specification.
#' Assign the result to use it later without displaying it.
#'
#' Add figure labels, themes, layouts and annotations directly to [ggbrain()].
#' After rendering a single montage, `+ labs(title = ...)` and `+ theme(...)`
#' affect only the last panel. Use [patchwork::plot_annotation()] for a figure
#' title. Apply shared themes to a composition with `&` before rendering,
#' while its individual plots are still accessible. To display or save it, use
#' `print(p)` or `ggplot2::ggsave("brain.pdf", plot = p)` directly.
#'
#' @param x A ggbrain specification, a [ggbrain_build()] result, or a composition. Omit `x` to use `+ render()`.
#' @param ... Set `guides` to `"collect"`, `"keep"` or `"auto"` to override
#'   [patchwork::plot_layout()] for this rendering only. By default each montage
#'   collects its duplicate legends. On a composition, `guides = "collect"`
#'   lifts and deduplicates matching legends across composed montages unless a
#'   child sets `plot_layout(guides = "keep")`.
#' @return A visible `ggbrain_patchwork` object when given a plot, or a
#'   component for a ggbrain addition chain when `x` is omitted.
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#' brain <- ggbrain() +
#'   images(c(underlay = t1)) +
#'   slices(c("x = 25%", "x = 75%")) +
#'   geom_brain("underlay")
#'
#' figure <- render(brain)
#' figure[[1]] + ggplot2::labs(title = "Left hemisphere")
#' brain + render(guides = "keep")
#' @order 1
#' @export
render <- function(x, ...) {
  if (missing(x)) {
    ret <- ggb$new(action = "render")
    ret$ggb_render_args <- list(...)
    ret
  } else {
    if (!inherits(x, c("ggb", "ggbrain_composition", "ggbrain_built"))) {
      stop("Must pass a ggbrain specification, build, or composition to render()", call. = FALSE)
    }
    UseMethod("render") # pass to S3
  }
}

#' little helper function to create named list from objects
#' @param ... A set of arguments to be compiled into a list
#' @details The names of the objects will form the names of the list elements
#' @return A named \code{list} containing the supplied arguments.
#' @keywords internal
named_list <- function(...) {
  vnames <- as.character(match.call())[-1]
  return(setNames(list(...), vnames))
}


#' Scales for plotting separate color gradients for positive and negative values
#' @param name the scale name to be printed in the legend (above positive scale)
#' @param neg_scale a continuous `scale_fill_*` (for [scale_fill_bisided()]) or `scale_color_*`
#'   (for [scale_color_bisided()]) object used for negative values
#' @param pos_scale a continuous `scale_fill_*` (for [scale_fill_bisided()]) or `scale_color_*`
#'   (for [scale_color_bisided()]) object used for positive values and measured zeros
#' @param symmetric if TRUE, the limits of the positive scale will equal the inverse limits of
#'   the negative scale. Said differently, this makes the positive and negative scales symmetric
#' @details Note that this will absolutely not work as a general purpose ggplot2 scale!
#'   The positive/negative combination is achieved by adding two layers/geoms behind the
#'   scenes with different color scales. Use [scale_fill_bisided()] for [geom_brain()] and
#'   [scale_color_bisided()] for [geom_outline()].
#' @importFrom ggplot2 waiver
#' @return a `ggplot2` scale of type `ScaleContinuous` that includes negative and positive
#'   scales internally in the `$neg_scale` and `$pos_scale` elements
#' @export
scale_fill_bisided <- function(
  name = ggplot2::waiver(),
  neg_scale = scale_fill_distiller(palette="Blues", direction = 1),
  pos_scale = scale_fill_distiller(palette="Reds"), symmetric = TRUE) {

  checkmate::assert_class(neg_scale, "ScaleContinuous")
  stopifnot(neg_scale$aesthetics == "fill")

  checkmate::assert_class(pos_scale, "ScaleContinuous")
  stopifnot(pos_scale$aesthetics == "fill")

  checkmate::assert_logical(symmetric, len=1L)

  # fake the right class to allow this to validate at the ggbrain_layer stage
  ret <- list(
    name = name,
    neg_scale = neg_scale,
    pos_scale = pos_scale,
    aesthetics = "fill",
    na.value = "transparent",
    symmetric = symmetric
  )

  # hack package into tolerating made up scale object
  class(ret) <- c("list", "ScaleContinuous", "ScaleBisided", "Scale") # ggproto and gg classes lead to errors in print method
  return(ret)
}

#' @rdname scale_fill_bisided
#' @export
scale_colour_bisided <- function(
  name = ggplot2::waiver(),
  neg_scale = ggplot2::scale_colour_distiller(palette = "Blues", direction = 1),
  pos_scale = ggplot2::scale_colour_distiller(palette = "Reds"),
  symmetric = TRUE) {

  checkmate::assert_class(neg_scale, "ScaleContinuous")
  if (!"colour" %in% neg_scale$aesthetics) {
    stop("neg_scale must be a continuous ggplot2 scale_color_*() scale.", call. = FALSE)
  }

  checkmate::assert_class(pos_scale, "ScaleContinuous")
  if (!"colour" %in% pos_scale$aesthetics) {
    stop("pos_scale must be a continuous ggplot2 scale_color_*() scale.", call. = FALSE)
  }

  checkmate::assert_logical(symmetric, len = 1L)

  ret <- list(
    name = name,
    neg_scale = neg_scale,
    pos_scale = pos_scale,
    aesthetics = "colour",
    na.value = "transparent",
    symmetric = symmetric
  )

  class(ret) <- c("list", "ScaleContinuous", "ScaleBisided", "Scale")
  return(ret)
}

#' @rdname scale_fill_bisided
#' @export
scale_color_bisided <- scale_colour_bisided

# internal function to split <name> := <value> contrast syntax into list
contrast_split <- function(x, no_name="") {
  xsplit <- strsplit(x, ":=", fixed = TRUE)[[1L]]
  if (length(xsplit) == 2L) {
    con_name <- trimws(xsplit[1L])
    con_val <- trimws(xsplit[2L])
  } else {
    con_name <- no_name
    con_val <- x
  }

  return(list(name = con_name, value=con_val))
}

#' Set the target resolution for resampling slices in a ggbrain plot
#'
#' @param voxel_size A positive number specifying the target voxel size in millimeters (e.g., 1 for 1mm isotropic).
#'   The slices will be resampled to this resolution before display. If the input images have larger voxels
#'   (e.g., 2.5mm), they will be upsampled to the target resolution. If the input images have smaller voxels
#'   (e.g., 0.5mm), they will be downsampled.
#' @param interpolation A character string specifying the interpolation method to use. Options are:
#'   \itemize{
#'     \item \code{"nearest"} (value 1): Nearest neighbor interpolation. Fast but can produce blocky results.
#'     \item \code{"linear"} (value 3): Linear interpolation. Smooth but may blur edges.
#'     \item \code{"cubic"} (value 5): Cubic interpolation (default). Good balance of smoothness and edge preservation.
#'     \item \code{"lanczos"} (value 6): Lanczos interpolation. High quality but slower.
#'   }
#' @return A \code{ggb} object with the target resolution settings and an action of 'set_target_resolution'
#' @details
#'   This function allows you to display brain images at a different resolution than their native voxel size.
#'   For example, if your functional MRI data have 2.5mm voxels but you want to display them at 1mm resolution
#'   for publication-quality figures, you can use \code{target_resolution(1)} to upsample.
#'
#'   Conversely, if you have high-resolution images (e.g., 0.5mm) that are slow to render or result in
#'   very large file sizes, you can downsample them using \code{target_resolution(2)} to display at 2mm.
#'
#'   The resampling is performed on each 2D slice after extraction, which is more efficient than resampling
#'   the entire 3D volume. Each plane uses its two in-plane voxel spacings.
#'   Contrasts are evaluated before resampling. Logical masks, categorical conjunctions,
#'   labeled images, parcel-table contrasts (such as \code{atlas.beta}), and cluster IDs
#'   use nearest-neighbor interpolation. Combining a parcel-table column with a continuous
#'   voxelwise image (e.g., \code{atlas.beta + pe}) uses the requested continuous interpolation.
#'   For an integer atlas without a label table, request \code{interpolation = "nearest"}.
#'
#'   Note that upsampling does not add information to the image -- it simply provides a smoother visual
#'   representation. For the highest quality results with functional overlays on anatomical underlays,
#'   consider using a high-resolution anatomical template (e.g., 1mm) as your underlay.
#'
#' @examples
#'   t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
#'   overlay <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")
#'
#'   # Display 2.3 mm images at 1 mm resolution (upsampling) using cubic interpolation
#'   gg_obj <- ggbrain() +
#'     images(c(underlay = t1, overlay = overlay)) +
#'     slices(c("x = 0", "z = 20")) +
#'     target_resolution(1, interpolation = "cubic") +
#'     geom_brain("underlay") +
#'     geom_brain("overlay")
#'
#'   # Downsample to 4mm for faster rendering or smaller file sizes
#'   gg_obj_small <- ggbrain() +
#'     images(c(underlay = t1)) +
#'     slices(c("x = 0", "z = 20")) +
#'     target_resolution(4, interpolation = "linear") +
#'     geom_brain("underlay")
#'
#' @importFrom checkmate assert_number assert_choice
#' @export
target_resolution <- function(voxel_size, interpolation = "cubic") {
  checkmate::assert_number(voxel_size, lower = 1e-4, finite = TRUE)
  checkmate::assert_choice(interpolation, c("nearest", "linear", "cubic", "lanczos"))

  # Map human-friendly names to imager::imresize interpolation values
  # From imager::resize documentation:
  # 1 = nearest-neighbor, 2 = moving average, 3 = linear, 4 = grid, 5 = cubic, 6 = lanczos
  interp_map <- c(
    "nearest" = 1L,
    "linear" = 3L,
    "cubic" = 5L,
    "lanczos" = 6L
  )

  interp_value <- interp_map[[interpolation]]

  ret <- ggb$new(action = "set_target_resolution")
  ret$ggb_target_resolution <- list(
    voxel_size = voxel_size,
    interpolation = interpolation,
    interpolation_value = interp_value
  )

  return(ret)
}
