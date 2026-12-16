#' Generic R6 base class that is used to support + semantics
#' @details this object becomes a simple storage class that contains all relevant objects
#'   (e.g., ggbrain_images) required to generate a brain plot
#' @importFrom checkmate assert_class test_character
#' @importFrom R6 R6Class
#' @return A \code{ggb} R6 class object storing plot specifications for \code{ggbrain()}.
#' @keywords internal
ggb <- R6::R6Class(
  "ggb",
  private=list(
    # Retrieve slices with target resolution settings, if present
    get_slices_for_render = function(img, categorical_images, layers, contrasts, volume_callback) {
      resolution <- self$ggb_target_resolution
      available_sources <- union(img$get_image_names(), names(contrasts))
      opacity_images <- unique(unlist(lapply(layers, function(layer) {
        pixel_sources(layer$mapping, available_sources)
      }), use.names = FALSE))
      img$get_slices(
        contrasts = contrasts,
        target_resolution = resolution$voxel_size,
        resample_interpolation = resolution$interpolation_value %||% 5L,
        categorical_images = categorical_images,
        opacity_images = as.character(opacity_images),
        volume_callback = volume_callback
      )
    },

    # Compute layer sources and inline contrasts from layer definitions
    compute_layer_sources = function(layer_defs, img, defined_contrast_names = character(0)) {
      available_sources <- c(img$get_image_names(), defined_contrast_names)
      is_contrast <- !layer_defs %in% available_sources
      layer_sources <- rep(NA_character_, length(layer_defs))
      layer_sources[!is_contrast] <- layer_defs[!is_contrast]

      inline_contrasts <- list()
      if (any(is_contrast)) {
        inline_contrasts <- lapply(layer_defs[is_contrast], contrast_split)

        con_names <- sapply(inline_contrasts, "[[", "name")
        unnamed <- con_names == ""
        reserved <- unique(c(available_sources, con_names[!unnamed]))
        generated <- make.unique(c(reserved, rep("con", sum(unnamed))))
        con_names[unnamed] <- generated[seq_along(generated) > length(reserved)]
        inline_contrasts <- lapply(inline_contrasts, "[[", "value")
        names(inline_contrasts) <- con_names

        layer_sources[is_contrast] <- con_names
      }

      list(layer_sources = layer_sources, inline_contrasts = inline_contrasts)
    },

    assign_layer_sources = function(layer_sources, layers = self$ggb_layers) {
      for (ii in seq_along(layer_sources)) {
        layers[[ii]]$source <- layer_sources[ii]
      }
      layers
    }
  ),
  public=list(
    #' @field ggb_images ggbrain_images object for this plot
    ggb_images = NULL,

    #' @field ggb_image_labels a named list of data.frames that label corresponding images
    ggb_image_labels = NULL,

    #' @field ggb_slices list slices to extract for this plot
    ggb_slices = NULL,

    #' @field ggb_cluster_stats Named native-volume clustering specifications.
    ggb_cluster_stats = NULL,

    #' @field ggb_contrasts a character vector of contrasts to be computed as part of this plot
    ggb_contrasts = NULL,

    #' @field ggb_draw_order Sequence of image layers, annotations and region labels added with `+`.
    ggb_draw_order = character(),

    #' @field ggb_layers a list of ggbrain_layer objects containing the bottom-to-top layers to be plotted
    ggb_layers = NULL,

    #' @field ggb_plot a ggbrain_plot object containing the specification of the plot
    ggb_plot = NULL,

    #' @field ggb_annotations a list of annotation objects
    ggb_annotations = NULL,

    #' @field ggb_region_labels a list of ggbrain_label objects to be added as text to label regions
    ggb_region_labels = NULL,

    #' @field ggb_target_resolution a list with target resolution settings (voxel_size, interpolation, interpolation_value)
    ggb_target_resolution = NULL,

    #' @field ggb_render_args optional list of arguments forwarded to $render() when using + render(...)
    ggb_render_args = NULL,

    #' @field action what should this ggb object contribute to another when added with it?
    action = NULL,

    #' @description create a new ggb object. Note that inputs are always cloned to avoid
    #'   unintended modify-in-place behaviors of R6 classes.
    #' @param images a ggbrain_images object containing relevant images
    #' @param slices a character vector of slices to extract
    #' @param contrasts a character vector of contrasts to define and compute
    #' @param layers a list of ggbrain_layer objects
    #' @param labels a list of data.frames with labels that align with one or more images
    #' @param annotations a list of data.frames with annotations that will be added to specific slices
    #' @param region_labels a list of ggbrain_label objects with text-based labels to be drawn on the plot
    #' @param title overall title of the plot
    #' @param bg_color the background color of the overall plot
    #' @param text_color the text color of the overall plot; if NULL, a contrasting color is chosen from the background
    #' @param base_size the base size of text on the plot
    #' @param action the action to be taken when adding this object to an existing ggb
    initialize=function(images=NULL, slices=NULL, contrasts = NULL, layers = NULL, labels = NULL, annotations=NULL, region_labels = NULL,
      title = NULL, bg_color=NULL, text_color=NULL, base_size = NULL, action=NULL) {
      if (!is.null(images)) {
        checkmate::assert_class(images, "ggbrain_images")
        self$ggb_images <- images$clone(deep=TRUE)
      }

      if (!is.null(slices)) self$add_slices(slices)

      if (!is.null(contrasts)) self$add_contrasts(contrasts)

      if (!is.null(layers)) {
        # form one-element list if a ggbrain_object is passed
        if (checkmate::test_class(layers, "ggbrain_layer")) layers <- list(layers)
        self$add_layers(layers)
      }

      if (!is.null(labels)) {
        checkmate::assert_list(labels, names = "unique")
        do.call(self$add_image_labels, labels)
      }

      if (!is.null(annotations)) {
        self$add_annotations(annotations)
      }

      if (!is.null(region_labels)) {
        self$add_region_labels(region_labels)
      }

      # initialize empty ggbrain_plot object for future population
      self$ggb_plot <- ggbrain_plot$new(title, bg_color, text_color, base_size)

      # for tracking addition actions
      if (!is.null(action)) {
        self$action <- action
      }
    },

    #' @description add layers from another ggb object to this one
    #' @param ilist a list of ggbrain_layer objects. If a ggb object is passed, we
    #'   will get this list from obj$ggb_layers
    add_layers = function(ilist) {
      if (checkmate::test_class(ilist, "ggb")) {
        ilist <- ilist$ggb_layers
      }
      checkmate::assert_list(ilist)
      sapply(ilist, function(x) checkmate::assert_class(x, "ggbrain_layer"))

      ilist <- lapply(ilist, function(x) x$clone(deep = TRUE))
      self$ggb_layers <- c(self$ggb_layers, ilist)
      self$ggb_draw_order <- c(self$ggb_draw_order, rep("layer", length(ilist)))

      names(self$ggb_layers) <- sapply(self$ggb_layers, "[[", "name")
      return(self)
    },

    #' @description add slices to the existing vector of slices
    #' @param slices a character vector of slices to be appended to the existing slices
    add_slices = function(slices=NULL) {
      if (is.null(slices)) return(self) # nothing to do

      if (checkmate::test_character(slices)) {
        # if slices is a simple character vector, store as list with coordinate element
        slices <- lapply(slices, function(x) list(coordinate = x))
      } else if (checkmate::test_list(slices)) {
        sapply(slices, function(x) stopifnot("coordinate" %in% names(x)))
      } else {
        stop("Cannot determine how to add slices with the input provided")
      }

      self$ggb_slices <- c(self$ggb_slices, slices)
      return(self)
    },

    #' @description add contrast definitions to the plot object
    #' @param contrasts a character vector of contrasts to compute as part of the plot generation
    add_contrasts = function(contrasts) {

      if (checkmate::test_character(contrasts)) {
        contrasts <- as.list(contrasts) # convert to list for type consistency
      }

      # for testing
      #contrasts <- c(x="a - b", "diff := a*b", c="x := y + z", "t + j")
      #contrasts <- c(x="a - b", "diff := a*b") #, c="x := y + z")
      has_names <- sapply(seq_along(contrasts), function(i) checkmate::test_named(contrasts[i]) )
      if (any(has_names)) {
        # verify that the named arguments don't use := operator
        nm <- contrasts[has_names]
        sapply(seq_along(nm), function(i) {
          if (grepl(":=", nm[i], fixed=TRUE)) {
            stop(glue::glue(
              "Contrasts must either use the named form c(nm='con def')",
              "or the := operator: 'nm := con def'.",
              " Problem with {names(nm)[i]}='{nm[i]}'"
            ))
          }
        })
      }

      if (any(!has_names)) {
        un <- contrasts[!has_names]
        un <- lapply(seq_along(un), function(i) {
          if (!grepl("^\\s*[\\w.]+\\s*:=.*$", un[[i]], perl = TRUE)) {
            stop(glue::glue(
              "Contrasts must either use the named form c(nm='con def')",
              "or the := operator: 'nm := con def'.",
              " Problem with '{un[[i]]}'"
            ))
          } else {
            return(contrast_split(un[[i]]))
          }
        })

        contrasts[!has_names] <- lapply(un, "[[", 2) # retain contrast definitions as value (named list)
        names(contrasts)[!has_names] <- sapply(un, "[[", 1) # use first element (contrast name) as list names
      }

      checkmate::assert_names(names(contrasts), type = "unique")
      self$ggb_contrasts <- merge_contrast_definitions(self$ggb_contrasts, contrasts, as_list = TRUE)
      return(self)
    },

    #' @description add annotations to panels
    #' @param annotations a list or data.frame containing the annotations to add to each panel. Minimally,
    #'   the list or data.frame must contain \code{position} and \code{label} columns that define the position
    #'   and text to be added. Other arguments that pass through to ggplot2::annotate() can be provided as columns/elements
    #'   in \code{annotations} and these will be passed through to annotate
    add_annotations = function(annotations = NULL) {
      if (is.null(annotations)) {
        return(self) # no change
      }

      # wrap data.frame input as single-element list for type consistency
      if (checkmate::test_data_frame(annotations)) annotations <- list(annotations)

      checkmate::assert_list(annotations)

      # convert each element to a tibble
      ann <- lapply(annotations, function(aa) {
        checkmate::assert_multi_class(aa, c("data.frame", "list"))

        # orientation annotations carry params and will be expanded later
        if (rlang::has_name(aa, "orientation_params")) {
          if (is.data.frame(aa)) return(tibble::as_tibble(aa))
          si <- aa$orientation_params$slice_index
          if (!is.null(si)) {
            return(tibble::tibble(
              slice_index = as.integer(si),
              orientation_params = rep(list(aa$orientation_params), length(si))
            ))
          }
          return(tibble::tibble(orientation_params = list(aa$orientation_params)))
        }

        # crosshair annotations carry params and will be expanded later
        if (rlang::has_name(aa, "crosshair_params")) {
          if (is.data.frame(aa)) return(tibble::as_tibble(aa))
          return(tibble::tibble(crosshair_params = list(aa$crosshair_params)))
        }

        if (!rlang::has_name(aa, "geom")) aa$geom <- "text" # default to text geom
        if (any(aa$geom %in% c("label", "text"))) {
          # enforce that label and position are present for text/label
          checkmate::assert_subset(c("label", "x", "y"), names(aa))
        }
        tibble::as_tibble(aa) # convert lists to tibbles so that singular values in one field are replicated if other fields are many
      })

      # append annotations
      self$ggb_annotations <- c(self$ggb_annotations, ann)
      self$ggb_draw_order <- c(self$ggb_draw_order, rep("annotation", length(ann)))
    },

    #' @description add labels to a given image
    #' @param ... a named list of arguments where each is a data.frame with labels denoting corresponding images
    add_image_labels = function(...) {
      label_args <- list(...)

      # return unchanged object if no input labels found
      if (is.null(label_args) || length(label_args) == 0L) {
        return(self)
      }

      label_names <- names(label_args)
      if (is.null(label_names) || any(label_names == "")) {
        stop("All arguments must be named, with the name referring to the image to be labeled.")
      }

      sapply(label_args, function(x) checkmate::assert_data_frame(x) )
      sapply(label_args, function(x) {
        if (!checkmate::test_subset(c("value"), names(x))) {
          stop("Labels data.frame must contain a 'value' column corresponding to the numeric image values to be labeled")
        }
      })

      self$ggb_image_labels <- c(self$ggb_image_labels, label_args)
      return(self)
    },

    #' @description add a list of ggbrain_label objects to the overall ggb for compiling a plot
    #' @param labels a list of data.frames with region labels that should be plotted on each slice. This is generated
    #'   internally by ggbrain_images$get_slices() in the $slice_labels field.
    add_region_labels = function(labels = NULL) {
      if (checkmate::test_class(labels, "ggbrain_label")) {
        labels <- list(labels) # make into one-element list for consistency
      }

      sapply(labels, function(x) checkmate::assert_class(x, "ggbrain_label"))
      labels <- lapply(labels, function(x) x$clone(deep = TRUE))
      self$ggb_region_labels <- c(self$ggb_region_labels, labels)
      self$ggb_draw_order <- c(self$ggb_draw_order, rep("label", length(labels)))
    },

    #' @description Compile a plot into a patchwork of ggplot2 panels. The original
    #'   specification remains available for further ggbrain additions.
    #' @param guides Optional legend override for this rendering. Defaults to the
    #'   setting in [patchwork::plot_layout()] or `"collect"` if unspecified.
    render = function(guides = NULL) {
      prepared <- self$prepare()
      if (is.null(prepared)) return(NULL)
      self$ggb_plot$assemble_panels(prepared$panels)
      figure <- self$ggb_plot$plot(guides)
      figure
    },

    #' @description Resolve a montage without constructing graphics. See [ggbrain_build()].
    #' @param plot Destination for resolved slices and layer settings.
    #' @param volume_callback Optional function receiving native volumes before extraction.
    #' @param slices_only Stop after extracting slices.
    prepare = function(plot = self$ggb_plot, volume_callback = NULL, slices_only = FALSE) {
      if (!slices_only && !length(self$ggb_layers)) {
        warning("No brain layers added to this object yet. Use + geom_brain() or + geom_outline() to add.")
        return(NULL)
      }

      if (is.null(self$ggb_images) || !length(self$ggb_images$get_image_names())) {
        stop("No images added to this object yet. Use + images() to add.", call. = FALSE)
      }

      img <- self$ggb_images$clone(deep = TRUE)
      if (!is.null(self$ggb_image_labels)) do.call(img$add_labels, self$ggb_image_labels)

      stats <- resolve_cluster_stats(self, img)
      locations <- cluster_location_resolver(stats)
      render_slices <- resolve_slices(self$ggb_slices, locations)
      render_layers <- lapply(self$ggb_layers, function(layer) layer$clone(deep = TRUE))

      if (!is.null(render_slices)) {
        img$add_slices(vapply(render_slices, `[[`, character(1L), "coordinate"))
      }

      if (length(self$ggb_slices) && !length(img$slices) && !length(render_slices)) {
        stop("No slices to render. Add slices() with explicit coordinates or adjust the cluster selection.")
      }
      # image/contrast definitions for each layer
      layer_defs <- trimws(vapply(render_layers, `[[`, character(1L), "definition"))
      layer_info <- private$compute_layer_sources(
        layer_defs,
        img,
        defined_contrast_names = union(names(img$contrasts), names(self$ggb_contrasts))
      )
      layer_sources <- layer_info$layer_sources
      inline_contrasts <- layer_info$inline_contrasts
      if (any(names(inline_contrasts) %in% names(stats))) stop("Inline contrast would replace a cluster statistic.")
      contrasts <- img$contrasts
      if (length(self$ggb_contrasts)) {
        checkmate::assert_list(self$ggb_contrasts, names = "unique")
        contrasts <- merge_contrast_definitions(contrasts, self$ggb_contrasts)
      }
      if (length(inline_contrasts)) {
        checkmate::assert_list(inline_contrasts, names = "unique")
        replaced <- intersect(names(inline_contrasts), names(contrasts))
        replaced <- replaced[vapply(replaced, function(nm) {
          !identical(trimws(inline_contrasts[[nm]]), trimws(contrasts[[nm]]))
        }, logical(1L))]
        if (length(replaced)) {
          warning(
            "Inline contrast(s) overwrite existing contrast definitions: ",
            paste(replaced, collapse = ", ")
          )
        }
        contrasts <- merge_contrast_definitions(contrasts, inline_contrasts)
      }
      # This render-local clone already contributed its cached definitions above.
      # Avoid merging their replacement history a second time in get_slices().
      img$contrasts <- NULL
      slc <- private$get_slices_for_render(img, names(stats) %||% character(), render_layers, contrasts, volume_callback)

      plot$slices <- slc
      if (slices_only) return(slc)

      # populate source fields in layers so that the appropriate layer can be looked up from slices
      render_layers <- private$assign_layer_sources(layer_sources, render_layers)

      # Align panel settings with the actual slices (after deduplication in get_slices)
      panel_settings <- lapply(slc$coord_input, function(ci) {
        idx <- which(vapply(render_slices, function(x) isTRUE(x$coordinate == ci), logical(1)))
        if (length(idx) == 0L) list() else render_slices[[idx[1L]]]
      })

      plot$layers <- render_layers
      plot$panel_settings <- panel_settings
      plot$annotations <- self$ggb_annotations
      plot$region_labels <- self$ggb_region_labels
      list(panels = plot$prepare_panels(cluster_locations = locations, draw_order = self$ggb_draw_order), clusters = stats)
    },

    #' @description get the slice data from the plot for inspection
    #' @param image_name optional character string specifying a single image to extract. If NULL, returns
    #'   all images for each slice.
    #' @param slice_index optional integer vector specifying which slices to return. If NULL, returns all slices.
    #' @param as_matrix if TRUE, convert data.frames to matrices using df2mat(). Default: FALSE
    #' @return A list of slice data. If \code{image_name} is specified, returns a list of data.frames (or matrices)
    #'   for that image across slices. If \code{image_name} is NULL, returns a nested list where each element
    #'   contains all images for that slice.
    #' @details Extracts slices on demand without drawing. See [ggbrain_slice_data()].
    get_slice_data = function(image_name = NULL, slice_index = NULL, as_matrix = FALSE) {
      if (is.null(self$ggb_plot$slices)) self$prepare(slices_only = TRUE)
      select_slice_data(self$ggb_plot$slices$slice_data, image_name, slice_index, as_matrix)
    },

    #' @description plot this ggb object -- just an alias for render
    #' @param guides Optional legend override for this rendering. Defaults to the
    #'   setting in [patchwork::plot_layout()] or `"collect"` if unspecified.
    #' @details requires that required elements are in place already.
    plot = function(guides = NULL) {
      self$render(guides)
    }
  )
)

# Both complete plots and individual components have class ggb. Check only
# structural requirements here so errors in complete plots still reach users.
missing_plot_components <- function(x) {
  images <- x$ggb_images
  c(
    if (is.null(images) || !length(images$get_image_names())) "images()",
    if (!length(x$ggb_slices) && !length(images$slices)) "slices()",
    if (!length(x$ggb_layers)) "geom_brain() or geom_outline()"
  )
}

#' Display or save a ggbrain plot
#'
#' A complete ggbrain specification displays automatically at the console and
#' in notebook chunks. Use `print(x)` inside loops and functions. Printing an
#' incomplete specification lists the missing components. Add figure labels,
#' themes and layouts directly to the specification. Combine complete plots
#' with [figure composition][ggbrain_composition]. Use [render()] to edit
#' individual panels.
#'
#' [ggplot2::ggsave()] accepts the specification directly as its `plot` argument.
#' When you omit `plot`, it saves [ggplot2::last_plot()]. Both rendering and
#' displaying a complete figure set the last plot to the full patchwork.
#' [grid::grid.draw()] draws inside the current viewport without starting a page.
#' @rdname plot.ggb
#' @order 1
#' @param x A plot specification created with [ggbrain()] or a
#'   [figure composition][ggbrain_composition].
#' @param ... Arguments passed to [render()], such as `guides = "keep"`.
#' @param newpage Start a new page before drawing. Defaults to `is.null(vp)`.
#' @param vp Optional viewport or viewport name. Drawing returns to the
#'   caller's viewport when finished.
#' @return `print()` returns the original specification invisibly. `plot()`
#'   returns the rendered patchwork invisibly, or `NULL` if there are no layers.
#'   `grid.draw()` returns invisibly.
#' @export
plot.ggb <- function(x, ..., newpage = is.null(vp), vp = NULL) {
  p <- x$plot(...)
  if (!is.null(p)) plot(p, newpage = newpage, vp = vp)
  invisible(p)
}

#' @rdname plot.ggb
#' @order 1
#' @export
print.ggb <- function(x, ..., newpage = is.null(vp), vp = NULL) {
  if (identical(x$action, "render")) {
    cat("<ggbrain> Add to a ggbrain plot with '+ render()' to return a patchwork.\n")
    return(invisible(x))
  }
  needed <- missing_plot_components(x)
  if (length(needed)) {
    cat("<ggbrain> Add ", paste(needed, collapse = ", "), " to draw this plot.\n", sep = "")
  } else {
    plot(x, ..., newpage = newpage, vp = vp)
  }
  invisible(x)
}

#' @rdname plot.ggb
#' @order 1
#' @param recording Whether grid should record the drawing on its display list.
#' @importFrom grid grid.draw
#' @export
grid.draw.ggb <- function(x, recording = TRUE) {
  if (identical(x$action, "render")) {
    stop("Cannot draw a render() component directly. Add it to a complete ggbrain plot with '+ render()'.", call. = FALSE)
  }
  needed <- missing_plot_components(x)
  if (length(needed)) {
    stop("Cannot draw an incomplete ggbrain plot. Add ", paste(needed, collapse = ", "), ".", call. = FALSE)
  }
  draw_ggbrain_patchwork(x$render(), recording)
}

#' Render a ggbrain specification as a patchwork
#' 
#' @param x the \code{ggb} object to be rendered to a \code{ggbrain_patchwork} object
#' @param ... additional arguments passed to the render method
#' @return A visible `ggbrain_patchwork` object. See [render()] for examples.
#' @export
render.ggb <- function(x, ...) {
  x$render(...)
}

#' Draw a rendered ggbrain patchwork
#'
#' Use [grid::grid.draw()] to draw in the current viewport. For an export
#' with a blank figure background, also pass `bg = "transparent"` to
#' [ggplot2::ggsave()] so the device does not inherit the last panel's color.
#' @param x A `ggbrain_patchwork` object returned by [render()].
#' @inheritParams plot.ggb
#' @param ... additional arguments. Not currently used
#' @return \code{patchworkGrob} object, invisibly
#' @importFrom grid grid.newpage rectGrob gpar pushViewport seekViewport upViewport
#' @importFrom patchwork patchworkGrob
#' @export
plot.ggbrain_patchwork <- function(x, newpage = is.null(vp), vp = NULL, ...) {
  if (isTRUE(newpage)) grid.newpage()
  if (!is.null(vp)) {
    # seekViewport() starts at the root, even if the lookup fails. Its
    # destination need not be a direct child of the caller's viewport.
    previous <- grid::current.vpPath()
    on.exit({
      upViewport(0)
      if (!is.null(previous)) grid::downViewport(previous, strict = TRUE)
    }, add = TRUE)
    if (is.character(vp)) seekViewport(vp) else pushViewport(vp)
  }
  draw_ggbrain_patchwork(x)
}

resolve_patchwork_bg <- function(x) {
  ann_theme <- x$patches$annotation$theme
  if (is.null(ann_theme)) return(NULL)
  # Resolve inheritance so complete themes that inherit plot.background$fill
  # from rect (such as theme_bw()) still paint the figure background, while
  # blank or transparent themes (such as theme_void()) skip it.
  bg_el <- ggplot2::calc_element("plot.background", ann_theme)
  if (is.null(bg_el) || inherits(bg_el, "element_blank")) return(NULL)
  bg <- bg_el$fill
  if (is.null(bg) || !length(bg)) return(NULL)
  if (is.atomic(bg)) {
    if (is.na(bg[1L]) || (is.character(bg) && !nzchar(bg[1L]))) return(NULL)
    bg <- bg[1L]
    transparent <- tryCatch(
      grDevices::col2rgb(bg, alpha = TRUE)[4L, 1L] == 0L,
      error = function(e) FALSE
    )
    if (isTRUE(transparent)) return(NULL)
  }
  bg
}

# Per-slice coordinate captions (caption-1, caption-2, ...) belong directly under
# their slice panels rather than below a bottom legend. Keep figure-level captions
# (named "caption") at the very bottom of the figure.
place_slice_captions_above_bottom_guides <- function(gt) {
  if (!inherits(gt, "gtable")) return(gt)
  panel_area <- gt$layout[gt$layout$name == "panel-area", , drop = FALSE]
  gb_rows <- unique(gt$layout$t[
    (gt$layout$name == "guide-box" & gt$layout$t == gt$layout$b) |
      grepl("^guide-box-bottom-", gt$layout$name)
  ])
  for (g_row in sort(gb_rows, decreasing = TRUE)) {
    gb_idx <- which((gt$layout$name == "guide-box" | grepl("^guide-box-bottom-", gt$layout$name)) &
                      gt$layout$t == g_row & gt$layout$b == g_row)
    if (!length(gb_idx)) next
    if (!any(!vapply(gt$grobs[gb_idx], inherits, logical(1L), "zeroGrob"))) next
    is_collected <- any(gt$layout$name[gb_idx] == "guide-box")
    if (is_collected && nrow(panel_area) == 1L && g_row <= panel_area$b) next

    cap_row <- g_row + 1L
    space_row <- g_row - 1L
    if (cap_row > nrow(gt) || space_row < 1L) next
    cap_idx <- which(grepl("^caption-[0-9]+$", gt$layout$name) & gt$layout$t == cap_row & gt$layout$b == cap_row)
    if (!length(cap_idx)) next
    if (!any(!vapply(gt$grobs[cap_idx], inherits, logical(1L), "zeroGrob"))) next

    sp_idx <- which(gt$layout$t == space_row & gt$layout$b == space_row)
    gt$layout$t[cap_idx] <- space_row
    gt$layout$b[cap_idx] <- space_row
    gt$layout$t[sp_idx] <- g_row
    gt$layout$b[sp_idx] <- g_row
    gt$layout$t[gb_idx] <- cap_row
    gt$layout$b[gb_idx] <- cap_row

    h_sp <- gt$heights[space_row]
    h_gb <- gt$heights[g_row]
    h_cp <- gt$heights[cap_row]
    gt$heights[space_row] <- h_cp
    gt$heights[g_row] <- h_sp
    gt$heights[cap_row] <- h_gb
  }
  gt
}

ggbrain_patchwork_grob <- function(x) {
  # A plot_layout() or plot_annotation() added after render() can also request
  # or re-orient collected guides on either a composition or a standalone montage.
  x <- prepare_composition_guides(x)
  gt <- collected_patchwork_grob(x)
  if (isTRUE(attr(x, "ggbrain_montage"))) {
    gt <- place_slice_captions_above_bottom_guides(gt)
  } else {
    outer_bg <- resolve_patchwork_bg(x) %||%
      ggplot2::calc_element("plot.background", ggplot2::theme_get())$fill
    gt <- deduplicate_collected_guides(gt, outer_bg = outer_bg)
  }
  gt
}

# Keep page management separate from drawing. Fixed-aspect panels can leave
# margins, which should use the figure background even if the last slice differs.
draw_ggbrain_patchwork <- function(x, recording = TRUE) {
  grob <- ggbrain_patchwork_grob(x)
  ggplot2::set_last_plot(x)
  bg <- resolve_patchwork_bg(x)
  if (!is.null(bg)) {
    grid.draw(rectGrob(gp = gpar(fill = bg, col = NA)), recording = recording)
  }
  grid.draw(grob, recording = recording)
  invisible(grob)
}

#' default S3 method for ggbrain_patchwork objects (post-render)
#' @rdname plot.ggbrain_patchwork
#' @export
print.ggbrain_patchwork <- plot.ggbrain_patchwork

#' @rdname plot.ggbrain_patchwork
#' @param recording Whether grid should record the drawing on its display list.
#' @importFrom grid grid.draw
#' @export
grid.draw.ggbrain_patchwork <- function(x, recording = TRUE) {
  draw_ggbrain_patchwork(x, recording = recording)
}

# Prefer the ggb addition method when a ggplot2 operand also implements +.
#' @exportS3Method chooseOpsMethod ggb
chooseOpsMethod.ggb <- function(x, y, mx, my, cl, reverse) {
  identical(mx, `+.ggb`) || identical(mx, `|.ggb`) || identical(mx, `/.ggb`)
}

# Normalize both ggplot2 3.x labels and the S7 labels introduced in 4.0.
# Preserve omitted fields and explicit NULLs so patchwork can merge in order.
figure_component <- function(x) {
  if (inherits(x, c("labels", "ggplot2::labels"))) {
    unsupported <- setdiff(names(x), c("title", "subtitle", "caption"))
    if (length(unsupported)) {
      stop(
        "Unsupported labs() fields: ", paste(unsupported, collapse = ", "), ". ",
        "Use title, subtitle or caption for the figure, slices(xlab = ..., ylab = ...) ",
        "for axes, and layer scales for legend titles. Call render() first to edit individual panels.",
        call. = FALSE
      )
    }
    return(do.call(patchwork::plot_annotation, as.list(x), quote = TRUE))
  }
  if (inherits(x, c("Guides", "guides", "ggplot2::Guides"))) {
    stop(
      "Cannot add guides() directly to a ggbrain object because brain layers use separate internal scales. ",
      "Use theme(legend.position = \"none\") to hide all legends, show_legend = FALSE to hide one layer, ",
      "or set guide = ... on the layer's fill_scale or color_scale. Call render() first to edit individual panels.",
      call. = FALSE
    )
  }
  if (inherits(x, c("theme", "ggbrain_scoped_theme", "plot_annotation", "plot_layout"))) return(x)
  stop(
    "Cannot add an object of class '", paste(class(x), collapse = "/"),
    "' to a ggbrain object. Call render() first to edit individual panels.",
    call. = FALSE
  )
}

#' Add layers and figure settings to a ggbrain specification
#' @param o1 A ggbrain specification.
#' @param o2 A ggbrain component, a ggplot2 theme, figure labels, a patchwork
#'   layout or a patchwork annotation. See [ggbrain()] for precedence and examples.
#' @return A new specification, or a patchwork when adding [render()].
#' @export
`+.ggb` <- function(o1, o2) {
  if (inherits(o1, "ggplot")) {
    stop("Use | or / to combine figures.", call. = FALSE)
  }
  if (!inherits(o1, "ggb") || identical(o1$action, "render")) {
    stop("Start with a ggbrain specification on the left of +.", call. = FALSE)
  }
  if (inherits(o2, c("ggbrain_composition", "ggplot"))) {
    stop("Use | or / to combine figures.", call. = FALSE)
  }

  actions <- c()
  if (!inherits(o2, "ggb")) {
    components <- list(figure_component(o2))
  } else {
    components <- o2$ggb_plot$components
    actions <- o2$action
  }
  if (inherits(o2, "ggb") && is.null(actions)) {
    # Combine a reusable specification with the left-hand plot.
    if (!is.null(o2$ggb_slices)) actions <- c(actions, "add_slices")
    if (!is.null(o2$ggb_cluster_stats)) actions <- c(actions, "add_cluster_stats")
    if (!is.null(o2$ggb_contrasts)) actions <- c(actions, "add_contrasts")
    if (!is.null(o2$ggb_images) && length(o2$ggb_images$get_image_names())) actions <- c(actions, "add_images")
    if (!is.null(o2$ggb_layers)) actions <- c(actions, "add_layers")
    if (!is.null(o2$ggb_image_labels)) actions <- c(actions, "add_image_labels")
    if (!is.null(o2$ggb_annotations)) actions <- c(actions, "add_annotations")
    if (!is.null(o2$ggb_region_labels)) actions <- c(actions, "add_region_labels")
    if (!is.null(o2$ggb_target_resolution)) actions <- c(actions, "set_target_resolution")
  }

  if (length(components)) actions <- c(actions, "add_components")
  if (is.null(actions)) return(o1) #nothing to do

  oc <- o1$clone(deep = TRUE)
  oc$action <- NULL # always make sure no action is needed in combined object
  oc$ggb_plot$slices <- NULL

  for (aa in actions) {
    if (aa == "add_slices") {
      oc$add_slices(o2$ggb_slices)
    } else if (aa == "add_cluster_stats") {
      duplicates <- intersect(names(oc$ggb_cluster_stats), names(o2$ggb_cluster_stats))
      if (length(duplicates)) stop("Duplicate cluster statistic: ", paste(duplicates, collapse = ", "))
      oc$ggb_cluster_stats <- c(oc$ggb_cluster_stats, o2$ggb_cluster_stats)
    } else if (aa == "add_contrasts") {
      oc$add_contrasts(o2$ggb_contrasts)
    } else if (aa == "add_images") {
      if (is.null(oc$ggb_images)) {
        oc$ggb_images <- o2$ggb_images$clone(deep = TRUE)
      } else {
        # use direct addition approach (by reference) -- yields single ggbrain_images object
        oc$ggb_images$add(o2$ggb_images)
      }
    } else if (aa == "add_layers") {
      oc$add_layers(o2$ggb_layers)
    } else if (aa == "add_image_labels") {
      do.call(oc$add_image_labels, o2$ggb_image_labels)
    } else if (aa == "add_annotations") {
      oc$add_annotations(o2$ggb_annotations)
    } else if (aa == "add_region_labels") {
      oc$add_region_labels(o2$ggb_region_labels)
    } else if (aa == "set_target_resolution") {
      oc$ggb_target_resolution <- o2$ggb_target_resolution
    } else if (aa == "add_components") {
      oc$ggb_plot$components <- c(oc$ggb_plot$components, components)
    } else if (aa == "render") {
      # transform in to patchwork object, forwarding any arguments passed to render(...)
      render_args <- o2$ggb_render_args %||% list()
      oc <- do.call(oc$render, render_args)
    }
  }

  # Reusable fragments are copied by type above. Preserve their original interleaving.
  if (inherits(o2, "ggb") && is.null(o2$action)) {
    oc$ggb_draw_order <- c(o1$ggb_draw_order, o2$ggb_draw_order)
  }
  return(oc)
}
