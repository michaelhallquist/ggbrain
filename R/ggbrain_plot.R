# Resolve against the final, deduplicated montage. Subsetting a plot keeps
# the original display indices, so check bounds before intersecting selectors.
resolve_slice_target <- function(target, slice_df, nslices) {
  matched <- slice_df$slice_index
  if (!is.null(target$slice_index)) {
    indices <- checkmate::assert_integerish(
      target$slice_index, lower = 1L, upper = nslices, coerce = TRUE, .var.name = "slice_index"
    )
    matched <- intersect(matched, indices)
  }
  if (!is.null(target$plane)) {
    matched <- intersect(matched, slice_df$slice_index[slice_df$plane %in% target$plane])
  }
  if (!is.null(target$coord)) {
    matched <- intersect(matched, match_slice_coord_targets(slice_df, target$coord))
  }
  matched
}

# One step per graphical call. Indices refer to the separately prepared
# collections, so empty layers and multi-mark annotations keep their positions.
drawing_steps <- function(order, layers, annotations, labels) {
  types <- c("layer", "annotation", "label")
  counts <- c(length(layers), length(annotations), length(labels))
  if (is.null(order)) order <- rep(types, counts)
  if (!identical(tabulate(match(order, types), nbins = 3L), counts) || length(order) != sum(counts)) {
    stop("Drawing order does not match the supplied layers, annotations and labels.", call. = FALSE)
  }
  indices <- integer(length(order))
  for (i in seq_along(types)) indices[order == types[i]] <- seq_len(counts[i])
  lapply(seq_along(order), function(i) {
    step <- list(type = order[i], index = indices[i])
    if (step$type == "annotation") {
      fields <- names(annotations[[step$index]])
      step$geom <- if ("crosshair_params" %in% fields) {
        "annotate_crosshairs"
      } else if ("orientation_params" %in% fields) {
        "annotate_orientation"
      } else if ("coord_placement" %in% fields) {
        "annotate_coordinates"
      } else {
        "annotate_slice"
      }
    }
    step
  })
}

#' @title An R6 class for constructing a ggbrain plot from a ggbrain_slices object
#' @details 
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at `ggbrain()`.
#' @importFrom ggplot2 scale_fill_distiller ggplot
#' @importFrom dplyr if_else %>% bind_rows left_join mutate select
#' @importFrom patchwork wrap_plots plot_annotation plot_layout
#' @importFrom checkmate assert_integerish assert_class
#' @importFrom tidyr nest
#' @importFrom R6 R6Class
#' @return a `ggbrain_plot` R6 class containing fields related to a ggbrain plot object
#' @export
ggbrain_plot <- R6::R6Class(
  classname="ggbrain_plot",
  private = list(
    pvt_slices = NULL, # ggbrain_slices object with data that define plot
    pvt_layers = NULL, # list of ggbrain_layer objects
    pvt_ggbrain_panels = NULL,
    pvt_nslices = NULL,
    pvt_annotations = NULL, # list of annotations that are added to each panel -- should be one element per slice
    pvt_region_labels = NULL, # list of ggbrain_label objects that should be added to plot for labeling regions
    pvt_panel_settings = NULL, # list of user settings to be passed through to panels
    pvt_bg_color = "gray90", # overall background color of plot
    pvt_text_color = NULL, # overall text color of plot
    pvt_text_color_auto = TRUE, # track whether text color should follow background
    pvt_title = NULL,
    pvt_base_size = 14, # font size

    # compile all annotations into a slice-wise list that can be added to each panel
    compiled_annotations = function(slice_df) {
      if (is.null(private$pvt_annotations)) return(NULL) # nothing to add
      empty <- tibble::tibble(slice_index = integer(), annotation_index = integer(), annotate_settings = list())
      all_ann <- dplyr::bind_rows(lapply(seq_along(private$pvt_annotations), function(index) {
        adf <- private$pvt_annotations[[index]]
        stopifnot(inherits(adf, "data.frame")) # sanity check

        if ("slice_target" %in% names(adf)) {
          if (!nrow(adf)) return(empty)
          target <- adf$slice_target[[1L]]
          adf$slice_target <- NULL
          matched <- resolve_slice_target(target, slice_df, private$pvt_nslices)
          if (!length(matched)) return(empty)
          adf <- dplyr::bind_rows(lapply(matched, function(ss) {
            df_ss <- adf
            df_ss$slice_index <- ss
            df_ss
          }))
        } else if (!"slice_index" %in% names(adf)) {
          # replicate annotations settings for all slices if slice_index is absent -- assume that user wants it on all slices
          adf <- dplyr::bind_rows(lapply(seq_len(private$pvt_nslices), function(ss) {
            df_ss <- adf
            df_ss$slice_index <- ss
            return(df_ss)
          }))
        } else {
          adf$slice_index <- checkmate::assert_integerish(
            adf$slice_index, lower = 1L, upper = private$pvt_nslices, coerce = TRUE
          )
          # Apply each selected orientation rule to its whole plane for scale
          # training. Only the requested slices will actually draw the text.
          if ("orientation_params" %in% names(adf)) {
            selected <- slice_df$slice_index %in% adf$slice_index
            siblings <- slice_df$slice_index[!selected & slice_df$plane %in% slice_df$plane[selected]]
            if (length(siblings)) {
              padding <- adf[rep(1L, length(siblings)), , drop = FALSE]
              padding$slice_index <- siblings
              padding$orientation_padding <- TRUE
              adf <- dplyr::bind_rows(adf, padding)
            }
          }
        }

        # fill in coord_label from slice data
        if (rlang::has_name(adf, "label") && any(adf$label == ".coord_label")) {
          lab_df <- data.frame(slice_index = private$pvt_slices$slice_index, .coord_label = private$pvt_slices$coord_label)
          adf <- adf %>%
            dplyr::left_join(lab_df, by = "slice_index") %>%
            dplyr::mutate(label = if_else(label == ".coord_label", .coord_label, label)) %>% # selectively replace '.coord_label' with its value
            dplyr::select(-.coord_label)
        }

        # Always convert into a nested data.frame with slice_index as key and all other columns as a list. This allows for
        #   different data types across each element of the pvt_annotations list (e.g., x as character versus x as numeric).
        adf <- adf %>% tidyr::nest(annotate_settings=-slice_index)
        adf$annotation_index <- rep.int(index, nrow(adf))

        return(adf)
      }))

      # split by slice for adding to panels -- use .drop=FALSE and create a factor so that the list is always the length
      # of the number of slices, with empty elements for any panel that lacks annotation
      all_ann %>%
        mutate(slice_index = factor(slice_index, levels=seq_len(private$pvt_nslices))) %>%
        group_by(slice_index, .drop=FALSE) %>%
        group_split(.keep=FALSE)
    },

    # normalize layer input into a named list of ggbrain_layer objects
    normalize_layers = function(value, clone_existing = FALSE) {
      if (inherits(value, "ggbrain_layer")) {
        value <- list(value) # wrap as single element list
      }

      checkmate::assert_list(value, min.len = 1L)
      l_gg <- vapply(value, function(x) inherits(x, "ggbrain_layer"), logical(1L))
      l_li <- vapply(value, function(x) is.list(x) && !inherits(x, "ggbrain_layer"), logical(1L))
      if (!all(l_gg | l_li)) {
        stop("Cannot determine how to assign layers based on input.")
      }

      layer_objs <- lapply(seq_along(value), function(ii) {
        el <- value[[ii]]
        if (l_gg[ii]) {
          obj <- if (isTRUE(clone_existing)) el$clone(deep = TRUE) else el
        } else {
          spec <- el
          v_source <- spec$source
          spec$source <- NULL
          if (is.null(spec$definition) && !is.null(spec$name)) {
            spec$definition <- spec$name
          }
          obj <- do.call(ggbrain_layer_brain$new, spec)
          if (!is.null(v_source)) obj$source <- v_source
        }
        if (is.null(obj$source) && !is.null(obj$definition)) {
          obj$source <- contrast_split(obj$definition, no_name = obj$definition)$name
        }
        obj
      })

      l_names <- vapply(layer_objs, function(x) x$name, character(1L))
      if (any(duplicated(l_names))) {
        l_names <- make.unique(l_names)
        for (ii in seq_along(layer_objs)) {
          if (!identical(layer_objs[[ii]]$name, l_names[ii])) {
            layer_objs[[ii]]$.__enclos_env__$private$pvt_name <- l_names[ii]
          }
        }
      }
      names(layer_objs) <- l_names
      layer_objs
    }
  ),
  active = list(
    #' @field slices a ggbrain_slices object containing all slice data for this plot
    slices = function(value) {
      if (missing(value)) {
        return(private$pvt_slices)
      } else if (is.null(value)) {
        private$pvt_slices <- NULL
        private$pvt_nslices <- NULL
        private$pvt_ggbrain_panels <- NULL
      } else {
        checkmate::assert_class(value, "ggbrain_slices")
        private$pvt_slices <- value
        private$pvt_nslices <- length(value$slice_index)
      }
    },
    #' @field layers a list of ggbrain_layer objects for this plot. Note that in assignment, the
    #'   input can be a list of ggbrain_layer objects, or a list of lists where each inner element
    #'   specifies the settings for that layer. Example: `list(list(name='hello', fill_scale=scale_fill_distiller())`
    layers = function(value) {
      if (missing(value)) {
        private$pvt_layers
      } else {
        private$pvt_layers <- private$normalize_layers(value)
      }
    },

    #' @field annotations a list of annotations to be added to this plot
    annotations = function(value) {
      if (missing(value)) {
        return(private$pvt_annotations)
      } else {
        checkmate::assert_list(value, null.ok = TRUE)
        private$pvt_annotations <- value
      }
    },

    #' @field region_labels a list of region_labels to be added to this plot
    region_labels = function(value) {
      if (missing(value)) {
        return(private$pvt_region_labels)
      } else {
        checkmate::assert_list(value, null.ok=TRUE)
        private$pvt_region_labels <- value
      }
    },

    #' @field panel_settings a list of panel settings (aesthetics) to be added to this plot
    panel_settings = function(value) {
      if (missing(value)) {
        return(private$pvt_panel_settings)
      } else {
        checkmate::assert_list(value, null.ok = TRUE)
        private$pvt_panel_settings <- value
      }
    },

    #' @field title overall plot title, added to composite plot by \code{patchwork::plot_annotation()}
    title = function(value) {
      if (missing(value)) {
        return(private$pvt_title)
      } else if (is.null(value)) {
        return(invisible(NULL)) # do nothing
      } else {
        if (inherits(value, "expression")) {
          stopifnot(length(value) == 1L)
          private$pvt_title <- value
        } else {
          checkmate::assert_string(value)
          private$pvt_title <- value
        }
      }
    },

    #' @field bg_color background color of plot
    bg_color = function(value) {
      if (missing(value)) {
        return(private$pvt_bg_color)
      } else if (is.null(value)) {
        return(invisible(NULL)) # do nothing
      } else {
        checkmate::assert_string(value)
        private$pvt_bg_color <- value
        if (isTRUE(private$pvt_text_color_auto)) {
          private$pvt_text_color <- infer_text_color_from_bg(private$pvt_bg_color)
        }
      }
    },

    #' @field text_color the color of text use across panels (can be overridden by panel settings)
    text_color = function(value) {
      if (missing(value)) {
        return(private$pvt_text_color)
      } else if (is.null(value)) {
        private$pvt_text_color_auto <- TRUE
        private$pvt_text_color <- infer_text_color_from_bg(private$pvt_bg_color)
      } else {
        checkmate::assert_string(value)
        private$pvt_text_color_auto <- FALSE
        private$pvt_text_color <- value
      }
    },

    #' @field base_size the base size of text used in ggplot theming
    base_size = function(value) {
      if (missing(value)) {
        return(private$pvt_base_size)
      } else if (is.null(value)) {
        return(invisible(NULL)) # do nothing
      } else {
        checkmate::assert_number(value, lower=0)
        private$pvt_base_size <- value
      }
    }
  ),
  public=list(
    #' @field components Ordered themes, figure annotations and layout settings.
    components = list(),

    #' @description instantiate a new instance of a ggbrain_plot object
    #' @param title overall plot title
    #' @param bg_color background color of plot
    #' @param text_color text color of plot. If NULL, a contrasting color is chosen from the background.
    #' @param base_size base size of text used in ggplot theming
    #' @param slice_data a ggbrain_slices object generated by ggbrain_images$get_slices()
    initialize=function(title = NULL, bg_color = NULL, text_color = NULL, base_size = NULL, slice_data = NULL) {
      self$title <- title
      self$bg_color <- bg_color
      self$text_color <- text_color
      self$base_size <- base_size
      self$slices <- slice_data
    },

    #' @description adds one or more ggbrain_layer objects to this plot
    #' @param layers a list of ggbrain_layer objects (can also be a list that just specifies names, definitions, etc.)
    add_layers = function(layers = NULL) {
      if (!is.null(layers)) {
        new_layers <- private$normalize_layers(layers)
        private$pvt_layers <- private$normalize_layers(c(private$pvt_layers, new_layers))
      }
      return(self)
    },

    #' @description removes all existing layers from this ggbrain_plot object
    reset_layers = function() {
      private$pvt_layers <- NULL
    },

    #' @description generate the plot
    #' @param layers a list of layers to be displayed on each panel, the order of which yields the
    #'   bottom-to-top drawing order within ggplot2. Each element of \code{layers} should be a list
    #'   that follows the approximate structure of the ggbrain_layer class, minimally including
    #'   the layer \code{name}, which is used to lookup data of images or contrasts within the
    #'   slice_data object. If NULL, all layers in the slices object will be plotted. If only
    #'   a character string is passed, then those layers will be plotted with default scales.
    #' @param slice_indices An optional subset of slice indices to display from the stored slice data
    #' @param cluster_locations Function resolving a statistic and location to native voxels.
    #' @details In addition to \code{name}, the elements of a layer can include
    #'   \code{fill_scale} a ggplot2 scale object for coloring the layer. Should be a scale_fill_* object.
    #'   \code{limits} the numeric limits to use for the color scale of this layer
    #'   \code{breaks} the scale breaks to use for the color scale of this layer
    #'   \code{show_legend} if FALSE, the color scale will not appear in the legend
    generate_plot = function(layers=NULL, slice_indices=NULL, cluster_locations=NULL) {
      self$assemble_panels(self$prepare_panels(layers, slice_indices, cluster_locations))
    },

    #' @description Assemble resolved panel specifications into ggplot2 panels.
    #' @param panels A list of argument lists returned by `prepare_panels()`.
    assemble_panels = function(panels) {
      private$pvt_ggbrain_panels <- lapply(panels, function(panel) do.call(ggbrain_panel$new, panel))
      self
    },

    #' @description Resolve layer data, shared scales, and panel settings without drawing.
    #' @param layers Optional layer selection, as in `generate_plot()`.
    #' @param slice_indices Optional subset of slices in the stored data.
    #' @param cluster_locations Function resolving a statistic and location to native voxels.
    #' @param draw_order Optional sequence of component types from the specification.
    prepare_panels = function(layers = NULL, slice_indices = NULL, cluster_locations = NULL, draw_order = NULL) {
      possible_layer_names <- names(private$pvt_layers)
      if (is.null(layers)) {
        if (!is.null(private$pvt_layers)) {
          layers <- private$pvt_layers
        } else {
          stop("No layers specified and none are available in the $layers field. Cannot continue")
        }
      } else if (is.character(layers)) {
        if (!is.null(private$pvt_layers)) {
          checkmate::assert_subset(layers, possible_layer_names)
          layers <- private$pvt_layers[layers] # get relevant subset
        } else if (!is.null(private$pvt_slices) && length(private$pvt_slices$slice_data) > 0L) {
          avail_names <- names(private$pvt_slices$slice_data[[1L]])
          checkmate::assert_subset(layers, avail_names)
          layers <- private$normalize_layers(lapply(layers, function(nm) list(name = nm)))
        } else {
          stop("No layers or slice data available to resolve character layer names.")
        }
      } else if (inherits(layers, "ggbrain_layer") || is.list(layers)) {
        layers <- private$normalize_layers(layers, clone_existing = TRUE)
      } else {
        stop("Unclear layers input to generate_plot()")
      }

      checkmate::assert_list(layers)
      # Automatic scales and limits belong to this selection of slices.
      layers <- lapply(layers, function(layer) layer$clone(deep = TRUE))
      layer_sources <- sapply(layers, "[[", "source")

      # each slice forms a ggbrain_panel
      slice_df <- private$pvt_slices$as_tibble()

      # Compound logical contrasts retain numeric codes in value, but expose the
      # user-provided category names through a factor column. Use that column for
      # the default fill mapping while respecting any non-default user mapping.
      if (nrow(slice_df) > 0L) {
        first_slice <- slice_df$slice_data[[1L]]
        for (li in seq_along(layers)) {
          l_obj <- layers[[li]]
          source_data <- first_slice[[l_obj$source]]
          cat_col <- attr(source_data, "categorical_fill_column")

          if (is.null(l_obj$fill) &&
              isTRUE(l_obj$default_fill) &&
              checkmate::test_string(cat_col) &&
              cat_col %in% names(source_data)) {
            mapping <- l_obj$mapping
            mapping$fill <- ggplot2::aes(fill = !!rlang::sym(cat_col))$fill
            l_obj$mapping <- mapping
            l_obj$.__enclos_env__$private$pvt_default_fill <- TRUE
          }
        }
      }

      # each slice can have formatting settings for its panel
      panel_settings <- private$pvt_panel_settings

      if (!is.null(panel_settings) && length(panel_settings) != private$pvt_nslices) {
        stop(glue::glue("The length of the plot panel settings ({length(panel_settings)}) does not match the number of slices ({private$pvt_nslices})."))
      }

      if (!is.null(slice_indices)) {
        slice_indices <- checkmate::assert_integerish(
          slice_indices, lower = 1L, upper = private$pvt_nslices, any.missing = FALSE, coerce = TRUE
        )
        slice_df <- slice_df %>%
          dplyr::filter(slice_index %in% !!slice_indices)

        # Filtering preserves display order even when the requested indices are unsorted.
        panel_settings <- panel_settings[slice_df$slice_index]
      }

      # Compile a common drawing order and retain annotation indices after panel targeting.
      steps <- drawing_steps(draw_order, layers, private$pvt_annotations, private$pvt_region_labels)
      all_annotations <- private$compiled_annotations(slice_df)
      # Match each call once. Keep empty copies in the drawing sequence so
      # skipped layers retain their indices without evaluating their mappings.
      targets <- function(spec) {
        indices <- resolve_slice_target(spec$slice_target, slice_df, private$pvt_nslices)
        slice_df$slice_index %in% indices
      }
      layer_targets <- lapply(layers, targets)
      label_targets <- lapply(private$pvt_region_labels, targets)
      partial_layers <- !all(vapply(layer_targets, all, logical(1)))

      # Prepare each layer once. Train scales on exactly the pixels that will
      # be drawn, including expression results and any spatial cleanup.
      layers_by_slice <- lapply(seq_len(nrow(slice_df)), function(i) {
        comb_data <- slice_df$slice_data[[i]][layer_sources] # subset to only relevant data

        lapply(seq_along(layers), function(j) {
          l_obj <- layers[[j]]$clone(deep = TRUE)
          if (!layer_targets[[j]][i]) {
            l_obj$data <- NULL
            return(l_obj)
          }
          layer_data <- comb_data[[j]]

          # Fill and opacity can use unplotted images and named contrasts on the same display grid.
          slice_images <- slice_df$slice_data[[i]]
          sources <- pixel_sources(l_obj$mapping, names(slice_images))
          for (src in setdiff(sources, names(layer_data))) {
            image_data <- slice_images[[src]]
            pixels <- image_data[c("dim1", "dim2", "value")]
            raw_values <- attr(image_data, "opacity_values")
            if (!is.null(raw_values)) {
              pixels$value <- raw_values[cbind(pixels$dim1, pixels$dim2)]
            }
            names(pixels)[3L] <- src
            layer_data <- dplyr::left_join(layer_data, unique(pixels), by = c("dim1", "dim2"))
          }

          # Unmapped logical outlines trace only the voxels inside the mask.
          if (inherits(l_obj, "ggbrain_layer_outline") &&
              is.logical(layer_data$value) &&
              is.null(l_obj$mapping$colour) && is.null(l_obj$mapping$group)) {
            layer_data$value <- ifelse(!is.na(layer_data$value) & layer_data$value, 1, NA_real_)
          }

          l_obj$data <- layer_data
          if (isTRUE(l_obj$categorical_fill)) l_obj$fill_scale$na.translate <- FALSE
          l_obj
        })
      })

      for (j in seq_along(layers)) {
        layer <- layers[[j]]
        selected <- layer_targets[[j]]
        if (!any(selected)) next
        panels <- lapply(layers_by_slice[selected], "[[", j)
        if (!is.null(layer$alpha_scale)) {
          if (isTRUE(layer$unify_scales)) {
            train_alpha_scale(panels)
          } else {
            for (panel in panels) train_alpha_scale(list(panel))
          }
        }
        if (!isTRUE(layer$unify_scales)) next
        if (is.null(panels[[1L]]$fill_column)) next
        outline <- inherits(layer, "ggbrain_layer_outline")
        if (any(vapply(panels, function(p) isTRUE(p$identity_fill), logical(1)))) next
        by_slice <- lapply(panels, function(panel) {
          if (outline) return(outline_mapped_values(panel, panel$data))
          unique(panel$data[[panel$fill_column]])
        })

        # An empty first slice cannot determine the scale type for a montage.
        discrete <- all(vapply(panels, function(panel) panel$categorical_fill, logical(1)))
        if (!outline && discrete) {
          declared <- attr(slice_df$slice_data[[which(selected)[1L]]][[layer$source]], "categorical_fill_levels")
          if (is.null(declared) || !identical(panels[[1L]]$fill_column, "label")) {
            declared <- shared_fill_levels(by_slice)
          }
          for (panel in panels) panel$set_fill_levels(declared)
          next
        }
        if (outline && discrete) {
          scale <- layer$fill_scale %||% default_categorical_scale()
          scale$na.translate <- FALSE
          for (v in by_slice) scale$train(v)
          lims <- scale$get_limits()
          if (length(lims) > 0L) scale$limits <- lims
          scale$drop <- FALSE
          for (panel in panels) panel$fill_scale <- scale
          next
        }

        # ifelse() can return logical NA for an entire numeric slice.
        if (!outline) {
          for (panel in panels) {
            if (panel$categorical_fill) panel$set_fill_levels(NULL)
          }
        }
        values <- unlist(by_slice, use.names = FALSE)
        if (is.null(layer$fill_scale)) {
          layer$fill_scale <- if (identical(layer$definition, "underlay")) {
            scale_fill_gradient(low = "grey8", high = "grey92")
          } else {
            default_statistic_scale(values)
          }
        }
        scale <- layer$fill_scale
        if (isTRUE(layer$bisided)) {
          pos <- resolved_fill_limits(scale$pos_scale, values[which(values >= 0)])
          neg <- resolved_fill_limits(scale$neg_scale, values[which(values < 0)])
          for (panel in panels) {
            panel$fill_scale <- scale
            if (!is.null(pos)) panel$set_pos_limits(pos)
            if (!is.null(neg)) panel$set_neg_limits(neg)
          }
        } else {
          limits <- resolved_fill_limits(scale, values)
          for (panel in panels) {
            panel$fill_scale <- scale
            if (!is.null(limits)) panel$set_limits(limits, transformed = TRUE)
          }
        }
      }

      # Share the base theme within this render. Panel-specific styling is added separately.
      base_sizes <- vapply(seq_len(nrow(slice_df)), function(i) {
        panel_settings[[i]]$base_size %||% private$pvt_base_size
      }, numeric(1))
      theme_sizes <- unique(base_sizes)
      base_themes <- lapply(theme_sizes, ggplot2::theme_void)
      theme_indices <- match(base_sizes, theme_sizes)
      shared_themes <- lapply(
        Filter(function(x) inherits(x, c("theme", "ggbrain_slice_theme")), self$components),
        function(x) if (inherits(x, "ggbrain_slice_theme")) x$theme else x
      )

      # Resolve the region mappings once on each slice. All panels in a montage
      # use the same color for a given category or numeric value.
      labels_by_slice <- if (length(private$pvt_region_labels)) {
        lapply(seq_len(nrow(slice_df)), function(i) {
          lapply(seq_along(private$pvt_region_labels), function(j) {
            label <- private$pvt_region_labels[[j]]$clone(deep = TRUE)
            if (!label_targets[[j]][i]) {
              label$data <- NULL
              return(label)
            }
            label$data <- slice_df$slice_labels[[i]][[label$image]]
            label$region_map <- slice_df$slice_matrix[[i]][[label$image]]
            label
          })
        })
      }
      label_scale <- shared_region_scale(
        labels_by_slice, separate = any(vapply(layers, is_mapped_contour, logical(1)))
      )
      label_fill_scale <- shared_region_scale(labels_by_slice, aesthetic = "fill")

      # Use one order across panels, including layers absent from the first
      # slice. A layer that never matches has no guide to reserve.
      representatives <- function(objects, matches) {
        lapply(seq_along(matches), function(j) {
          if (any(matches[[j]])) objects[[which(matches[[j]])[1L]]][[j]]
        })
      }
      guide_plan <- plan_panel_guide_orders(
        representatives(layers_by_slice, layer_targets),
        representatives(labels_by_slice, label_targets), steps
      )

      lapply(seq_len(nrow(slice_df)), function(i) {
        slc_layers <- layers_by_slice[[i]]
        # panel settings i
        pan_i <- panel_settings[[i]]

        # use colors of overall plot if not specified
        if (is.null(pan_i$bg_color)) pan_i$bg_color <- private$pvt_bg_color
        if (is.null(pan_i$text_color)) {
          if (isTRUE(private$pvt_text_color_auto)) {
            pan_i$text_color <- infer_text_color_from_bg(pan_i$bg_color)
          } else {
            pan_i$text_color <- private$pvt_text_color
          }
        }

        # add crosshair and orientation annotations if requested
        slice_index <- slice_df$slice_index[i]
        selected <- all_annotations[[slice_index]]
        annotations <- vector("list", length(private$pvt_annotations))
        annotations[selected$annotation_index] <- lapply(selected$annotate_settings, function(ann_list) {
          if ("crosshair_params" %in% names(ann_list)) {
            has_ch <- which(!vapply(ann_list$crosshair_params, is.null, logical(1)))
            ch_ann <- NULL
            if (length(has_ch)) {
              ch_ann <- dplyr::bind_rows(lapply(has_ch, function(idx) {
                params <- ann_list$crosshair_params[[idx]]
                if (length(params) == 1L && is.null(names(params)) && is.list(params[[1]])) {
                  params <- params[[1]]
                }
                crosshair_annotations_for_slice(
                  slices_obj = private$pvt_slices,
                  slice_index = slice_index,
                  xyz = params$xyz,
                  color = params$color %||% pan_i$text_color,
                  linewidth = params$linewidth,
                  alpha = params$alpha,
                  linetype = params$linetype,
                  gap = params$gap %||% 6,
                  tol = params$tol,
                  extra = params$extra,
                  ijk = if (!is.null(params$stat)) {
                    if (!is.function(cluster_locations)) {
                      stop("Cluster crosshair annotations require resolved cluster statistics from ggbrain rendering.")
                    }
                    pts <- cluster_locations(params$stat, params$at)
                    if (!is.null(params$n) && is.finite(params$n)) utils::head(pts, params$n) else pts
                  }
                )
              }))
            }
            ann_list$crosshair_params <- NULL
            if (ncol(ann_list) == 0L) ann_list <- ann_list[0, , drop = FALSE]
            if (!is.null(ch_ann)) {
              ann_list <- dplyr::bind_rows(ann_list, ch_ann)
            }
          }

          if ("orientation_params" %in% names(ann_list)) {
            padding_only <- isTRUE(ann_list[["orientation_padding"]])
            ann_list$orientation_padding <- NULL
            has_ori <- which(!vapply(ann_list$orientation_params, is.null, logical(1)))
            ori_ann <- NULL
            `%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
            if (length(has_ori)) {
              ori_ann <- dplyr::bind_rows(lapply(has_ori, function(idx) {
                params <- ann_list$orientation_params[[idx]]
                if (length(params) == 1L && is.null(names(params)) && is.list(params[[1]])) {
                  params <- params[[1]] # unwrap nested list from tibble/list columns
                }
                args <- c(
                  list(
                    panel_index = slice_index,
                    slices_obj = private$pvt_slices,
                    size = params$size %||% 3,
                    color = params$color %||% pan_i$text_color,
                    offset = params$offset %||% 0,
                    show = params$show %||% "all",
                    bg_color = pan_i$bg_color,
                    plane = params$plane
                  ),
                  params$extra
                )
                do.call(orientation_annotations_for_slice, args)
              }))
            }
            ann_list$orientation_params <- NULL
            if (ncol(ann_list) == 0L) ann_list <- ann_list[0, , drop = FALSE]
            if (!is.null(ori_ann) && nrow(ori_ann) > 0L) {
              if (padding_only) return(tibble::tibble(geom = "blank", x = ori_ann$x, y = ori_ann$y))
              ann_list <- dplyr::bind_rows(ann_list, ori_ann)
            }
          }

          ann_list
        })

        list(
          layers = slc_layers,
          steps = steps,
          guide_plan = guide_plan,
          # Sparse outlines, fixed fills and translucent rasters omit NA pixels,
          # so keep the full display extent when a background only appears elsewhere.
          fallback_grid = if (partial_layers && !any(vapply(slc_layers, function(x) {
            inherits(x, "ggbrain_layer_brain") && !x$is_empty() &&
              !is.null(x$fill_column) && (is.null(x$alpha) || x$alpha >= 1)
          }, logical(1)))) slice_df$slice_data[[i]][[1L]][c("dim1", "dim2")],
          title = pan_i$title,
          subtitle = pan_i$subtitle,
          bg_color = pan_i$bg_color,
          text_color = pan_i$text_color,
          border_color = pan_i$border_color %||% panel_defaults$border_color,
          border_size = pan_i$border_size,
          xlab = pan_i$xlab,
          ylab = pan_i$ylab,
          shared_themes = shared_themes,
          theme_custom = pan_i$theme_custom,
          annotations = if (length(annotations)) annotations else NULL,
          region_labels = labels_by_slice[[i]],
          label_color_scale = label_scale,
          label_fill_scale = label_fill_scale,
          base_size = base_sizes[[i]],
          base_theme = base_themes[[theme_indices[[i]]]],
          clip = pan_i$clip %||% panel_defaults$clip,
          pixel_aspect = private$pvt_slices$slice_grid[[slice_index]]$pixel_aspect %||% 1
        )
      })
    },
    #' @description return a plot of all panels as a patchwork object
    #' @param guides Override [patchwork::plot_layout()] for this rendering.
    #'   The default collects duplicate legends unless the layout says otherwise.
    #' @param ... additional arguments. Not used currently
    plot = function(guides = NULL, ...) {
      checkmate::assert_choice(guides, c("collect", "keep", "auto"), null.ok = TRUE)

      pp <- patchwork::wrap_plots(lapply(private$pvt_ggbrain_panels, function(x) x$gg)) +
        patchwork::plot_layout(guides = "collect") +
        patchwork::plot_annotation(
          title = private$pvt_title,
          theme = theme(
            plot.background = ggplot2::element_rect(fill = private$pvt_bg_color, color = NA),
            text = ggplot2::element_text(color = private$pvt_text_color, size = private$pvt_base_size),
            plot.title = ggplot2::element_text(hjust = 0.5, vjust = 1, size = 1.4 * private$pvt_base_size),
            plot.subtitle = ggplot2::element_text(hjust = 0.5)
          )
        )

      pp <- apply_figure_components(pp, self$components, guides)
      attr(pp, "ggbrain_montage") <- TRUE
      pp <- prepare_composition_guides(pp)
      invisible(as_ggbrain_patchwork(pp))
    }
  )
)

#' S3 method to allow for plot() syntax with ggbrain_plot objects
#' @param x the \code{ggbrain_plot} object to be plotted
#' @param ... additional arguments passed to the plot method
#' @return The rendered \code{ggbrain_patchwork} object, invisibly.
#' @export
plot.ggbrain_plot <- function(x, ...) {
  p <- x$plot(...)
  if (!is.null(p)) plot(p, ...)
  invisible(p)
}
