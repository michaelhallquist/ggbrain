panel_defaults <- list(border_color = "gray60", clip = "off")

#' R6 class for a single panel of a ggbrain image
#' @details 
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at `slices()`.
#' @importFrom checkmate assert_class
#' @importFrom dplyr bind_rows
#' @importFrom rlang has_name
#' @importFrom ggplot2 coord_fixed theme theme_void element_blank element_rect element_text margin rel xlab ylab annotate
#' @importFrom grid unit
#' @return a `ggbrain_panel` R6 class with fields related to a panel on the `ggbrain` plot
#' @export
ggbrain_panel <- R6::R6Class(
  #classname = c("ggbrain_panel", "gg", "ggplot"),
  classname = "ggbrain_panel",
  private = list(
    ggobj = NULL,
    pvt_steps = NULL,
    pvt_fallback_grid = NULL,
    pvt_layer_objs = NULL, # list of layers
    pvt_title = NULL,
    pvt_subtitle = NULL,
    pvt_addl = list(), # any custom additional objects to add, as a list
    pvt_base_size = 14, # font size
    pvt_bg_color = "gray10", # nearly black
    pvt_text_color = NULL,
    pvt_border_color = panel_defaults$border_color, # default panel border color, if requested
    pvt_border_size = NULL, # no border
    pvt_xlab = NULL,
    pvt_ylab = NULL,
    pvt_theme_custom = NULL,
    pvt_default_theme = NULL,
    pvt_clip = panel_defaults$clip, # panel clipping mode for coord_fixed()
    pvt_annotations = NULL, # a data.frame of annotations to add to this panel
    pvt_region_labels = NULL,
    pvt_label_color_scale = NULL,
    pvt_label_fill_scale = NULL,

    # helper function to initialize default theme. needs to be executed after
    # private list is initialized to avoid failed cross-referencing
    set_default_theme = function(pixel_aspect, base_theme) {
      has_border <- ifelse(checkmate::test_number(private$pvt_border_size, lower = 0.001), TRUE, FALSE)
      border_color <- if (has_border) private$pvt_border_color else NA
      border_size <- if (has_border) private$pvt_border_size else NULL
      half_line <- private$pvt_base_size / 2
      private$pvt_default_theme <- list(
        base_theme %||% theme_void(base_size = private$pvt_base_size),
        coord_fixed(ratio = pixel_aspect, clip = private$pvt_clip),
        theme(
          strip.background = element_blank(),
          strip.text.x = element_blank(),
          plot.background = element_rect(
            fill = private$pvt_bg_color,
            color = border_color,
            linewidth = border_size
          ),
          plot.title = ggplot2::element_text(size = ggplot2::rel(1.1), hjust = 0.5, vjust = 1, margin = margin(t = half_line / 2, b = half_line / 2)),
          plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.9), hjust = 0.5, vjust = 1, margin = margin(t = 0, b = half_line / 2)),
          panel.background = element_rect(fill = private$pvt_bg_color, color = NA),
          text = element_text(color = private$pvt_text_color),
          legend.spacing.y = unit(0.1, "lines"),
          legend.position = "right",
          plot.margin = unit(c(0.0, 0.5, 0.0, 0.5), "lines") # space on L and R, but not T and B
        )
      )
    },
    generate_ggplot = function(prepared = NULL, guide_plan = NULL) {
      empty <- vapply(private$pvt_layer_objs, function(x) x$is_empty(), logical(1L))
      to_plot <- private$pvt_layer_objs[!empty]
      grid_df <- if (length(to_plot) > 0L) {
        to_plot[[1L]]$get_data()[, c("dim1", "dim2"), drop = FALSE]
      } else {
        private$pvt_fallback_grid %||% data.frame(dim1 = numeric(0), dim2 = numeric(0))
      }
      gg <- ggplot(data = grid_df, mapping = aes(x = dim1, y = dim2))

      # always start with default panel theme
      gg <- gg + private$pvt_default_theme + private$pvt_theme_custom

      title_labs <- list()
      if (!is.null(private$pvt_title)) title_labs$title <- private$pvt_title
      if (!is.null(private$pvt_subtitle)) title_labs$subtitle <- private$pvt_subtitle
      if (length(title_labs)) {
        gg <- gg + do.call(ggplot2::labs, title_labs)
      }

      if (!is.null(private$pvt_xlab)) {
        gg <- gg + theme(axis.title.x = element_text()) + xlab(private$pvt_xlab)
      }

      if (!is.null(private$pvt_ylab)) {
        gg <- gg + theme(axis.title.y = element_text()) + ylab(private$pvt_ylab)
      }

      gg <- gg + private$pvt_addl

      steps <- private$pvt_steps
      plan <- guide_plan %||% plan_panel_guide_orders(private$pvt_layer_objs, private$pvt_region_labels, steps)
      annotations <- private$prepare_annotations()

      # A mapped contour and a mapped label both use ggplot2's color
      # aesthetic. Track which scale is active as the drawing order changes.
      active <- NULL
      default_legend_shown <- FALSE
      default_fill_active <- FALSE
      default_fill_shown <- FALSE
      has_image <- FALSE
      for (step in steps) {
        j <- step$index
        if (step$type == "layer") {
          if (!empty[j]) {
            before <- length(gg$layers)
            layer <- private$pvt_layer_objs[[j]]
            gg <- layer$add_to_gg(gg, prepared[[j]], guide_order = plan$layers[[j]])
            if (length(gg$layers) > before) {
              has_image <- TRUE
              if (is_mapped_contour(layer)) {
                active <- "contour"
              } else if (!is.null(layer$fill_column)) {
                default_fill_active <- FALSE
              }
            }
          }
          next
        }
        if (step$type == "annotation") {
          if (length(annotations[[j]])) gg <- gg + annotations[[j]]
          next
        }

        label <- private$pvt_region_labels[[j]]
        shows_legend <- !isFALSE(label$show_legend) && !isFALSE(label$addl_args[["show.legend"]])
        apply_implicit_default_order <- FALSE
        if (length(label$mapped_colors)) {
          custom <- !is.null(label$color_scale)
          if (custom || !identical(active, "default")) {
            if (!is.null(active)) gg <- gg + ggnewscale::new_scale_color()
            if (!custom && !is.null(private$pvt_label_color_scale)) {
              scale <- private$pvt_label_color_scale
              if (inherits(scale, "Scale")) scale <- scale$clone()
              if (default_legend_shown) {
                if (inherits(scale, "Scale")) {
                  scale$guide <- "none"
                } else {
                  scale <- list(scale, ggplot2::guides(colour = "none"))
                }
              } else if (!is.null(plan$default_label)) {
                scale <- set_default_guide_order(scale, plan$default_label)
              }
              gg <- gg + scale
            }
            active <- if (custom) "custom" else "default"
          }
          if (!custom && is.null(private$pvt_label_color_scale) && !default_legend_shown &&
              !is.null(plan$default_label) && shows_legend &&
              !inherits(label$mapped_colors, "AsIs") && !is_untyped_na(label$mapped_colors)) {
            apply_implicit_default_order <- TRUE
          }
          if (!custom && shows_legend) {
            default_legend_shown <- TRUE
          }
        }
        # Raster fills and label backgrounds have independent domains. Resume
        # the shared label palette after an image or a custom label scale.
        if (length(label$mapped_fills)) {
          custom <- !is.null(label$fill_scale)
          if (custom || !default_fill_active) {
            if (!is.null(gg$scales$get_scales("fill"))) gg <- gg + ggnewscale::new_scale_fill()
            if (!custom && !is.null(private$pvt_label_fill_scale)) {
              scale <- private$pvt_label_fill_scale$clone()
              if (default_fill_shown) {
                scale$guide <- "none"
              } else {
                scale <- set_default_guide_order(scale, plan$default_label_fill)
              }
              gg <- gg + scale
            }
            default_fill_active <- !custom
          }
          if (!custom && shows_legend) default_fill_shown <- TRUE
        }
        gg <- label$add_to_gg(gg, guide_order = plan$labels[[j]], fill_guide_order = plan$label_fills[[j]])
        if (apply_implicit_default_order) {
          default_guide <- if (is_discrete_colour(label$mapped_colors)) {
            ggplot2::guide_legend(order = plan$default_label)
          } else {
            ggplot2::guide_colourbar(order = plan$default_label)
          }
          gg <- gg + ggplot2::guides(colour = default_guide)
        }
      }

      # A raster normally trains position scales out to the pixel edges.
      if (!is.null(private$pvt_fallback_grid) && nrow(private$pvt_fallback_grid) > 0L) {
        gg <- gg + ggplot2::expand_limits(x = range(private$pvt_fallback_grid$dim1) + c(-0.5, 0.5),
                                          y = range(private$pvt_fallback_grid$dim2) + c(-0.5, 0.5))
      } else if (!has_image && nrow(grid_df) > 0L) {
        gg <- gg + ggplot2::geom_blank()
      }
      if (length(plan$ranks)) gg$guides <- ranked_guides(gg$guides, plan$ranks)

      # A rendered montage can later inherit shared themes in a composition.
      # Retain the local override so it can still take precedence there.
      if (!is.null(private$pvt_theme_custom)) {
        attr(gg, "ggbrain_theme_custom") <- private$pvt_theme_custom
      }
      self$gg <- gg
    },

    # lookup annotation positions just before adding it to the ggplot object
    # this allows us to use the internal 'left', 'right' etc. naming
    prepare_annotations = function() {
      if (!any(lengths(private$pvt_annotations))) return(private$pvt_annotations)

      # data associated with this panel
      dat_list <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, self$get_data())
      if (!length(dat_list) && !is.null(private$pvt_fallback_grid)) dat_list <- list(private$pvt_fallback_grid)
      if (length(dat_list) == 0L) return(vector("list", length(private$pvt_annotations)))
      df <- bind_rows(lapply(dat_list, function(x) x[, c("dim1", "dim2"), drop = FALSE])) #just the dimensions are needed for position calculations

      quant <- function(x, p, na.rm=TRUE) {
        checkmate::assert_numeric(x)
        checkmate::assert_number(p)
        if (p >= 0 && p <= 1) {
          return(quantile(x, p, na.rm=na.rm))
        } else if (p < 0 && p >= -1) {
          rng <- range(x, na.rm = na.rm)
          return(rng[1L] - abs(p) * diff(rng)) # below minimum
        } else if (p > 1 && p <= 2) {
          rng <- range(x, na.rm = na.rm)
          return(rng[2L] + (p - 1) * diff(rng)) # above maximum
        } else {
          stop("Cannot interpret p")
        }
      }

      # helper subfunction to map user-friendly positions (e.g., 'left') to x or y coordinates (dim1, dim2)
      map_pos <- function(aes_name, vec, allow_oob = FALSE) {
        allow_oob <- rep_len(allow_oob, length(vec))
        sapply(seq_along(vec), function(i) {
          pos <- vec[[i]]
          oob_ok <- allow_oob[[i]]

          if (pos == "left") {
            stopifnot(grepl("^x", aes_name))
            pos <- quantile(df$dim1, 0, na.rm = TRUE)
          } else if (pos == "right") {
            stopifnot(grepl("^x", aes_name))
            pos <- quantile(df$dim1, 1, na.rm = TRUE)
          } else if (pos == "top") {
            stopifnot(grepl("^y", aes_name))
            pos <- quantile(df$dim2, 1, na.rm = TRUE)
          } else if (pos == "bottom") {
            stopifnot(grepl("^y", aes_name))
            pos <- quantile(df$dim2, 0, na.rm = TRUE)
          } else if (pos == "middle") {
            if (grepl("^x", aes_name)) {
              pos <- mean(range(df$dim1, na.rm = TRUE))
            } else if (grepl("^y", aes_name)) {
              pos <- mean(range(df$dim2, na.rm = TRUE))
            } else {
              stop(paste("aesthetic", aes_name, "is 'middle', but is not x* or y*"))
            }
          } else if (grepl("^q[-\\d\\.]+$", pos, perl=TRUE)) {
            qnum <- as.numeric(sub("^q", "", pos))
            if (is.na(qnum)) stop("Could not parse quantile specification: ", pos)
            # Bare q1 / q-1 are +/- 1%. Decimals q1.0 / q-1.0 are fractions of 1.
            if (pos %in% c("q1", "q-1") || qnum > 1 || qnum < -1) qnum <- qnum / 100
            if (grepl("^x", aes_name)) {
              pos <- quant(df$dim1, qnum, na.rm = TRUE)
            } else {
              pos <- quant(df$dim2, qnum, na.rm = TRUE)
            }
          } else if (is.numeric(pos)) {
            if (!isTRUE(oob_ok)) {
              if (grepl("^x", aes_name)) {
                if (!checkmate::test_number(pos, lower = min(df$dim1, na.rm=TRUE), upper=max(df$dim1, na.rm=TRUE))) {
                  stop("If using a number, x coordinate must be between: ", min(df$dim1, na.rm = TRUE), " and ", max(df$dim1, na.rm = TRUE))
                }
              } else {
                if (!checkmate::test_number(pos, lower = min(df$dim2, na.rm=TRUE), upper=max(df$dim2, na.rm=TRUE))) {
                  stop("If using a number, y coordinate must be between: ", min(df$dim2, na.rm = TRUE), " and ", max(df$dim2, na.rm = TRUE))
                }
              }
            }
          } else {
            stop(glue::glue("Cannot figure out how to map position {pos}"))
          }

          return(pos)
        })
      }

      # pvt_annotations is a list. Each element should be a tibble reflecting an annotate_slices operation.
      # Each row of the tibble is an annotation to add to the plot

      # Resolve each row separately so different kinds of annotations can share a panel.
      lapply(private$pvt_annotations, function(ann_df) {
        if (is.null(ann_df)) return(NULL)
        if (nrow(ann_df) && all(ann_df$geom == "blank")) {
          return(list(ggplot2::expand_limits(x = ann_df$x, y = ann_df$y)))
        }
        lapply(seq_len(nrow(ann_df)), function(i) {
          this_ann <- as.list(ann_df[i, , drop = FALSE])
          this_ann <- this_ann[!is.na(this_ann)] # remove any NA elements that occur from a bind_rows operation
          placement <- this_ann$coord_placement
          this_ann$coord_placement <- NULL

          if (identical(placement, "caption")) {
            return(private$coordinate_caption(this_ann))
          }

          x_edge <- this_ann[["x"]]
          y_edge <- this_ann[["y"]]
          aes_cols <- grep("^(x|y)", names(this_ann), value = TRUE)
          for (aa in aes_cols) {
            this_ann[[aa]] <- map_pos(aa, this_ann[[aa]], isTRUE(this_ann$allow_oob))
          }
          this_ann$allow_oob <- NULL
          if (is.null(this_ann$color) && is.null(this_ann$colour)) {
            this_ann$color <- private$pvt_text_color
          }

          if (identical(placement, "panel") && this_ann$geom %in% c("text", "label")) {
            return(private$padded_coordinate_label(this_ann, x_edge, y_edge, df))
          }

          if (identical(this_ann$geom, "outlined_crosshair")) this_ann$geom <- GeomOutlinedCrosshair
          do.call(ggplot2::annotate, this_ann)
        })
      })
    },

    coordinate_caption = function(annotation) {
      style <- list(
        colour = private$pvt_text_color,
        size = private$pvt_base_size * .7,
        hjust = 1,
        margin = margin(t = 3, r = 2, b = 2)
      )
      if (!is.null(annotation$size)) style$size <- annotation$size * ggplot2::.pt
      if (!is.null(annotation$color)) style$colour <- annotation$color
      if (!is.null(annotation$colour)) style$colour <- annotation$colour
      if (!is.null(annotation$fontface)) style$face <- annotation$fontface
      for (name in intersect(c("family", "hjust", "lineheight"), names(annotation))) {
        style[[name]] <- annotation[[name]]
      }
      list(
        ggplot2::labs(caption = annotation$label),
        theme(plot.caption.position = "panel", plot.caption = do.call(element_text, style))
      )
    },

    padded_coordinate_label = function(annotation, x_edge, y_edge, df) {
      if (isTRUE(x_edge %in% c("left", "right"))) {
        left <- x_edge == "left"
        inset <- 0.02 * diff(range(df$dim1, na.rm = TRUE))
        annotation$x <- annotation$x + if (left) inset else -inset
        if (is.null(annotation$hjust)) annotation$hjust <- if (left) 0 else 1
      }

      if (!isTRUE(y_edge %in% c("bottom", "top"))) return(do.call(ggplot2::annotate, annotation))

      bottom <- y_edge == "bottom"
      direction <- if (bottom) -1 else 1
      # Slice coordinates are pixel centres. Start the band beyond the half-pixel edge.
      image_edge <- annotation$y + direction * 0.5
      span <- diff(range(df$dim2, na.rm = TRUE)) + 1
      # Give larger text extra room, while keeping the band smaller than the image.
      size <- annotation[["size"]]
      size_unit <- annotation[["size.unit"]]
      if (is.numeric(size) && is.finite(size) && size > 0 && (is.null(size_unit) || size_unit == "mm")) {
        default_size <- private$pvt_base_size * .7 / ggplot2::.pt
        span <- span * max(1, min(2, size / default_size))
      }
      band <- 0.22 * span
      gap <- 0.03 * span
      if (is.null(annotation$vjust)) annotation$vjust <- if (bottom) 0 else 1
      vjust <- annotation$vjust
      # Keep numeric justification overrides and move the anchor within the band accordingly.
      band_position <- if (is.numeric(vjust) && vjust >= 0 && vjust <= 1) {
        if (bottom) 1 - vjust else vjust
      } else {
        0.5
      }
      annotation$y <- image_edge + direction * (gap + (band - 2 * gap) * band_position)
      list(
        ggplot2::expand_limits(y = image_edge + direction * band),
        do.call(ggplot2::annotate, annotation)
      )
    }
  ),
  public = list(
    #' @field gg The ggplot object that contains the panel
    gg = NULL, # ggplot object

    #' @description create a new ggbrain_panel object
    #' @param layers a list of ggbrain_layer objects to form the panel
    #' @param title a title for the panel added to the ggplot object using `ggplot2::labs()`
    #' @param subtitle an optional subtitle for the panel added to the ggplot object using `ggplot2::labs()`
    #' @param bg_color the color used for the background of the plot. Default: 'gray10' (nearly black)
    #' @param text_color the color used for text displayed on the plot. If NULL (default), a contrasting
    #'   color is chosen based on the panel background.
    #' @param border_color the color used for drawing a border around on the plot. Default: 'gray60'
    #'   (though borders are not drawn by default).
    #' @param border_size the size of the border line drawn around the panel. Default: NULL. If this value is
    #'   greater than zero, a border of this size and with color \code{border_color} will be drawn around the panel
    #' @param xlab The label to place on x axis. Default is NULL.
    #' @param ylab The label to place on y axis. Default is NULL.
    #' @param theme_custom Any custom theme() settings to be added to the plot
    #' @param base_size base font size used in ggplot theming for this panel. Default: 14.
    #' @param annotations a data.frame containing all annotations to be added to this plot. Each row is cleaned up
    #'   and passed to ggplot2::annotate()
    #' @param label_fill_scale Optional fill scale shared by boxed region labels across panels.
    #' @param label_color_scale Optional ggplot2 color scale shared by region labels across panels.
    #' @param region_labels a list of ggbrain_label objects with data for plotting region labels on this panel
    #' @param clip Controls whether panel drawing is clipped to the panel box (\code{"off"} or \code{"on"}).
    #'   Default: \code{"off"}, preventing orientation labels, repelled region labels, and out-of-bounds
    #'   annotations from being truncated without altering panel aspect ratios.
    #' @param pixel_aspect Physical height of a display pixel divided by its width.
    #' @param base_theme Optional base theme shared by panels with the same font size.
    #'   Defaults to \code{theme_void(base_size = base_size)}.
    #' @param shared_themes List of themes applied after panel defaults and before `theme_custom`.
    #' @param prepared Optional list of resolved raster data, one entry per layer.
    #' @param guide_plan Optional shared legend order for the montage.
    #' @param fallback_grid Display coordinates when targeted layers leave this slice without a full raster.
    #' @param steps Optional ordered references to the prepared components, supplied by ggbrain.
    initialize = function(
      layers = NULL, title = NULL, bg_color = NULL, text_color = NULL, border_color = NULL, border_size = NULL,
      xlab = NULL, ylab = NULL, theme_custom = NULL, annotations = NULL, region_labels = NULL, base_size = NULL,
      clip = NULL, pixel_aspect = 1, base_theme = NULL, label_color_scale = NULL, shared_themes = list(),
      subtitle = NULL, prepared = NULL, steps = NULL, guide_plan = NULL, fallback_grid = NULL,
      label_fill_scale = NULL
    ) {
      # convert singleton layer object into a list
      if (checkmate::test_class(layers, "ggbrain_layer")) {
        layers <- list(layers)
      }

      # enforce that layers is a named list of ggbrain_layer objects
      checkmate::assert_list(layers)
      sapply(layers, function(x) checkmate::assert_class(x, "ggbrain_layer"))
      layer_names <- sapply(layers, function(x) x$name)
      if (any(duplicated(layer_names))) {
        stop("Layer names must be unique but are: ", paste(layer_names, collapse=", "))
      } else {
        names(layers) <- layer_names # for easy referencing
      }

      private$pvt_layer_objs <- layers

      if (!is.null(title)) {
        checkmate::assert_string(title)
        private$pvt_title <- title
      }

      if (!is.null(subtitle)) {
        checkmate::assert_string(subtitle)
        private$pvt_subtitle <- subtitle
      }

      if (!is.null(bg_color)) {
        checkmate::assert_string(bg_color)
        private$pvt_bg_color <- bg_color
      }

      if (!is.null(text_color)) {
        checkmate::assert_string(text_color)
        private$pvt_text_color <- text_color
      }

      if (!is.null(border_color)) {
        checkmate::assert_string(border_color)
        private$pvt_border_color <- border_color
      }

      if (!is.null(border_size)) {
        checkmate::assert_number(border_size, lower = 0, na.ok=TRUE)
        private$pvt_border_size <- border_size
      }

      if (!is.null(xlab)) {
        checkmate::assert_string(xlab)
        private$pvt_xlab <- xlab
      }

      if (!is.null(ylab)) {
        checkmate::assert_string(ylab)
        private$pvt_ylab <- ylab
      }

      if (!is.null(theme_custom)) {
        checkmate::assert_class(theme_custom, "theme")
        private$pvt_theme_custom <- theme_custom
      }

      if (!is.null(base_size)) {
        checkmate::assert_number(base_size, lower = 0)
        private$pvt_base_size <- base_size
      }

      if (!is.null(clip)) {
        checkmate::assert_choice(clip, c("off", "on"))
        private$pvt_clip <- clip
      }

      if (is.null(private$pvt_text_color)) {
        private$pvt_text_color <- infer_text_color_from_bg(private$pvt_bg_color)
      }

      if (!is.null(annotations)) {
        # convert data.frame to single-element list
        if (checkmate::test_data_frame(annotations)) annotations <- list(annotations)

        # fill in defaults
        annotations <- lapply(annotations, function(aa) {
          if (is.null(aa) || (is.data.frame(aa) && !nrow(aa))) return(aa)
          if (!rlang::has_name(aa, "geom") || length(aa$geom) == 0L) aa$geom <- "text" # default to text labels
          aa$geom[is.na(aa$geom)] <- "text"
          if (length(aa$geom) > 0L && all(aa$geom == "text")) { # only add x, y, and size defaults for geom_text
            if (!rlang::has_name(aa, "x")) aa$x <- 0.5 # default center (annotation positions should really be setup by user)
            if (!rlang::has_name(aa, "y")) aa$y <- 0.5
            if (!rlang::has_name(aa, "size")) aa$size <- (private$pvt_base_size * .7) / ggplot2::.pt # default size of annotations
          }
          return(aa)
        })

        private$pvt_annotations <- annotations
      }

      private$pvt_label_color_scale <- label_color_scale
      private$pvt_label_fill_scale <- label_fill_scale
      if (!is.null(region_labels)) {
        checkmate::assert_list(region_labels)
        # populate default text color from panel (respecting British 'colour' spelling as well)
        region_labels <- lapply(region_labels, function(x) {
          if (is.null(x$mapping$colour) &&
              is.null(x$addl_args[["color"]]) && is.null(x$addl_args[["colour"]])) {
            x$addl_args$color <- private$pvt_text_color
          }
          return(x)
        })
        private$pvt_region_labels <- region_labels
      }

      private$pvt_steps <- steps %||% drawing_steps(NULL, layers, annotations, region_labels)

      # populate default theme object (propagates background and text color)
      checkmate::assert_number(pixel_aspect, lower = .Machine$double.xmin, finite = TRUE)
      private$set_default_theme(pixel_aspect, base_theme)
      private$pvt_default_theme <- c(private$pvt_default_theme, shared_themes)

      private$pvt_fallback_grid <- fallback_grid
      private$generate_ggplot(prepared, guide_plan)
    },

    #' @description Reset the scale limits for the specified layers
    #' @param layer_names not implemented yet
    reset_limits = function(layer_names) {

    },

    #' @description plot the panel
    #' @param use_global_limits Not implemented at present
    plot = function(use_global_limits = TRUE) {
      # add enforcement of limits
      plot(self$gg)
    },

    #' @description add one or more custom ggplot settings to the panel
    #' @param list_args A list containing elements to add to the ggplot object
    #' @details Note that passing in an expression such as theme_bw() + ggtitle("hello")
    #'   will not work because it creates an object that cannot be added sequentially to
    #'   the ggplot. As noted in ggplot2's documentation (https://ggplot2.tidyverse.org/reference/gg-add.html),
    #'   to programmatically add elements to a ggplot, pass in a list where each element is added sequentially
    add_to_gg = function(list_args) {
      checkmate::assert_list(list_args)

      # always append custom arguments
      private$pvt_addl <- c(private$pvt_addl, list_args)
      private$generate_ggplot() # regenerate the plot
      return(self)
    },

    #' @description adds a ggplot_layer object to the panel
    #' @param layer_obj a ggbrain_layer object to add to the panel
    add_layer = function(layer_obj) {
      checkmate::assert_class(layer_obj, "ggbrain_layer")
      lname <- layer_obj$name
      if (lname %in% names(private$pvt_layer_objs)) {
        stop("A layer of this name (", lname, ") already exists in the panel.")
      } else {
        private$pvt_layer_objs[[lname]] <- layer_obj
        private$pvt_steps <- c(private$pvt_steps, list(list(type = "layer", index = length(private$pvt_layer_objs))))
      }
      private$generate_ggplot()
    },

    #' @description removes one or more layers by name
    #' @param layer_names a character string of the layers to remove from the panel
    remove_layers = function(layer_names) {
      checkmate::assert_character(layer_names)
      nonexistent_layers <- setdiff(layer_names, names(private$pvt_layer_objs))
      if (length(nonexistent_layers) > 0L) {
        stop("The following layers were requested for removal, but do not exist in the object: ", paste(nonexistent_layers, collapse=", "))
      }
      to_keep <- setdiff(names(private$pvt_layer_objs), layer_names)
      keep <- match(to_keep, names(private$pvt_layer_objs))
      private$pvt_steps <- Filter(Negate(is.null), lapply(private$pvt_steps, function(step) {
        if (step$type != "layer") return(step)
        if (!step$index %in% keep) return(NULL)
        step$index <- match(step$index, keep)
        step
      }))
      private$pvt_layer_objs <- private$pvt_layer_objs[to_keep]
      private$generate_ggplot()
    },

    #' @description returns the data for all layers in the object
    get_data = function() {
      lapply(private$pvt_layer_objs, function(x) x$get_data(add_layer_name = TRUE))
    },

    #' @description returns the names of the layers in this panel, ordered from bottom to top
    get_layer_names = function() {
      names(private$pvt_layer_objs)
    },

    #' @description returns a list of ggbrain_layer objects that comprise this panel
    get_layers = function() {
      private$pvt_layer_objs
    },

    #' @description sets the order of layers from bottom to top based on the layer names provided
    #' @param ordered_names the names of the layers in the desired order from bottom to top. All layer names
    #'   must be provided, not just a subset
    set_layer_order = function(ordered_names=NULL) {
      checkmate::assert_character(ordered_names)
      unused_names <- setdiff(names(private$pvt_layer_objs), ordered_names)
      if (length(unused_names) > 0L) {
        stop("The following layers were not provided in the order: ", paste(unused_names, collapse=", "))
      }

      # reorder according to user specification
      private$pvt_layer_objs <- private$pvt_layer_objs[ordered_names]
      private$generate_ggplot() # regenerate object
    }

  )
)

#' S3 method to support adding ggbrain_panel objects to an existing ggplot object
#' @param object the \code{ggbrain_panel} object to be added to an existing ggplot
#' @param plot the ggplot object
#' @param object_name not used, but required by ggplot_add
#' @param ... additional arguments, not currently used
#' @return A modified \code{ggplot} object with the panel added.
#' @importFrom ggplot2 ggplot_add
#' @export
ggplot_add.ggbrain_panel <- function(object, plot, object_name, ...) {
  plot + object$gg
}

#' S3 method to allow for plot() syntax with ggbrain_panel objects
#' @param x the \code{ggbrain_panel} object to be plotted
#' @param ... additional argument passed to the plot method
#' @return Invisibly returns the plotted \code{ggplot} object.
#' @export
plot.ggbrain_panel <- function(x, ...) {
  x$plot()
}
