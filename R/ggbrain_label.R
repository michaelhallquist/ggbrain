#' R6 class for adding labels to a ggbrain_panel
#' @importFrom checkmate assert_class
#' @importFrom dplyr bind_rows
#' @importFrom ggrepel geom_text_repel geom_label_repel
#' @importFrom ggplot2 aes geom_text geom_label
#' @importFrom rlang sym
#' @importFrom R6 R6Class
#' @return a `ggbrain_label` R6 class containing fields related to ggbrain plot labels
#' @export
ggbrain_label <- R6::R6Class(
  classname = "ggbrain_label",
  private = list(
    deep_clone = function(name, value) {
      if (name %in% c("pvt_color_scale", "pvt_fill_scale") && inherits(value, "Scale")) return(value$clone())
      if (inherits(value, "R6")) return(value$clone(deep = TRUE))
      value
    },
    pvt_data = NULL, # data.frame containing label data with coordinates of label positions
    pvt_image = NULL, # placeholder for image that contains relevant slice data
    pvt_geom = NULL,
    pvt_avoid_leader_lines = FALSE,
    pvt_mapping = NULL,
    pvt_color_scale = NULL,
    pvt_fill_scale = NULL,
    pvt_show_legend = NULL,
    pvt_aesthetics = NULL,
    pvt_identity_color = FALSE,
    pvt_identity_fill = FALSE,
    pvt_min_px = 1L, # minimum number of pixels on a slice required to display a label

    map_data = function(df, mapping) {
      if (is.null(df) || is.null(mapping)) return(NULL)
      labels <- rlang::eval_tidy(mapping$label, df)
      if (is.null(labels)) stop("The label mapping must return a value for each region.", call. = FALSE)
      colors <- NULL
      if (!is.null(mapping$colour)) {
        colors <- rlang::eval_tidy(mapping$colour, df)
        if (is.null(colors)) stop("The color mapping must return a value for each region.", call. = FALSE)
        if (!is.null(private$pvt_color_scale) && inherits(colors, "AsIs")) {
          stop("Use either literal colors in I() or color_scale, not both.", call. = FALSE)
        }
      }
      fills <- NULL
      if (!is.null(mapping$fill)) {
        fills <- rlang::eval_tidy(mapping$fill, df)
        if (!is.null(dim(fills)) || !(is.numeric(fills) || is_discrete_colour(fills)) ||
            !length(fills) %in% c(1L, nrow(df))) {
          stop("The fill mapping must return one value per region or one constant value.", call. = FALSE)
        }
        if (!is.null(private$pvt_fill_scale) && inherits(fills, "AsIs")) {
          stop("Use either literal fills in I() or fill_scale.", call. = FALSE)
        }
      }
      tibble::tibble(
        label = labels,
        color = colors,
        fill = fills,
        has_label = !is.na(label) & nzchar(as.character(label)),
        .rows = nrow(df)
      )
    },

    visible_rows = function() {
      which(private$pvt_aesthetics$has_label & private$pvt_data$n >= self$min_px)
    }
  ),
  active = list(

    #' @field data a data.frame containing labels to be printed on the panel. Must contain dim1, dim2, n, and the columns used by the mapping.
    #'   The dim1 and dim2 columns control where the labels will appear on the panel
    data = function(value) {
      if (missing(value)) return(private$pvt_data)
      if (!is.null(value)) {
        checkmate::assert_data_frame(value)
        if (!all(c("dim1", "dim2", "n") %in% names(value))) stop("data must contain dim1, dim2, n")
      }
      private$pvt_aesthetics <- private$map_data(value, private$pvt_mapping)
      private$pvt_data <- value
    },

    #' @field image A character string specifying the image to which these labels pertain
    image = function(value) {
      if (missing(value)) {
        return(private$pvt_image)
      } else {
        if (inherits(value, "uneval")) {
          geom_name <- paste0("geom_region_", private$pvt_geom %||% "text")
          stop("The first argument to ", geom_name,
               '() must be an image name string, not aes(). Pass mapping as the second argument: ',
               geom_name, '("image", aes(...)).', call. = FALSE)
        }
        checkmate::assert_string(value, min.chars = 1L)
        private$pvt_image <- value
      }
    },

    #' @field mapping A ggplot2 aesthetic mapping for label text and optional text color and box fill.
    mapping = function(value) {
      if (missing(value)) return(private$pvt_mapping)
      if (!inherits(value, "uneval")) {
        stop("Supply a ggplot2 mapping such as aes(label = region).", call. = FALSE)
      }
      boxed <- private$pvt_geom %in% c("label", "label_repel")
      unknown <- setdiff(names(value), c("label", "colour", if (boxed) "fill"))
      if (length(unknown)) stop("Unsupported region label mapping: ", paste(unknown, collapse = ", "),
                                if (boxed) ". Use aes(label = ..., color = ..., fill = ...)." else
                                  ". Use aes(label = ..., color = ...).", call. = FALSE)
      if (!is.null(value$fill) && !is.null(self$addl_args[["fill"]])) {
        stop("Supply either a fixed fill or aes(fill = ...).", call. = FALSE)
      }
      if (is.null(value$fill) && !is.null(private$pvt_fill_scale)) {
        stop("fill_scale requires a mapping in aes(fill = ...).", call. = FALSE)
      }
      if (!is.null(value$colour) &&
          (!is.null(self$addl_args[["color"]]) || !is.null(self$addl_args[["colour"]]))) {
        stop("Supply either a fixed color or aes(color = ...).", call. = FALSE)
      }
      if (is.null(value$colour) && !is.null(private$pvt_color_scale)) {
        stop("color_scale requires a mapping in aes(color = ...).", call. = FALSE)
      }
      if (is.null(value$label)) value$label <- ggplot2::aes(label = !!rlang::sym("label"))$label
      private$pvt_aesthetics <- private$map_data(private$pvt_data, value)
      private$pvt_mapping <- value
    },

    #' @field color_scale Optional ggplot2 color scale for this layer.
    color_scale = function(value) {
      if (missing(value)) return(private$pvt_color_scale)
      if (!is.null(value)) {
        if (is.null(private$pvt_mapping$colour)) {
          stop("color_scale requires a mapping in aes(color = ...).", call. = FALSE)
        }
        if (!inherits(value, "Scale") || !"colour" %in% value$aesthetics ||
            inherits(value, "ScaleBisided")) {
          stop("color_scale must be a ggplot2 scale_color_*() scale for text. For signed values use scale_color_gradient2().",
               call. = FALSE)
        }
        if (inherits(private$pvt_aesthetics$color, "AsIs")) {
          stop("Use either literal colors in I() or color_scale, not both.", call. = FALSE)
        }
        value <- value$clone()
        value$aesthetics <- "colour"
      }
      private$pvt_color_scale <- value
    },

    #' @field fill_scale Optional ggplot2 fill scale for label backgrounds.
    fill_scale = function(value) {
      if (missing(value)) return(private$pvt_fill_scale)
      if (!is.null(value)) {
        if (!private$pvt_geom %in% c("label", "label_repel")) {
          stop("fill_scale is only available for boxed region labels.", call. = FALSE)
        }
        if (is.null(private$pvt_mapping$fill)) {
          stop("fill_scale requires a mapping in aes(fill = ...).", call. = FALSE)
        }
        if (!inherits(value, "Scale") || !"fill" %in% value$aesthetics || inherits(value, "ScaleBisided")) {
          stop("fill_scale must be a ggplot2 scale_fill_*() scale for labels. For signed values use scale_fill_gradient2().",
               call. = FALSE)
        }
        if (inherits(private$pvt_aesthetics$fill, "AsIs")) {
          stop("Use either literal fills in I() or fill_scale.", call. = FALSE)
        }
        value <- value$clone()
        value$aesthetics <- "fill"
      }
      private$pvt_fill_scale <- value
    },

    #' @field colour_scale Alternate spelling of `color_scale`.
    colour_scale = function(value) {
      if (missing(value)) return(self$color_scale)
      self$color_scale <- value
    },

    #' @field show_legend Whether the layer contributes to legends for mapped colors and fills.
    show_legend = function(value) {
      if (missing(value)) return(private$pvt_show_legend)
      checkmate::assert_flag(value, null.ok = TRUE, .var.name = "show_legend")
      if (!is.null(value) && !is.null(self$addl_args[["show.legend"]])) {
        stop("Supply only one of show_legend and show.legend.", call. = FALSE)
      }
      private$pvt_show_legend <- value
    },

    #' @field geom Type of region text or label.
    geom = function() private$pvt_geom,

    #' @field mapped_colors Color values of visible labels, used to share scales across slices.
    mapped_colors = function() {
      mapped <- private$pvt_aesthetics
      if (is.null(mapped[["color"]]) || inherits(mapped$color, "AsIs")) return(NULL)
      mapped$color[private$visible_rows()]
    },

    #' @field mapped_fills Background values of visible labels for scale training.
    mapped_fills = function() {
      fills <- private$pvt_aesthetics[["fill"]]
      if (is.null(fills) || inherits(fills, "AsIs")) return(NULL)
      fills[private$visible_rows()]
    },

    #' @field min_px A positive integer indicating the minimum number of pixels present on slice that will generate a label
    min_px = function(value) {
      if (missing(value)) {
        return(private$pvt_min_px)
      } else {
        checkmate::assert_integerish(value, lower=1L, len=1L)
        private$pvt_min_px <- as.integer(value)
      }
    }
  ),
  public = list(
    #' @field slice_target Slice selectors resolved against the displayed montage by [ggbrain()].
    slice_target = NULL,

    #' @field region_map Optional matrix of ROI values on the panel's display grid, used for repel placement.
    region_map = NULL,

    #' @field addl_args a named list of additional argument to be passed to geom_text/geom_label at render
    addl_args = NULL,

    #' @description create a new ggbrain_label object
    #' @param data a data.frame containing labels to be printed on the panel. Must contain dim1, dim2, n, and the columns used by the mapping.
    #'   The dim1 and dim2 columns control where the labels will appear on the panel
    #' @param geom The geom type to be plotted. One of text, label, text_repel, or label_repel.
    #' @param image A string specifying the image to which these labels pertain
    #' @param mapping A [ggplot2::aes()] mapping for label, optional text color and box fill.
    #' @param min_px the minimum number of pixels on a slice required to display label. Default: 1
    #' @param ... All other arguments that will be passed directly to geom_text or geom_label such as hjust, size, and color
    #' @param avoid_leader_lines Whether to check straight leader lines for obstruction when placing repelled labels.
    #' @param color_scale A ggplot2 color scale for mapped text colors.
    #' @param fill_scale A ggplot2 fill scale for mapped label backgrounds.
    #' @param show_legend Whether to include mapped colors and fills in the legend. Defaults to automatic.
    #' @param colour_scale Alternate spelling of `color_scale`.
    initialize = function(data = NULL, geom = "text", image = NULL, mapping = NULL, min_px = NULL, ...,
                          avoid_leader_lines = FALSE, color_scale = NULL, show_legend = NULL,
                          colour_scale = NULL, fill_scale = NULL) {
      checkmate::assert_flag(avoid_leader_lines)
      private$pvt_avoid_leader_lines <- avoid_leader_lines
      if (!is.null(color_scale) && !is.null(colour_scale)) {
        stop("Supply either colour_scale or color_scale, not both.", call. = FALSE)
      }
      color_scale <- colour_scale %||% color_scale
      self$addl_args <- list(...)
      if ("label_column" %in% names(self$addl_args)) {
        stop("The label_column argument was removed. Use aes(label = region).", call. = FALSE)
      }
      checkmate::assert_string(geom)
      checkmate::assert_subset(geom, c("text", "label", "text_repel", "label_repel"))
      private$pvt_geom <- geom
      if (!is.null(image)) self$image <- image
      self$mapping <- mapping %||% ggplot2::aes()
      self$color_scale <- color_scale
      self$fill_scale <- fill_scale
      self$show_legend <- show_legend
      self$data <- data
      if (!is.null(min_px)) self$min_px <- min_px
    },

    #' @description Return visible regions and evaluated mappings before text placement.
    get_data = function() {
      if (is.null(private$pvt_data)) return(data.frame())
      rows <- private$visible_rows()
      df <- private$pvt_data[rows, , drop = FALSE]
      df$.ggbrain_label <- private$pvt_aesthetics$label[rows]
      if (!is.null(self$mapping$colour)) df$.ggbrain_color <- private$pvt_aesthetics$color[rows]
      if (!is.null(self$mapping$fill)) df$.ggbrain_fill <- private$pvt_aesthetics$fill[rows]
      df
    },

    #' @description add this text layer to an existing ggplot object
    #' @param base_gg the ggplot object to which we add the layer
    #' @param guide_order Optional internal default legend order slot for a custom `color_scale`.
    #' @param fill_guide_order Optional internal legend order for a custom `fill_scale`.
    add_to_gg = function(base_gg, guide_order = NULL, fill_guide_order = NULL) {
      # if no data are provided, then there is nothing to label
      if (is.null(private$pvt_data)) return(base_gg)
      checkmate::assert_class(base_gg, "gg")

      df <- self$get_data()
      if (!nrow(df)) return(base_gg)
      args <- self$addl_args
      mapping <- ggplot2::aes(x = !!rlang::sym("dim1"), y = !!rlang::sym("dim2"),
                              label = !!rlang::sym(".ggbrain_label"))
      # Explicitly request complete keys for mapped aesthetics only. A bare
      # TRUE would also add label glyphs to unrelated image and outline keys.
      scaled <- c(colour = length(self$mapped_colors) > 0L, fill = length(self$mapped_fills) > 0L)
      if (any(scaled) && is.null(args[["show.legend"]])) {
        args[["show.legend"]] <- if (isFALSE(self$show_legend)) FALSE else scaled
      }
      titles <- list()
      for (aes_name in c("colour", "fill")) {
        expr <- self$mapping[[aes_name]]
        if (is.null(expr)) next
        column <- if (aes_name == "colour") ".ggbrain_color" else ".ggbrain_fill"
        if (scaled[[aes_name]]) {
          scale <- if (aes_name == "colour") self$color_scale else self$fill_scale
          order <- if (aes_name == "colour") guide_order else fill_guide_order
          if (!is.null(scale)) {
            scale <- scale$clone()
            if (isFALSE(args[["show.legend"]])) {
              scale$guide <- "none"
            } else {
              scale <- set_default_guide_order(scale, order)
            }
            base_gg <- base_gg + scale
          }
          # A slice returning only logical NA can share a numeric domain.
          if (is_untyped_na(df[[column]]) &&
              inherits(base_gg$scales$get_scales(aes_name), "ScaleContinuous")) {
            df[[column]] <- as.numeric(df[[column]])
          }
          titles[[aes_name]] <- rlang::as_label(expr)
        }
        mapping[[aes_name]] <- ggplot2::aes(value = !!rlang::sym(column))$value
      }
      args$na.rm <- TRUE
      if (private$pvt_geom %in% c("text_repel", "label_repel") &&
          is.matrix(self$region_map) && "value" %in% names(df) &&
          !any(c("position", "nudge_x", "nudge_y", "stat") %in% names(args))) {
        # Even small named regions are obstacles for the repelled text.
        values <- private$pvt_data$value[private$pvt_aesthetics$has_label]
        placement <- region_repel_positions(df, ".ggbrain_label", self$region_map, values, args,
                                            private$pvt_avoid_leader_lines)
        args$nudge_x <- placement$x - placement$anchor_x
        args$nudge_y <- placement$y - placement$anchor_y
        df$dim1 <- placement$anchor_x
        df$dim2 <- placement$anchor_y
      }
      
      geom <- do.call(paste0("geom_", private$pvt_geom), c(list(data = df, mapping = mapping), args))
      if (length(titles)) geom <- list(geom, do.call(ggplot2::labs, titles))
      base_gg + geom
    }
  )
)

# Train on visible regions across the requested slices. Explicit scales belong
# to one layer. Default scales share a domain within each aesthetic.
shared_region_scale <- function(labels_by_slice, separate = FALSE, aesthetic = "color") {
  scale_field <- paste0(aesthetic, "_scale")
  identity_field <- paste0("pvt_identity_", aesthetic)
  if (!length(labels_by_slice)) return(NULL)
  if (aesthetic == "fill" && !any(vapply(labels_by_slice[[1L]], function(x) !is.null(x$mapping$fill), logical(1)))) {
    return(NULL)
  }
  for (i in seq_along(labels_by_slice[[1L]])) {
    layers <- lapply(labels_by_slice, "[[", i)
    is_lit <- any(vapply(
      layers,
      function(l) inherits(l$.__enclos_env__$private$pvt_aesthetics[[aesthetic]], "AsIs"),
      logical(1)
    ))
    if (is_lit) {
      for (layer in layers) layer$.__enclos_env__$private[[identity_field]] <- TRUE
    }
  }
  custom <- vapply(labels_by_slice[[1L]], function(label) !is.null(label[[scale_field]]), logical(1))
  # Only the per-render copies receive resolved limits. Keep the original
  # layer specifications reusable for other slice selections.
  for (i in which(custom)) {
    layers <- lapply(labels_by_slice, "[[", i)
    trained <- train_region_scale(layers, layers[[1L]][[scale_field]], aesthetic)
    if (!is.null(trained)) {
      for (layer in layers) layer[[scale_field]] <- trained
    }
  }
  # Fills always need an explicit scale to isolate them from raster layers.
  # Even a single slice needs an explicit text scale when a later contour
  # must start its own color scale, or another label must reuse this domain.
  if (aesthetic == "color" && length(labels_by_slice) < 2L && !any(custom) && !separate) return(NULL)
  defaults <- lapply(labels_by_slice, "[", !custom)
  defaults <- unlist(defaults, recursive = FALSE, use.names = FALSE)
  scale <- train_region_scale(defaults, aesthetic = aesthetic)
  if (separate && is.null(scale) && any(vapply(defaults, function(x) length(x$mapped_colors) > 0L, logical(1)))) {
    # Numeric colors can all be missing on this slice.
    scale <- ggplot2::scale_color_continuous()
  }
  scale
}

train_region_scale <- function(layers, scale = NULL, aesthetic = "color") {
  fill <- aesthetic == "fill"
  inputs <- Filter(length, lapply(layers, function(label) {
    if (fill) label$mapped_fills else label$mapped_colors
  }))
  if (!length(inputs)) return(NULL)
  # ifelse() can return logical NA on a slice of an otherwise numeric mapping.
  typed <- Filter(Negate(is_untyped_na), inputs)
  if (length(typed)) inputs <- typed
  discrete <- vapply(inputs, is_discrete_colour, logical(1))
  if (is.null(scale)) {
    if (any(discrete) && !all(discrete)) {
      stop("Region labels sharing a ", aesthetic, " scale must all use discrete or all use continuous values.", call. = FALSE)
    }
    if (!any(discrete) && !fill) {
      values <- do.call(c, inputs)
      values <- values[is.finite(values)]
      if (length(values)) return(ggplot2::lims(colour = range(values)))
      return(NULL)
    }
    scale <- if (!any(discrete)) {
      ggplot2::scale_fill_continuous()
    } else if (any(vapply(inputs, is.ordered, logical(1)))) {
      if (fill) ggplot2::scale_fill_ordinal() else ggplot2::scale_color_ordinal()
    } else {
      if (fill) ggplot2::scale_fill_discrete() else ggplot2::scale_color_discrete()
    }
  } else {
    scale <- scale$clone()
    if (length(typed) && any(discrete != scale$is_discrete())) {
      stop("Mapped region ", aesthetic, "s and ", aesthetic,
           "_scale must both be discrete or both be continuous.", call. = FALSE)
    }
  }

  train_mapped_scale(scale, inputs)
}

#' S3 method to support adding ggbrain_label objects to an existing ggplot object
#' @param object the \code{ggbrain_label} object to be added to an existing ggplot
#' @param plot the ggplot object
#' @param object_name not used, but required by ggplot_add
#' @param ... additional arguments, not currently used
#' @return A modified \code{ggplot} object with the label layer added.
#' @importFrom ggplot2 ggplot_add
#' @export
ggplot_add.ggbrain_label <- function(object, plot, object_name, ...) {
  object$add_to_gg(plot) # adds the layer to the extant plot
}
