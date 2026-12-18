is_untyped_na <- function(x) is.logical(x) && all(is.na(x))

# ggnewscale renames the raster fill when another mapped layer follows it.
# Keep the opacity guide's swatch independent of that aesthetic until drawing.
draw_brain_key <- function(data, params, size) {
  if (!is.null(data$ggbrain_opacity_fill)) data$fill <- data$ggbrain_opacity_fill
  ggplot2::draw_key_polygon(data, params, size)
}

# Preserve explicit factor order, including levels absent from a slice.
shared_fill_levels <- function(values) {
  values <- Filter(Negate(is_untyped_na), values)
  if (!length(values)) return(character())
  if (all(vapply(values, is.factor, logical(1)))) {
    return(levels(unlist(values, use.names = FALSE)))
  }
  sort(unique(unlist(lapply(values, as.character), use.names = FALSE)))
}

#' @title R6 class for a single layer of a ggbrain panel using fill geom
#' @details 
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at `geom_brain()`.
#' @importFrom checkmate assert_data_frame assert_class assert_numeric assert_logical
#' @importFrom ggplot2 scale_fill_gradient scale_fill_distiller .pt aes
#' @importFrom rlang as_label
#' @return a `ggbrain_layer_brain` R6 class with fields related to a brain visual layer (relates to `geom_brain`)
#' @export
ggbrain_layer_brain <- R6::R6Class(
  classname = "ggbrain_layer_brain",
  inherit = ggbrain_layer,
  private = list(
    alpha_cutoff = NULL,
    pvt_alpha_scale = NULL,
    alpha_power = 2,
    pvt_default_fill = FALSE,
    threshold_opacity = function(statistic) {
      pmin(1, abs(statistic) / private$alpha_cutoff)^private$alpha_power
    },
    # Evaluate on the full display grid, then mask the background. Keep the
    # source columns intact for alpha, spatial cleanup and subsequent remapping.
    map_fill = function(data, expr) {
      if (is.null(expr)) return(NULL)
      values <- rlang::eval_tidy(expr, data)
      is_asis <- inherits(values, "AsIs")
      if (!is.null(dim(values)) || !(is.numeric(values) || is_discrete_colour(values)) ||
          !length(values) %in% c(1L, nrow(data))) {
        stop("Mapped fill must return a numeric, character, factor or logical vector with one value per pixel or one constant value.",
             call. = FALSE)
      }
      if (length(values) != nrow(data)) values <- rep(values, nrow(data))
      if (anyNA(data$value) && !identical(values, data$value)) values[is.na(data$value)] <- NA
      values <- private$resolve_missing(values)
      if (is_asis) values <- I(values)
      discrete <- is_asis || is_discrete_colour(values)
      private$check_limit_type(private$pvt_limits, discrete)
      if (!private$pvt_default_scale && !is.null(private$pvt_fill_scale) &&
          discrete != inherits(private$pvt_fill_scale, "ScaleDiscrete")) {
        stop("Mapped fill and fill_scale must both be continuous or both be discrete.", call. = FALSE)
      }
      values
    },
    store_fill = function(values) {
      is_asis <- inherits(values, "AsIs")
      expr <- rlang::get_expr(private$pvt_mapping$fill)
      column <- if (rlang::is_symbol(expr)) rlang::as_string(expr)
      # Raster drawing renames its fill column. Keep both coordinates available.
      if (!is.null(values) && (is.null(column) || column %in% c("dim1", "dim2") ||
                               !identical(values, private$pvt_data[[column]]))) {
        column <- ".ggbrain_fill"
        private$pvt_data[[column]] <- values
      }
      private$pvt_fill_column <- column
      private$pvt_identity_fill <- is_asis
      private$pvt_categorical_fill <- !is_asis && is_discrete_colour(values)
      super$validate_layer()
    },
    validate_layer = function() {
      private$store_fill(private$map_fill(private$pvt_data, private$pvt_mapping$fill))
    },
    voxel_alpha = function(data, expr, fill, scale = private$pvt_alpha_scale) {
      if (is.null(expr)) {
        statistic <- if (is.numeric(fill)) fill else data$value
      } else {
        statistic <- rlang::eval_tidy(expr, data)
      }
      if (!is.null(dim(statistic)) || !length(statistic) %in% c(1L, nrow(data))) {
        stop("Mapped alpha must have one value per pixel or one constant value")
      }
      if (!is.null(scale)) {
        if (is_untyped_na(statistic) && !scale$is_discrete()) statistic <- as.numeric(statistic)
        valid <- if (scale$is_discrete()) is_discrete_colour(statistic) else is.numeric(statistic)
        if (!valid || inherits(statistic, "AsIs")) {
          stop("Mapped alpha and alpha_scale must both be continuous or both be discrete. Use unwrapped values.",
               call. = FALSE)
        }
        # Keep the original units until the scale has seen all displayed slices.
        if (length(statistic) == 1L) statistic <- rep(statistic, nrow(data))
        return(statistic)
      }
      if (is_untyped_na(statistic)) statistic <- as.numeric(statistic)
      if (!is.numeric(statistic)) {
        stop("Mapped alpha must be numeric between 0 and 1, or supply a discrete alpha_scale such as scale_alpha_manual().",
             call. = FALSE)
      }
      statistic <- rep_len(statistic, nrow(data))
      if (!is.null(private$alpha_cutoff)) {
        return(private$threshold_opacity(statistic))
      }
      if (any(statistic < 0 | statistic > 1, na.rm = TRUE)) {
        stop("Mapped alpha must be between 0 and 1, or supply alpha_scale or alpha_cutoff for a statistic")
      }
      statistic
    },
    update_voxel_alpha = function() {
      if (!is.null(private$pvt_alpha_column)) {
        fill <- private$pvt_data[[private$pvt_fill_column %||% "value"]]
        private$pvt_data[[private$pvt_alpha_column]] <- private$voxel_alpha(private$pvt_data, private$pvt_mapping$alpha, fill)
      }
    }
  ),
  active = list(
    #' @field fill controls color of the filled in pixels for non-NA (valid) voxels. Note that this
    #'   \strong{sets} the fill color, while \code{aes(fill = <value>)} \strong{maps} the fill to a column
    #'   in the data, consistent with ggplot2 logic.
    fill = function(value) {
      if (missing(value)) {
        private$pvt_fill
      } else {
        checkmate::assert_string(value)
        if (!is.null(private$pvt_mapping$fill) && !isTRUE(private$pvt_default_fill)) {
          stop("Supply either a fixed fill or aes(fill = ...).", call. = FALSE)
        }
        if (!is.null(private$pvt_fill_scale) && !isTRUE(private$pvt_default_scale)) {
          stop("Supply either a fixed fill or fill_scale.", call. = FALSE)
        }
        private$pvt_fill <- value
        private$pvt_mapping$fill <- NULL
        private$pvt_default_fill <- FALSE
        private$pvt_has_fill <- TRUE
        private$pvt_map_fill <- FALSE
        private$pvt_categorical_fill <- FALSE
        private$pvt_identity_fill <- FALSE
        private$pvt_fill_column <- NULL
        if (isTRUE(private$pvt_default_scale)) {
          private$pvt_fill_scale <- NULL
          private$pvt_default_scale <- FALSE
          private$pvt_bisided <- FALSE
        }
        if (!self$is_empty()) private$validate_layer()
      }
    },

    #' @field default_fill read-only logical indicating whether the fill mapping was filled in by default
    default_fill = function(value) {
      if (missing(value)) private$pvt_default_fill
      else stop("Cannot set default_fill field", call. = FALSE)
    },

    #' @field alpha_scale Optional ggplot2 scale for the mapped opacity statistic.
    alpha_scale = function(value) {
      if (missing(value)) return(private$pvt_alpha_scale)
      if (!is.null(value)) {
        if (!inherits(value, "Scale") || !identical(value$aesthetics, "alpha")) {
          stop("alpha_scale must be a ggplot2 scale for alpha only.", call. = FALSE)
        }
        if (!is.null(private$alpha_cutoff)) stop("Choose alpha_scale or alpha_cutoff.", call. = FALSE)
        if (is.null(private$pvt_mapping$alpha)) stop("alpha_scale requires aes(alpha = ...).", call. = FALSE)
        value <- value$clone()
        if (value$is_discrete()) value$na.translate <- FALSE
      }
      if (!self$is_empty() && !is.null(private$pvt_mapping$alpha)) {
        private$pvt_data[[".ggbrain_alpha"]] <- private$voxel_alpha(
          private$pvt_data, private$pvt_mapping$alpha, NULL, scale = value
        )
      }
      private$pvt_alpha_scale <- value
    },

    #' @field mapping the ggplot2 aesthetic mapping between the data columns and the display
    #' @details Map `fill` and `alpha` to expressions evaluated on the displayed pixels of each slice.
    mapping = function(value) {
      if (missing(value)) return(private$pvt_mapping)
      if (!inherits(value, "uneval")) {
        stop("Supply a ggplot2 mapping such as aes(fill = value). Use name = to name the layer.", call. = FALSE)
      }
      unknown <- setdiff(names(value), c("fill", "alpha"))
      if (length(unknown)) {
        stop("Unsupported geom_brain aesthetic: ", paste(unknown, collapse = ", "),
             ". Use aes(fill = ..., alpha = ...). Use geom_outline() for outlines.", call. = FALSE)
      }
      if (!is.null(value$fill) && !is.null(private$pvt_fill)) {
        stop("Supply either a fixed fill or aes(fill = ...).", call. = FALSE)
      }
      if (is.null(value$alpha) && !is.null(private$pvt_alpha_scale)) {
        stop("alpha_scale requires aes(alpha = ...).", call. = FALSE)
      }
      mapped_alpha <- !is.null(value$alpha) || !is.null(private$alpha_cutoff)
      if (mapped_alpha && !is.null(private$pvt_alpha)) {
        stop("Choose fixed alpha or voxelwise opacity.", call. = FALSE)
      }
      default_fill <- is.null(value$fill) && is.null(private$pvt_fill)
      if (default_fill) {
        value$fill <- ggplot2::aes(fill = value)$fill
      }

      # Validate both results before replacing a working mapping.
      if (!self$is_empty()) {
        fill <- private$map_fill(private$pvt_data, value$fill)
        opacity <- if (mapped_alpha) private$voxel_alpha(private$pvt_data, value$alpha, fill)
      }
      private$pvt_mapping <- value
      private$pvt_default_fill <- default_fill
      private$refresh_scale_name()
      private$pvt_alpha_column <- if (mapped_alpha) ".ggbrain_alpha"
      if (!self$is_empty()) {
        private$store_fill(fill)
        private$pvt_data[[".ggbrain_alpha"]] <- opacity
        if (isTRUE(private$pvt_default_scale) || is.null(private$pvt_fill_scale)) {
          private$set_default_scale()
        }
      }
    }
  ),
  public = list(
    #' @description create a new ggbrain_layer object
    #' @param name the name of this layer, used for referencing in layer and panel modifications
    #' @param definition an optional character string defining the image or contrast that should be used
    #'   to lookup data from a ggbrain_slices object. This is mostly used internally by the ggbrain + syntax
    #'   to allow layers to be defined without data in advance of the plot.
    #' @param limits if provided, sets the upper and lower bounds on the scale
    #' @param breaks if provided, a function to draw the breaks on the color scale
    #' @param show_legend if TRUE, show the scale on the plot legend
    #' @param interpolate passes to geom_raster and controls whether the fill is interpolated over continuous space
    #' @param unify_scales if TRUE, when this layer is reused across panels, unify the scales to match
    #' @param alpha a number between 0 and 1 that sets the alpha transparency of this layer. Default: 1
    #' @param mapping An [ggplot2::aes()] mapping for fill and optional voxelwise alpha.
    #'   See [geom_brain()] for mapping columns, images and contrasts.
    #' @param alpha_scale Optional ggplot2 scale for `aes(alpha = ...)`. See [geom_brain()].
    #' @param alpha_cutoff Positive statistic magnitude at which opacity reaches 1.
    #' @param alpha_power Positive, finite exponent for the fade below `alpha_cutoff`.
    #'   The default is 2 (quadratic). See [geom_brain()] for the opacity formula.
    #' @param fill A character string indicating the color used to fill all non-NA pixels in this layer. This is used in
    #'   distinction to \code{aes(fill = <variable>)}.
    #' @param fill_scale a ggplot scale object used for mapping the value column as the fill color for the
    #'   layer.
    #' @param blur_edge retained for the common raster layer interface. Edge blurring is applied only by [geom_outline()].
    #' @param fill_holes the size of holes (in pixels) inside clusters to be filled by nearest neighbor imputation prior to display
    #' @param remove_specks the size of specks (in pixels) to be removed from each slice prior to display
    #' @param trim_threads the minimum number of neighboring pixels (including diagonals) that must be present to keep a pixel
    #' @param data the data.frame containing image data for this layer. Must contain "dim1", "dim2",
    #'   and "value" as columns
    initialize = function(name = NULL, definition = NULL, 
      limits = NULL, breaks = NULL, show_legend = TRUE, interpolate = NULL, unify_scales=TRUE, alpha = NULL,
      mapping = NULL, fill = NULL, fill_scale = NULL, blur_edge = NULL,
      fill_holes = NULL, remove_specks = NULL, trim_threads = NULL, data = NULL,
      alpha_cutoff = NULL, alpha_power = 2, alpha_scale = NULL) {
      checkmate::assert_number(alpha_cutoff, finite = TRUE, lower = 0, null.ok = TRUE)
      if (!is.null(alpha_cutoff) && alpha_cutoff == 0) stop("alpha_cutoff must be positive")
      private$alpha_cutoff <- alpha_cutoff
      checkmate::assert_number(alpha_power, finite = TRUE, lower = 0)
      if (alpha_power == 0) stop("alpha_power must be positive")
      if (is.null(alpha_cutoff) && alpha_power != 2) stop("Set alpha_cutoff to use a custom alpha_power")
      private$alpha_power <- alpha_power

      # common initialization steps
      super$initialize(
        name, definition, limits, breaks, show_legend, interpolate, unify_scales,
        alpha, blur_edge, fill_holes, remove_specks, trim_threads, data = NULL
      )

      # fill-specific initialization steps
      if (!is.null(fill)) self$fill <- fill # fixed fill
      self$mapping <- mapping %||% ggplot2::aes()
      if (!is.null(alpha_scale)) self$alpha_scale <- alpha_scale
      if (!is.null(fill_scale)) self$fill_scale <- fill_scale
      if (!is.null(data)) self$data <- data
    },

    #' @description Align a discrete fill with the levels used by other panels without repeating image cleanup.
    #' @param levels The ordered category names for the displayed slices. Use `NULL` for numeric
    #'   mappings that returned only untyped missing values on this slice.
    set_fill_levels = function(levels) {
      col <- private$pvt_fill_column
      values <- private$pvt_data[[col]]
      if (is.null(levels)) {
        if (!is.logical(values) || !all(is.na(values))) {
          stop("A shared fill scale requires the same type of mapping across slices.", call. = FALSE)
        }
        private$pvt_data[[col]] <- as.numeric(values)
        private$pvt_categorical_fill <- FALSE
        return(invisible(NULL))
      }
      private$pvt_data[[col]] <- factor(values, levels = levels, ordered = is.ordered(values))
      private$pvt_fill_scale$na.translate <- FALSE
      private$pvt_fill_scale$drop <- FALSE
    },

    #' @description Draw the fill and its layer-specific opacity key.
    #' @param base_gg The ggplot to which the layer is added.
    #' @param prepared Optional raster data returned by `prepare_data()`.
    #' @param guide_order Optional internal list of default legend order slots (`fill`, `neg`, `alpha`).
    add_to_gg = function(base_gg, prepared = NULL, guide_order = NULL) {
      if (is.null(private$pvt_alpha_column)) return(super$add_to_gg(base_gg, prepared, guide_order = guide_order))
      if (!is.null(base_gg$scales$get_scales("alpha"))) {
        base_gg <- base_gg + ggnewscale::new_scale("alpha")
      }
      gg <- super$add_to_gg(base_gg, prepared, guide_order = guide_order)
      cutoff <- private$alpha_cutoff
      breaks <- c(0, 0.5, 1)
      labels <- breaks
      expr <- private$pvt_mapping$alpha
      title <- if (!is.null(expr)) rlang::as_label(expr) else "Opacity"
      swatch_fill <- private$pvt_fill %||% "grey35"
      alpha_order <- if (is.null(guide_order)) length(gg$layers) else (guide_order$alpha %||% 0L)
      if (!is.null(private$pvt_alpha_scale)) {
        scale <- raster_alpha_scale(private$pvt_alpha_scale)
        if (is_waiver(scale$name)) scale$name <- title
        return(gg + alpha_guide(scale, self$show_legend, alpha_order, swatch_fill))
      }
      if (!is.null(cutoff)) {
        fcol <- private$pvt_fill_column
        source <- if (!is.null(expr)) {
          rlang::as_label(expr)
        } else if (!is.null(fcol) && !identical(fcol, "value") && !isTRUE(private$pvt_categorical_fill)) {
          rlang::as_label(private$pvt_mapping$fill)
        } else {
          self$definition
        }
        title <- paste0("|", source, "| (power ", format(private$alpha_power), ")")
        magnitudes <- c(0, cutoff / 2, cutoff)
        labels <- c("0", format(magnitudes[2L]), paste0("\u2265", format(cutoff)))
        breaks <- private$threshold_opacity(magnitudes)
      }
      scale <- ggplot2::scale_alpha_identity(name = title, limits = c(0, 1), breaks = breaks,
                                              labels = labels, guide = "legend")
      gg + alpha_guide(scale, self$show_legend, alpha_order, swatch_fill)
    }
  )
)
