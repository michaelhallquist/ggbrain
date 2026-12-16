is_mapped_contour <- function(layer) {
  inherits(layer, "ggbrain_layer_outline") && identical(layer$method, "contour") && !is.null(layer$mapping$colour)
}

outline_groups <- function(mapping, data) {
  if (!is.null(mapping$group)) return(rlang::eval_tidy(mapping$group, data))
  if (is.null(mapping$colour)) return(NULL)
  colour <- rlang::eval_tidy(mapping$colour, data)
  if (!is_discrete_colour(colour)) {
    stop("A continuous outline color requires an explicit aes(group = ...) mapping.", call. = FALSE)
  }
  colour
}

is_discrete_colour <- function(x) is.factor(x) || is.character(x) || is.logical(x)

outline_colours <- function(mapping, data) {
  vals <- rlang::eval_tidy(mapping$colour, data)
  if (!is.null(dim(vals)) || !(is.numeric(vals) || is_discrete_colour(vals)) ||
      !length(vals) %in% c(1L, nrow(data))) {
    stop("Mapped color must return a numeric, character, factor or logical vector with one value per pixel or one constant value.",
         call. = FALSE)
  }
  literal <- inherits(vals, "AsIs")
  # Literal factor levels are color names. Their integer codes index R's palette.
  if (literal && is.factor(vals)) vals <- as.character(vals)
  if (length(vals) == 1L) vals <- rep_len(vals, nrow(data))
  if (literal) I(vals) else vals
}

outline_mapped_values <- function(layer, data, strict = TRUE) {
  if (is.null(data) || !nrow(data)) return(NULL)
  keep <- !is.na(data$value)
  groups <- if (isTRUE(strict)) {
    outline_groups(layer$mapping, data)
  } else {
    tryCatch(outline_groups(layer$mapping, data), error = function(e) NULL)
  }
  if (!is.null(groups)) {
    groups <- rep_len(groups, nrow(data))
    keep <- keep & !is.na(groups)
  }
  # Evaluate in the same slice context used for drawing, then select visible rows.
  # A summary or rank in the mapping can depend on pixels outside the group.
  vals <- outline_colours(layer$mapping, data)
  unique(vals[keep & !is.na(vals)])
}

# Outline strokes are painted as tiles. Adapt a private copy of the scale,
# including the two component scales of a signed statistic.
outline_scale_aesthetic <- function(scale, aesthetic) {
  if (is.null(scale)) return(NULL)
  scale <- clone_fill_scale(scale)
  scale$aesthetics <- aesthetic
  if (inherits(scale, "ScaleBisided")) {
    scale$pos_scale$aesthetics <- aesthetic
    scale$neg_scale$aesthetics <- aesthetic
  }
  scale
}

# Draw discrete outline legend keys as hollow stroked squares instead of solid tiles.
outline_key_glyph <- function(alpha = NULL, linetype = NULL) {
  # An NA alpha leaves any opacity encoded in the scale's RGBA colour intact.
  default_alpha <- alpha %||% NA_real_
  default_linetype <- linetype %||% 1
  function(data, params, size) {
    # A later alpha scale can rename the blur aesthetic past show.legend's "alpha" exclusion.
    if (!is.null(data$ggbrain_opacity_fill)) return(ggplot2::draw_key_blank(data, params, size))
    col <- if (!is.null(data$fill) && !is.na(data$fill)) data$fill else data$colour %||% "black"
    alp <- data$alpha
    if (is.null(alp) || is.na(alp)) alp <- default_alpha
    lty <- data$linetype
    if (is.null(lty) || is.na(lty)) lty <- default_linetype
    key_dim <- if (length(size) && all(is.finite(size))) min(size) else 6
    lwd_mm <- min(1.0, key_dim / 5)
    grid::rectGrob(
      width = grid::unit(0.78, "npc"),
      height = grid::unit(0.78, "npc"),
      gp = grid::gpar(
        col = ggplot2::alpha(col, alp),
        fill = NA,
        lwd = lwd_mm * ggplot2::.pt,
        lty = lty,
        linejoin = "mitre"
      )
    )
  }
}

#' @title R6 class for a single layer of a ggbrain panel using outline geom
#' @details 
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at `geom_outline()`.
#' @importFrom checkmate assert_data_frame assert_class assert_numeric assert_logical
#' @importFrom Matrix sparseMatrix
#' @importFrom isoband isolines
#' @importFrom imager as.cimg erode_square isoblur boundary px.circle dilate
#' @return a `ggbrain_layer_outline` R6 class with fields related to a brain visual layer (relates to `geom_outline`)
#' @export
ggbrain_layer_outline <- R6::R6Class(
  classname = "ggbrain_layer_outline",
  inherit = ggbrain_layer,
  private = list(
    pvt_size = NULL,
    pvt_dil_ero = 0L, # number of pixels to dilate or erode outline
    pvt_method = "raster", # "raster" (pixel boundary tiles) or "contour" (marching-squares vector paths)
    pvt_linewidth = 0.5, # stroke width in mm for method = "contour"
    pvt_linetype = "solid", # stroke linetype for method = "contour"

    add_raster = function(gg, df, value_col, n_layers, raster_args, fill_scale = NULL) {
      if (!identical(private$pvt_method, "contour")) {
        return(super$add_raster(gg, df, value_col, n_layers, raster_args, fill_scale))
      }
      private$add_contour(gg, df, value_col, n_layers, raster_args, fill_scale)
    },

    add_contour = function(gg, df, value_col, n_layers, raster_args, fill_scale = NULL) {
      if (is.null(df) || nrow(df) == 0L) return(gg)
      df <- df[!is.na(df$value) & !is.na(df[[value_col]]), , drop = FALSE]
      if (nrow(df) == 0L) return(gg)

      path_args <- list(
        linewidth = private$pvt_linewidth,
        linetype = private$pvt_linetype,
        lineend = "round",
        linejoin = "round",
        na.rm = TRUE
      )
      if (!is.null(raster_args$alpha)) path_args$alpha <- raster_args$alpha

      if (!is.null(fill_scale)) {
        colour_scale <- outline_scale_aesthetic(fill_scale, "colour")
        has_colour_scale <- any(vapply(
          gg$scales$scales,
          function(s) "colour" %in% s$aesthetics,
          logical(1)
        ))
        has_colour_layer <- any(vapply(
          gg$layers,
          function(l) "colour" %in% names(l$mapping),
          logical(1)
        ))
        if (has_colour_scale || has_colour_layer) {
          gg <- gg + ggnewscale::new_scale_colour()
        }

        new_val <- paste0("value", n_layers + 1L)
        new_val <- make.unique(c(names(df), new_val))[ncol(df) + 1L]
        names(df)[match(value_col, names(df))] <- new_val

        path_args$data <- df
        path_args$mapping <- do.call(ggplot2::aes, list(
          x = rlang::sym("dim1"),
          y = rlang::sym("dim2"),
          group = rlang::sym(".ggbrain_contour_id"),
          colour = rlang::sym(new_val)
        ))
        path_args$key_glyph <- outline_key_glyph(private$pvt_alpha, linetype = private$pvt_linetype)
        # A length-one TRUE also opts into unrelated guides in ggplot2.
        # Only colour needs a key, even when ggnewscale renames it.
        path_args$show.legend <- c(colour = isTRUE(private$pvt_show_legend), group = FALSE)

        gg <- gg + do.call(ggplot2::geom_path, path_args) + colour_scale
        if (!isTRUE(private$pvt_show_legend)) {
          gg <- gg + ggplot2::guides(colour = "none")
        }
      } else {
        path_args$data <- df
        path_args$mapping <- do.call(ggplot2::aes, list(
          x = rlang::sym("dim1"),
          y = rlang::sym("dim2"),
          group = rlang::sym(".ggbrain_contour_id")
        ))
        path_args$colour <- private$pvt_fill
        path_args$show.legend <- FALSE

        gg <- gg + do.call(ggplot2::geom_path, path_args)
      }

      gg
    },

    map_colour = function(mapping, scale = if (!private$pvt_default_scale) private$pvt_fill_scale) {
      if (is.null(mapping$colour)) return(NULL)
      vals <- private$resolve_missing(outline_colours(mapping, private$pvt_data), scale)
      literal <- inherits(vals, "AsIs")
      if (literal && !is.null(scale)) {
        stop("Use either literal colors in I() or color_scale, not both.", call. = FALSE)
      }
      discrete <- literal || is_discrete_colour(vals)
      private$check_limit_type(private$pvt_limits, discrete)
      if (!is.null(scale) && discrete != inherits(scale, "ScaleDiscrete")) {
        stop("Mapped color and color_scale must both be continuous or both be discrete.", call. = FALSE)
      }
      vals
    },

    store_colour = function(vals) {
      private$pvt_data$.ggbrain_colour <- vals
      private$pvt_identity_fill <- inherits(vals, "AsIs")
      private$pvt_categorical_fill <- !private$pvt_identity_fill && is_discrete_colour(vals)
      super$validate_layer()
    },

    validate_layer = function() {
      private$store_colour(private$map_colour(private$pvt_mapping))
    },

    get_plot_data = function() {
      # Trace whole groups before the renderer splits a signed color scale.
      if (isTRUE(private$pvt_map_fill) && is.null(private$pvt_fill_scale)) private$set_default_scale()
      boundary <- private$slice_to_outline(private$pvt_data, private$pvt_blur_edge, private$pvt_dil_ero)
      result <- super$get_plot_data(boundary)
      if (isTRUE(result$bisided)) {
        # A panel can contain only one sign even when the shared scale spans both.
        result$df_neg <- result$df_neg[!is.na(result$df_neg[[result$vcol]]), , drop = FALSE]
        result$df_pos <- result$df_pos[!is.na(result$df_pos[[result$vcol]]), , drop = FALSE]
      }
      result
    },

    slice_to_outline = function(df, blur_sigma = 0.9, dil_ero = 0L) {
      if (is.null(df) || nrow(df) == 0L) return(df)
      max_dim1 <- max(df$dim1)
      max_dim2 <- max(df$dim2)
      mapping <- private$pvt_mapping
      # Re-evaluate on cleaned slice data so holes inherit their imputed parcel.
      if (!is.null(mapping$colour)) {
        df$.ggbrain_colour <- outline_colours(mapping, df)
      }
      groups <- outline_groups(mapping, df)
      keep <- !is.na(df$value)
      if (!is.null(groups)) {
        df$.ggbrain_group <- groups
        keep <- keep & !is.na(df$.ggbrain_group)
      }
      df <- df[keep, , drop = FALSE]
      if (!nrow(df)) return(df)
      if (is.null(groups)) {
        df_split <- list(df)
      } else {
        df_split <- split(df, df$.ggbrain_group, drop = TRUE)
      }

      base_alpha <- private$pvt_alpha %||% 1
      use_contour <- identical(private$pvt_method, "contour")
      df_melt <- dplyr::bind_rows(lapply(seq_along(df_split), function(group_idx) {
        dd <- df_split[[group_idx]]
        if (!is.null(mapping$colour)) {
          stroke <- unique(dd$.ggbrain_colour)
          if (length(stroke) != 1L) {
            stop("Outline group '", as.character(dd$.ggbrain_group[1L]),
                 "' has multiple color values on this slice. Map one color per group.", call. = FALSE)
          }
        }
        # convert to a 0/1 matrix where 1s denote present voxels
        slc_mat <- as.matrix(Matrix::sparseMatrix(i = dd$dim1, j = dd$dim2, x = 1, dims = c(max_dim1, max_dim2)))
        slc_img <- imager::as.cimg(slc_mat) # convert to cimg object

        # handle dilation and erosion
        if (dil_ero > 0L) {
          ker <- imager::px.circle(dil_ero) # circular kernel
          slc_img <- imager::dilate(slc_img, ker)
        } else if (dil_ero < 0L) {
          ker <- imager::px.circle(abs(dil_ero)) # circular kernel
          slc_img <- imager::erode(slc_img, ker)
        }

        # Cropping can leave a cluster flush against the panel edge or filling
        # the entire panel. Supply an exterior background for boundary tracing.
        padded <- matrix(0, max_dim1 + 2L, max_dim2 + 2L)
        rows <- seq_len(max_dim1) + 1L
        cols <- seq_len(max_dim2) + 1L
        padded[rows, cols] <- slc_img

        if (use_contour) {
          # isoband indexes rows by y. Invert the binary mask so that at
          # diagonal ties the foreground stays 4-connected in either orientation.
          # Padding puts the first pixel centre at (1, 1) and closes edge paths.
          iso <- isolines(
            x = seq_len(nrow(padded)) - 1,
            y = seq_len(ncol(padded)) - 1,
            z = t(1 - padded),
            levels = 0.5
          )[[1L]]
          ret <- data.frame(
            dim1 = iso$x,
            dim2 = iso$y,
            value = rep(1, length(iso$id)),
            .ggbrain_contour_id = paste0(group_idx, "_", iso$id, recycle0 = TRUE)
          )
        } else {
          b <- imager::boundary(imager::as.cimg(padded), depth = private$pvt_size)
          if (!is.null(blur_sigma)) {
            orig <- imager::as.cimg(b)
            res <- imager::isoblur(orig, sigma = blur_sigma)
            res[b] <- 1 # always keep original boundary as alpha 1.0 (don't blur in 0 pixels)
          } else {
            res <- imager::as.cimg(b) # just convert boundary into 1/0 image
          }

          # Apply the blur cutoff before scaling opacity. Only visible pixels
          # need coordinates and group metadata in the output data frame.
          mask <- as.matrix(res)[rows, cols, drop = FALSE]
          pixels <- which(mask >= 0.05)
          alpha <- mask[pixels] * base_alpha
          visible <- alpha >= 1e-6
          coords <- arrayInd(pixels[visible], dim(mask))
          alpha <- alpha[visible]
          ret <- data.frame(
            dim1 = as.numeric(coords[, 1L]),
            dim2 = as.numeric(coords[, 2L]),
            alpha = I(alpha),
            value = alpha
          )
        }
        if (!is.null(mapping$colour)) {
          strokes <- rep(stroke, nrow(ret))
          ret$.ggbrain_colour <- if (inherits(dd$.ggbrain_colour, "AsIs")) I(strokes) else strokes
        }
        if (!is.null(groups)) ret$.ggbrain_group <- rep(dd$.ggbrain_group[1L], nrow(ret))
        ret
      }))

      # handle alpha layering -- convert to an alpha mapping internally for antialiasing without erasing pvt_alpha
      if (!use_contour && !is.null(blur_sigma)) {
        private$pvt_alpha_column <- "alpha"
      } else {
        private$pvt_alpha_column <- NULL
      }

      attr(df_melt, "dim1") <- max_dim1
      attr(df_melt, "dim2") <- max_dim2

      return(df_melt)
    }
  ),
  active = list(
    #' @field mapping the ggplot2 aesthetic mapping between the data columns and the display
    #' @details Map group to a region identifier and color to its stroke color.
    mapping = function(value) {
      if (missing(value)) return(private$pvt_mapping)
      checkmate::assert_class(value, "uneval")
      unknown <- setdiff(names(value), c("group", "colour"))
      if (length(unknown)) stop("Unsupported outline aesthetic: ", paste(unknown, collapse = ", "),
                                ". Use aes(group = ..., color = ...).", call. = FALSE)
      if (is.null(value$colour) && !is.null(private$pvt_fill_scale) && !isTRUE(private$pvt_default_scale)) {
        stop("color_scale requires a mapping in aes(color = ...).", call. = FALSE)
      }
      # Evaluate the candidate before replacing a working mapping or scale.
      if (!self$is_empty()) vals <- private$map_colour(value)
      private$pvt_mapping <- value
      private$refresh_scale_name()
      private$pvt_fill_column <- if (!is.null(value$colour)) ".ggbrain_colour"
      if (!is.null(value$colour)) {
        private$pvt_fill <- NULL
        private$pvt_has_fill <- TRUE
        if (identical(private$pvt_method, "raster") && is.null(private$pvt_size)) private$pvt_size <- 1L
      } else {
        private$pvt_identity_fill <- FALSE
        if (isTRUE(private$pvt_default_scale)) {
          private$pvt_fill_scale <- NULL
          private$pvt_default_scale <- FALSE
          private$pvt_bisided <- FALSE
        }
        if (is.null(private$pvt_fill)) self$color <- "cyan"
      }
      if (!self$is_empty()) {
        private$store_colour(vals)
        private$set_default_scale()
      }
    },

    #' @field colour Alternate spelling of `color`.
    colour = function(value) {
      if (missing(value)) return(private$pvt_fill)
      checkmate::assert_string(value)
      if (!is.null(private$pvt_fill_scale) && !isTRUE(private$pvt_default_scale)) {
        stop("Supply either a fixed color or color_scale.", call. = FALSE)
      }
      private$pvt_fill <- value
      private$pvt_mapping$colour <- NULL
      private$pvt_map_fill <- FALSE
      private$pvt_categorical_fill <- FALSE
      private$pvt_identity_fill <- FALSE
      private$pvt_fill_column <- NULL
      if (isTRUE(private$pvt_default_scale)) {
        private$pvt_fill_scale <- NULL
        private$pvt_default_scale <- FALSE
        private$pvt_bisided <- FALSE
      }
      private$pvt_has_fill <- TRUE
      if (identical(private$pvt_method, "raster") && is.null(private$pvt_size)) private$pvt_size <- 1L
    },

    #' @field color Fixed stroke color.
    color = function(value) {
      if (missing(value)) return(self$colour)
      self$colour <- value
    },

    #' @field colour_scale Alternate spelling of `color_scale`.
    colour_scale = function(value) {
      if (missing(value)) {
        return(outline_scale_aesthetic(private$pvt_fill_scale, "colour"))
      }
      if (is.null(value)) {
        private$set_scale(NULL)
        private$pvt_bisided <- FALSE
        return(invisible(NULL))
      }
      if (!inherits(value, "Scale") || !"colour" %in% value$aesthetics) {
        stop("color_scale must be a ggplot2 scale_color_*() scale.", call. = FALSE)
      }
      if (is.null(private$pvt_mapping$colour)) {
        stop("color_scale requires a mapping in aes(color = ...).", call. = FALSE)
      }
      if (!self$is_empty()) vals <- private$map_colour(private$pvt_mapping, value)
      private$set_scale(outline_scale_aesthetic(value, "fill"))
      if (!self$is_empty()) private$store_colour(vals)
    },

    #' @field color_scale A ggplot2 color scale for the outline stroke.
    color_scale = function(value) {
      if (missing(value)) return(self$colour_scale)
      self$colour_scale <- value
    },

    #' @field size controls size of outline drawn around non-NA (valid) voxels
    size = function(value) {
      if (missing(value)) {
        private$pvt_size
      } else {
        checkmate::assert_integerish(value, len=1L, lower=1)
        private$pvt_size <- value
      }
    },
    
    #' @field dil_ero controls the number of pixels to dilate (> 0) or erode (< 0) the outline
    dil_ero = function(value) {
      if (missing(value)) {
        private$pvt_dil_ero
      } else {
        checkmate::assert_integerish(value, len=1L, lower = -1e3, upper = 1e3)
        private$pvt_dil_ero <- as.integer(value)
      }
    },

    #' @field method controls the outline algorithm: `"raster"` (pixel-aligned boundary tiles)
    #'   or `"contour"` (marching-squares vector paths via `isoband::isolines()`).
    method = function(value) {
      if (missing(value)) {
        private$pvt_method
      } else {
        checkmate::assert_choice(value, c("raster", "contour"))
        private$pvt_method <- value
        if (identical(value, "raster") && is.null(private$pvt_size)) {
          private$pvt_size <- 1L
        }
      }
    },

    #' @field linewidth stroke width in mm when `method = "contour"`.
    linewidth = function(value) {
      if (missing(value)) {
        private$pvt_linewidth
      } else {
        checkmate::assert_number(value, lower = 0, finite = TRUE)
        if (value <= 0) stop("linewidth must be strictly positive.", call. = FALSE)
        private$pvt_linewidth <- value
      }
    },

    #' @field linetype ggplot2 line type (e.g., `"solid"`, `"dashed"`, `"dotted"`) when `method = "contour"`.
    linetype = function(value) {
      if (missing(value)) {
        private$pvt_linetype
      } else {
        if (!((is.character(value) && length(value) == 1L && !is.na(value)) ||
              (is.numeric(value) && length(value) == 1L && is.finite(value) && value >= 0))) {
          stop("linetype must be a single ggplot2 line type string or non-negative integer.", call. = FALSE)
        }
        private$pvt_linetype <- value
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
    #' @param size controls the thickness of outlines in pixel units when `method = "raster"`
    #' @param blur_edge the standard deviation (sigma) of a Gaussian kernel applied to the edge of this layer to
    #'   smooth it when `method = "raster"`. This makes the layer less jagged in appearance and is akin to antialiasing.
    #' @param fill_holes the size of holes (in pixels) inside clusters to be filled by nearest neighbor imputation prior to display
    #' @param remove_specks the size of specks (in pixels) to be removed from each slice prior to display
    #' @param trim_threads the minimum number of neighboring pixels (including diagonals) that must be present to keep a pixel
    #' @param dil_ero the number of pixels to dilate (> 0) or erode (<0) the outline.
    #' @param method outline algorithm: `"raster"` (default) draws pixel-aligned boundary tiles,
    #'   whereas `"contour"` traces marching-squares vector paths via `isoband::isolines()`.
    #' @param linewidth stroke width in mm when `method = "contour"`. Default: 0.5.
    #' @param linetype line type when `method = "contour"`. Default: `"solid"`.
    #' @param data the data.frame containing image data for this layer. Must contain "dim1", "dim2",
    #'   and "value" as columns

    initialize = function(name = NULL, definition = NULL, limits = NULL, breaks = NULL,
      show_legend = TRUE, interpolate = NULL, unify_scales = TRUE, alpha = NULL, mapping = ggplot2::aes(),
      colour = NULL, colour_scale = NULL, size = NULL, blur_edge=NULL, fill_holes = NULL, remove_specks = NULL,
      trim_threads = NULL, dil_ero = NULL, data = NULL, color = NULL, color_scale = NULL,
      method = "raster", linewidth = NULL, linetype = NULL) {

      checkmate::assert_choice(method, c("raster", "contour"))
      if (identical(method, "contour")) {
        if (!is.null(size)) {
          stop("size (pixel width) applies only when method = 'raster'. For method = 'contour', use linewidth.",
               call. = FALSE)
        }
        if (!is.null(blur_edge)) {
          stop("blur_edge applies only when method = 'raster'; vector contours are anti-aliased natively.",
               call. = FALSE)
        }
      } else {
        if (!is.null(linewidth) || !is.null(linetype)) {
          stop("linewidth and linetype apply only when method = 'contour'. For method = 'raster', use size.",
               call. = FALSE)
        }
      }

      # common initialization steps
      super$initialize(
        name, definition, limits, breaks, show_legend, interpolate, unify_scales,
        alpha, blur_edge, fill_holes, remove_specks, trim_threads, data = NULL
      )

      self$method <- method
      if (!is.null(linewidth)) self$linewidth <- linewidth
      if (!is.null(linetype)) self$linetype <- linetype

      # outline-specific initialization
      if (!is.null(colour) && !is.null(color)) {
        stop("Supply either colour or color, not both.", call. = FALSE)
      }
      if (!is.null(colour_scale) && !is.null(color_scale)) {
        stop("Supply either colour_scale or color_scale, not both.", call. = FALSE)
      }
      colour <- colour %||% color
      colour_scale <- colour_scale %||% color_scale

      if (!is.null(colour) && !is.null(mapping$colour)) {
        stop("Choose either a fixed color or aes(color = ...).", call. = FALSE)
      }
      if (!is.null(colour) && !is.null(colour_scale)) {
        stop("Supply either a fixed color or color_scale.", call. = FALSE)
      }
      if (!is.null(colour)) self$colour <- colour
      if (!is.null(mapping)) self$mapping <- mapping
      if (!is.null(colour_scale)) self$colour_scale <- colour_scale
      if (!is.null(size)) self$size <- size

      if (!is.null(dil_ero)) self$dil_ero <- dil_ero

      # set default color of fixed outline if none provided
      if (isFALSE(private$pvt_has_fill) && is.null(self$mapping$colour)) {
        self$colour <- "cyan"
      }

      if (!is.null(data)) self$data <- data
    }
  )

)
