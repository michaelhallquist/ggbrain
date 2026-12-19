# GeomRaster infers spacing again at draw time. Preserve NA fills through
# handle_na() so the raster grob retains transparent gaps between pixels.
raster_grid_geom <- function(geom) {
  ggplot2::ggproto(NULL, geom, non_missing_aes = setdiff(geom$non_missing_aes, "fill"))
}

continuous_fill_limits <- function(scale, values) {
  if (!is.null(scale)) values <- scale$transform(values)
  values <- values[is.finite(values)]
  if (length(values)) range(values)
}

# Match ggplot2's ScaleBinned expansion when a domain collapses to one value.
expand_binned_zero_range <- function(scale, limits) {
  if (!inherits(scale, "ScaleBinned") || length(limits) != 2L || anyNA(limits) ||
      !isTRUE(diff(limits) == 0)) {
    return(limits)
  }
  data_lim <- scale$trans$inverse(limits)
  tlim <- suppressWarnings(scale$transform(data_lim + c(-0.05, 0.05)))
  limits[is.finite(tlim)] <- tlim[is.finite(tlim)]
  if (length(limits) == 2L && !anyNA(limits) && limits[1L] > limits[2L]) {
    rev(limits)
  } else {
    limits
  }
}

# Resolve ggplot2's automatic endpoints and limit functions on the selected data.
resolved_fill_limits <- function(scale, values) {
  limits <- scale$limits
  if (is.numeric(limits) && !anyNA(limits)) return(expand_binned_zero_range(scale, limits))
  trained <- continuous_fill_limits(scale, values)
  if (is.null(trained)) return(NULL)
  if (is.null(limits)) return(expand_binned_zero_range(scale, trained))

  # Lower and upper bounds describe data values even when the transform is decreasing.
  data_range <- sort(scale$trans$inverse(trained))
  bounds <- if (is.function(limits)) limits(data_range) else scale$trans$inverse(limits)
  automatic <- is.na(bounds)
  bounds[automatic] <- data_range[automatic]
  expand_binned_zero_range(scale, transform_scale_limits(scale, bounds))
}

# Resolve domains on a private scale for mapped region colors or raster alpha.
train_mapped_scale <- function(scale, inputs) {
  if (!scale$is_discrete()) {
    values <- unlist(lapply(inputs, function(x) if (is_untyped_na(x)) as.numeric(x) else x), use.names = FALSE)
    limits <- resolved_fill_limits(scale, values)
    if (!is.null(limits)) {
      if (inherits(scale, "ScaleBinned") && is_waiver(scale$breaks) &&
          (is.null(scale$limits) ||
           (is.numeric(scale$limits) && !anyNA(scale$limits) && isTRUE(diff(scale$limits) == 0)))) {
        raw <- continuous_fill_limits(scale, values)
        if (!is.null(raw) && isTRUE(diff(raw) == 0)) {
          scale$breaks <- sort(scale$trans$inverse(limits))
        }
      }
      scale$limits <- limits
    }
    return(scale)
  }

  # Combine factor levels before dropping unused levels, even when a category
  # first appears on a later slice. Delegate limits and transforms to ggplot2.
  if (all(vapply(inputs, is.factor, logical(1)))) {
    inputs <- list(unlist(inputs, use.names = FALSE))
  }
  for (values in inputs) {
    scale$train(scale$transform(values))
  }
  if (!is.null(scale$range$range)) scale$limits <- scale$get_limits()
  scale
}

transform_scale_limits <- function(scale, limits) {
  if (is.null(scale) || is.null(limits)) return(limits)
  tlim <- scale$transform(limits)
  if (length(tlim) == 2L && !anyNA(tlim) && tlim[1L] > tlim[2L]) {
    rev(tlim)
  } else {
    tlim
  }
}

clone_fill_scale <- function(scale) {
  if (is.null(scale)) return(NULL)
  if (inherits(scale, "ScaleBisided")) {
    cloned <- scale
    cloned$pos_scale <- scale$pos_scale$clone()
    cloned$neg_scale <- scale$neg_scale$clone()
    return(cloned)
  }
  if (inherits(scale, "Scale")) return(scale$clone())
  scale
}

is_waiver <- function(x) {
  inherits(x, "waiver")
}

guide_explicit_order <- function(g) {
  if (!inherits(g, "Guide")) return(0L)
  ord <- g$params$order
  if (is.numeric(ord) && length(ord) == 1L && is.finite(ord) && ord > 0) as.integer(ord) else 0L
}

guide_is_suppressed <- function(g) {
  identical(g, "none") || isFALSE(g) || inherits(g, "GuideNone")
}

scale_explicit_guide_orders <- function(scale) {
  if (is.null(scale)) return(integer(0))
  if (inherits(scale, "ScaleBisided")) {
    return(c(
      scale_explicit_guide_orders(scale$pos_scale),
      scale_explicit_guide_orders(scale$neg_scale)
    ))
  }
  if (is.list(scale) && !inherits(scale, "Scale") && length(scale) == 1L && inherits(scale[[1L]], "Scale")) {
    return(scale_explicit_guide_orders(scale[[1L]]))
  }
  if (!inherits(scale, "Scale")) return(integer(0))
  ord <- guide_explicit_order(scale$guide)
  if (ord > 0L) ord else integer(0)
}

set_default_guide_order <- function(scale, order) {
  if (is.null(scale) || is.null(order) || is.na(order) || order < 1L || order > 98L) {
    return(scale)
  }
  if (is.list(scale) && !inherits(scale, "Scale") && length(scale) == 1L && inherits(scale[[1L]], "Scale")) {
    return(list(set_default_guide_order(scale[[1L]], order)))
  }
  if (!inherits(scale, "Scale")) return(scale)
  g <- scale$guide
  if (is.null(g) || guide_is_suppressed(g) || is.function(g)) return(scale)

  order <- as.integer(order)
  new_guide <- NULL
  if (inherits(g, "Guide")) {
    if (guide_explicit_order(g) > 0L) return(scale)
    params <- g$params
    params$order <- order
    fields <- ls(g, all.names = TRUE)
    if (all(c("super", "params") %in% fields) && all(fields %in% c("super", "params", "available_aes"))) {
      new_guide <- ggplot2::ggproto(NULL, g$super(), params = params, available_aes = g$available_aes)
    } else {
      new_guide <- ggplot2::ggproto(NULL, g, params = params)
    }
  } else if (is_waiver(g)) {
    is_alpha <- identical(scale$aesthetics, "alpha")
    new_guide <- if (inherits(scale, "ScaleDiscrete")) {
      ggplot2::guide_legend(order = order)
    } else if (inherits(scale, "ScaleBinned")) {
      if (is_alpha) ggplot2::guide_bins(order = order) else ggplot2::guide_coloursteps(order = order)
    } else if (inherits(scale, "ScaleContinuous")) {
      if (is_alpha) ggplot2::guide_legend(order = order) else ggplot2::guide_colourbar(order = order)
    }
  } else if (is.character(g) && length(g) == 1L) {
    new_guide <- switch(
      g,
      legend = ggplot2::guide_legend(order = order),
      colourbar = ,
      colorbar = ggplot2::guide_colourbar(order = order),
      coloursteps = ,
      colorsteps = ggplot2::guide_coloursteps(order = order),
      bins = ggplot2::guide_bins(order = order),
      NULL
    )
  }

  if (is.null(new_guide)) return(scale)
  scale <- scale$clone()
  scale$guide <- new_guide
  scale
}

# Assign canonical bottom-to-top default legend orders (<= 98) across a panel's
# layers and region labels so ggnewscale layers follow layer order rather than
# ggplot2's guide hash. Explicit user orders (1..98) are preserved and precede defaults.
plan_panel_guide_orders <- function(layers, region_labels, steps) {
  n_layers <- length(layers)
  n_labels <- length(region_labels)
  empty_plan <- list(
    layers = replicate(n_layers, list(), simplify = FALSE),
    labels = vector("list", n_labels),
    default_label = NULL,
    label_fills = vector("list", n_labels),
    default_label_fill = NULL
  )

  explicit_orders <- integer(0)
  layer_slots <- vector("list", n_layers)
  label_slots <- list(color = vector("list", n_labels), fill = vector("list", n_labels))
  default_slots <- list()
  next_slot <- 0L
  alloc <- function() {
    next_slot <<- next_slot + 1L
    next_slot
  }

  for (step in steps) {
    if (step$type == "annotation") next
    if (step$type == "label") {
      j <- step$index
      label <- region_labels[[j]]
      if (is.null(label)) next
      if (isFALSE(label$show_legend) || isFALSE(label$addl_args[["show.legend"]])) next
      lpriv <- label$.__enclos_env__$private
      for (aes in c("color", "fill")) {
        mapping <- label$mapping[[if (aes == "color") "colour" else "fill"]]
        if (is.null(mapping) || isTRUE(lpriv[[paste0("pvt_identity_", aes)]]) ||
            inherits(lpriv$pvt_aesthetics[[aes]], "AsIs") || rlang::is_call(rlang::get_expr(mapping), "I")) next
        scale <- label[[paste0(aes, "_scale")]]
        if (!is.null(scale)) {
          explicit_orders <- c(explicit_orders, scale_explicit_guide_orders(scale))
          if (!guide_is_suppressed(scale$guide) && guide_explicit_order(scale$guide) == 0L) {
            label_slots[[aes]][[j]] <- alloc()
          }
        } else if (is.null(default_slots[[aes]])) {
          default_slots[[aes]] <- alloc()
        }
      }
      next
    }

    i <- step$index
    layer <- layers[[i]]
    if (is.null(layer) || isFALSE(layer$show_legend)) next

    priv <- layer$.__enclos_env__$private
    scale <- layer$fill_scale
    explicit_scale <- !is.null(scale) && !isTRUE(priv$pvt_default_scale)
    if (explicit_scale) {
      explicit_orders <- c(explicit_orders, scale_explicit_guide_orders(scale))
    }
    slots <- list()

    has_mapped_fill <- if (inherits(layer, "ggbrain_layer_outline")) {
      !is.null(layer$mapping$colour)
    } else {
      !is.null(layer$mapping$fill)
    }

    if (has_mapped_fill) {
      if (!explicit_scale) {
        # Auto-selected scales can vary across slices (e.g. one-sided vs bisided,
        # empty slices, or I() literal colors); reserve a fixed 2-slot budget so
        # every slice in a montage gets identical order numbers.
        slots$fill <- alloc()
        slots$neg <- alloc()
      } else if (inherits(scale, "ScaleBisided")) {
        if (!guide_is_suppressed(scale$pos_scale$guide) && guide_explicit_order(scale$pos_scale$guide) == 0L) {
          slots$fill <- alloc()
        }
        if (!guide_is_suppressed(scale$neg_scale$guide) && guide_explicit_order(scale$neg_scale$guide) == 0L) {
          slots$neg <- alloc()
        }
      } else if (!guide_is_suppressed(scale$guide) && guide_explicit_order(scale$guide) == 0L) {
        slots$fill <- alloc()
      }
    }

    if (inherits(layer, "ggbrain_layer_brain") &&
        (!is.null(layer$mapping$alpha) || !is.null(priv$alpha_cutoff))) {
      alpha <- layer$alpha_scale
      explicit_orders <- c(explicit_orders, scale_explicit_guide_orders(alpha))
      if (!guide_is_suppressed(alpha$guide) && guide_explicit_order(alpha$guide) == 0L) {
        slots$alpha <- alloc()
      }
    }

    layer_slots[[i]] <- slots
  }

  explicit_orders <- sort(unique(explicit_orders))
  free <- setdiff(seq_len(98L), explicit_orders)
  if (next_slot == 0L || next_slot > length(free)) return(empty_plan)

  defaults <- utils::tail(free, next_slot)
  shift <- function(slot) if (is.null(slot)) NULL else defaults[slot]
  list(
    layers = lapply(layer_slots, function(slots) lapply(slots, shift)),
    labels = lapply(label_slots$color, shift),
    default_label = shift(default_slots$color),
    label_fills = lapply(label_slots$fill, shift),
    default_label_fill = shift(default_slots$fill),
    # A user order near 98 can leave too few higher numbers for the defaults.
    # Preserve the scale objects and rank only the trained guides before merging.
    ranks = if (any(explicit_orders > defaults[1L])) c(explicit_orders, defaults)
  )
}

# Set3 has only 12 colors. Larger label sets need a color for every
# level, including those present on other planes of a shared montage.
default_categorical_scale <- function() {
  scale <- ggplot2::scale_fill_brewer(palette = "Set3")
  set3 <- scale$palette
  scale$palette <- function(n) {
    if (n <= 12L) return(set3(n))
    # A golden-angle hue step keeps neighboring ranks visually separated.
    i <- seq_len(n) - 1L
    grDevices::hcl(h = (i * 137.508) %% 360, c = 78, l = 60 + 15 * (i %% 2L))
  }
  scale
}

default_statistic_scale <- function(values) {
  values <- values[is.finite(values)]
  has_neg <- any(values < 0)
  has_pos <- any(values > 0)
  if (has_neg && has_pos) {
    scale_fill_bisided()
  } else if (has_neg) {
    ggplot2::scale_fill_distiller(palette = "Blues", direction = 1)
  } else {
    ggplot2::scale_fill_distiller(palette = "Reds")
  }
}

#' R6 class for a single layer of a ggbrain panel
#' @details
#'   Note that this class is exported only for power users and rarely needs to be called directly
#'     in typical use of the package. Instead, look at geom_brain() and geom_outline().
#' @importFrom checkmate assert_data_frame assert_class assert_numeric assert_logical
#' @importFrom ggplot2 scale_fill_gradient scale_fill_distiller scale_fill_brewer .pt aes geom_raster guides guide_colorbar
#' @importFrom ggnewscale new_scale_fill
#' @importFrom Matrix sparseMatrix
#' @importFrom imager as.cimg as.pixset pixset split_connected
#' @importFrom rlang sym parse_expr
#' @importFrom dplyr group_by filter row_number select
#' @return a `ggbrain_layer` R6 class containing fields related to a visual layer on the `ggbrain` plot
#' @export
ggbrain_layer <- R6::R6Class(
  classname = "ggbrain_layer",
  private = list(
    deep_clone = function(name, value) {
      if (name == "pvt_alpha_scale" && !is.null(value)) return(value$clone())
      if (name == "pvt_fill_scale") return(clone_fill_scale(value))
      if (inherits(value, "R6")) return(value$clone(deep = TRUE))
      value
    },
    pvt_name = NULL,
    pvt_explicit_name = FALSE, # whether name was explicitly provided or parsed from :=
    pvt_definition = NULL,
    pvt_source = NULL, # character string specifying which layer (image/contrast) within ggbrain_slices pertains
    pvt_data = NULL, # the data.frame containing values for this layer
    pvt_mapping = NULL, # how to map the data columns to the display

    pvt_fill_column = NULL, # the column within pvt_data containing the values to be mapped to the fill aesthetic in geom_raster
    pvt_default_scale = FALSE,
    pvt_default_title = FALSE,
    pvt_fill_scale = NULL, # a ggplot2 scale_fill* object for the layer fill
    pvt_limits = NULL, # user-supplied data-space limits to apply to fill_scale
    pvt_breaks = NULL, # user-supplied breaks to apply to fill_scale
    pvt_breaks_set = FALSE, # whether breaks were explicitly provided by the user
    pvt_fill = NULL, # the fixed color (string) of the color to use on the fill layer -- setting, not mapping
    pvt_has_fill = FALSE, # whether this layer has a fill geom
    pvt_map_fill = TRUE, # whether the fill is mapped to a variable or fixed to a single color
    pvt_categorical_fill = FALSE, # if mapped, whether the mapping is categorical
    pvt_identity_fill = FALSE, # if mapped with I(...), whether fill values are literal colors
    pvt_alpha_column = NULL, # the column within pvt_data containing values to map to alpha aesthetic in geom_raster
    pvt_alpha = NULL, # the fixed alpha transparency for this layer

    pvt_unify_scales = NULL, # whether to equate scale limits or level across panels
    pvt_show_legend = NULL,
    pvt_interpolate = FALSE,
    pvt_is_empty = NULL,
    pvt_all_na = FALSE, # whether the data for this layer are all NA (in which case there's nothing to add)
    pvt_bisided = FALSE, # only set by fill_scale active binding
    pvt_blur_edge = NULL,
    pvt_trim_threads = 0L, # how many neighboring pixels are required to keep this pixel
    pvt_fill_holes = 0L, # how many pixels in a hole within a cluster should be filled by imputation
    pvt_remove_specks = 0L, # how many pixels should constitute a speck to be removed

    # private function to fill holes of a certain size
    # uses a flood fill algorithm from the corners to find pixels that cannot be reached
    # these are then filled by nearest neighbor imputation
    fill_img_holes = function(img, size = 10, neighbors=10, categorical = FALSE, measured = FALSE) {
      occupied <- if (measured) !is.na(img) else img != 0
      filled_img <- fill_from_edge(occupied, nedges = 4) # flood fills TRUE from four corners to find holes
      holes <- !as.cimg(filled_img) # becomes TRUE where there is a hole

      # use a component labeler to find holes (assuming there are any)
      if (sum(holes) > 0L) {
        objs <- imager::split_connected(holes) # split into a list of connected components
        obj_size <- sapply(objs, sum) # how many pixels in each
        hh <- which(obj_size <= size) # which holes are small enough to be filled

        if (length(hh) > 0L) {
          # use logical or to combine all holes, assign NA for all hole pixels
          to_fill <- as.matrix(Reduce("|", objs[hh]))
          img[to_fill] <- NA

          # fill NAs by nearest neighbor imputation
          # keep radius within image bounds to avoid imputation errors on tiny slices
          rr <- max(6, ceiling(sqrt(size)))
          rr <- min(rr, max(dim(img)))
          aggfun <- ifelse(isTRUE(categorical), "mode", "mean")
          imputed <- nn_impute(img, neighbors = neighbors, radius = rr, aggfun = aggfun, ignore_zeros = !measured)
          img[to_fill] <- imputed[to_fill]
        }
      }
      return(img)
    },

    # private function to find specks less than a given size
    find_specks = function(slc, size=NULL, by_roi=FALSE) {
      if (isTRUE(by_roi)) {
        uvals <- unique(as.vector(slc))
        uvals <- uvals[uvals != 0] # 0 is not an ROI label
        if (length(uvals) == 0L) {
          empty_mat <- matrix(FALSE, nrow = nrow(slc), ncol = ncol(slc))
          return(empty_mat) # don't attempt to remove specks on an empty image -- return no specks/all FALSE
        }

        slist <- lapply(uvals, function(u) {
          m <- matrix(0, nrow = nrow(slc), ncol = ncol(slc))
          m[slc == u] <- u
          return(m)
        })
      } else {
        slist <- list(slc) # don't divide speck counting by roi
      }

      # loop over slice (perhaps by ROI) and remove specks
      speck_img <- lapply(slist, function(ss) {
        slc_cimg <- imager::as.cimg(ss)
        all_pix <- imager::as.pixset(slc_cimg) # TRUE for any non-zero pixel
        ret_pix <- imager::pixset(array(FALSE, dim = c(nrow(ss), ncol(ss), 1, 1))) # default pass

        # use a component labeler to find specks (most have at least some pixels to work with)
        if (sum(all_pix) > 0L) {
          objs <- imager::split_connected(all_pix) # split into a list of connected components
          obj_size <- sapply(objs, sum) # how many pixels in each
          specks <- which(obj_size <= size)
          if (length(specks) > 0L) {
            # create a pixset with TRUE for all speck pixels to be dropped
            ret_pix <- Reduce("|", objs[specks])
          }
        }
        return(ret_pix)
      })

      # logical or by ROI to form single pixset of specks
      speck_img <- as.matrix(Reduce("|", speck_img))

      #speck_pos <- which(speck_img == TRUE, arr.ind = TRUE)
      #colnames(speck_pos) <- c("dim1", "dim2")

      return(speck_img) # return logical matrix with positions of specs
    },

    update_voxel_alpha = function() NULL, # filled layers can map opacity after cleanup

    # modify layer data to remove specks, fill holes, and trim threads
    refine_image = function() {
      if (!private$pvt_fill_holes && !private$pvt_trim_threads && !private$pvt_remove_specks) {
        return(invisible(NULL))
      }
      d <- private$pvt_data
      label_columns <- attr(d, "label_columns")
      table_columns <- attr(d, "table_columns")
      lookup_columns <- union(label_columns, table_columns)
      measured <- isTRUE(attr(d, "measured_statistic"))
      dmat <- df2mat(d, replace_na = if (measured) NULL else 0)
      is_categorical <- isTRUE(private$pvt_categorical_fill) || length(lookup_columns) > 0L

      # always fill in holes first so that neighbor counts are more sensible
      if (private$pvt_fill_holes > 0L) {
        if (inherits(self, "ggbrain_layer_outline") && !is.null(private$pvt_mapping$group)) {
          is_categorical <- TRUE
        }
        dmat <- private$fill_img_holes(
          dmat,
          size = private$pvt_fill_holes,
          neighbors = 10,
          categorical = is_categorical, measured = measured
        )
        d <- mat2df(dmat, na_zeros = !measured)
        if (measured) attr(d, "measured_statistic") <- TRUE
        attr(d, "label_columns") <- label_columns
        attr(d, "table_columns") <- table_columns

        # Keep other pixel columns, including sources used by opacity mappings.
        lookup_columns <- intersect(lookup_columns, names(private$pvt_data))
        pixel_columns <- setdiff(names(private$pvt_data), c("value", lookup_columns))
        if (length(pixel_columns) > 2L) {
          d <- dplyr::left_join(d, private$pvt_data[pixel_columns], by = c("dim1", "dim2"))
        }

        # Lookup label and numeric table columns for the imputed value.
        if (length(lookup_columns) > 0L) {
          lab_df <- private$pvt_data %>%
            dplyr::group_by(value) %>%
            dplyr::filter(dplyr::row_number() == 1L & !is.na(value)) %>%
            dplyr::select(tidyselect::all_of(c("value", lookup_columns)))

          d <- d %>% left_join(lab_df, by = "value")
        }
      }

      if (private$pvt_trim_threads > 0L || private$pvt_remove_specks > 0L) {
        # Match occupied pixels back to the rows affected by trimming.
        if (measured) dmat <- 1L * !is.na(dmat)
        vcols <- setdiff(names(d), c("dim1", "dim2", "image"))
        dind <- paste(d$dim1, d$dim2, sep = ".")
      }

      # find any thread pixels (iteratively find pixels with few neighbors)
      if (private$pvt_trim_threads > 0L) {
        # skip thread trimming if there are no non-zero pixels (avoids potential edge cases in C++)
        if (sum(abs(dmat) > 1e-4) == 0L) {
          threads <- matrix(FALSE, nrow = nrow(dmat), ncol = ncol(dmat))
        } else {
          threads <- find_threads(dmat, min_neighbors=private$pvt_trim_threads, maxit=20L, diagonal=TRUE)
        }
        if (any(threads)) {
          dmat[threads] <- 0 # set threads to 0 in matrix form
          idx <- which(threads, arr.ind = TRUE)
          to_trim <- paste(idx[, 1L], idx[, 2L], sep = ".")
          d[dind %in% to_trim, vcols] <- NA
        }
      }

      # remove any clusters with fewer than this number of pixels
      if (private$pvt_remove_specks > 0L) {
        # when we have a categorical fill mapping, we need to use the right column/label for finding specks. Otherwise,
        # "value" is used, which may be a lower-level variable (e.g., ROI) compared to the fill column (e.g., network),
        # leading to unintended removal of 'specks' from the lower-level variable.
        groups <- if (inherits(self, "ggbrain_layer_outline")) {
          outline_groups(private$pvt_mapping, d)
        } else if (private$pvt_categorical_fill) {
          # Imputed parcels need their group's computed label before speck removal.
          if (private$pvt_fill_holes > 0L) private$map_fill(d, private$pvt_mapping$fill) else d[[private$pvt_fill_column]]
        }
        to_process <- dmat
        if (!is.null(groups)) {
          d_tmp <- d
          d_tmp$value <- as.integer(factor(groups))
          d_tmp$value[is.na(d$value)] <- NA_integer_
          to_process <- df2mat(d_tmp, replace_na = 0)
        }
        specks <- private$find_specks(to_process, size = private$pvt_remove_specks, by_roi = !is.null(groups))
        if (any(specks)) {
          dmat[specks] <- 0
          idx <- which(specks, arr.ind = TRUE)
          to_trim <- paste(idx[, 1L], idx[, 2L], sep = ".")
          d[dind %in% to_trim, vcols] <- NA
        }
      }

      # refresh dataset and all_na flag with refined values
      private$pvt_data <- d
      private$pvt_all_na <- all(is.na(d$value))
      if (inherits(self, "ggbrain_layer_brain")) private$validate_layer()
    },

    # helper function for adding a mapped geom_raster to an existing ggplot
    add_raster = function(gg, df, value_col = NULL, n_layers, raster_args = NULL, fill_scale = NULL) {
      checkmate::assert_data_frame(df, null.ok = TRUE)
      if (is.null(df) || nrow(df) == 0L) return(gg) # no change

      # For outline layers, always drop NA alpha rows generated by slice_to_outline()
      # to avoid filling the entire panel background when no alpha mapping is set.
      if (inherits(self, "ggbrain_layer_outline")) {
        df <- df[!is.na(df$value) & !is.na(df[[value_col]]), , drop = FALSE]
        if (nrow(df) == 0L) return(gg)
      }

      use_tile <- inherits(self, "ggbrain_layer_outline") # outlines use geom_tile to avoid sparse-raster warnings
      
      voxel_alpha <- !use_tile && !is.null(private$pvt_alpha_column)
      if (voxel_alpha) {
        if (is.null(raster_args$key_glyph)) raster_args$key_glyph <- draw_brain_key
        # Keep missing pixels in the raster grid with zero opacity.
        alpha_col <- private$pvt_alpha_column
        # Zero can be a real input to a custom scale. Mask before transformation.
        missing <- is.na(df[[value_col]]) | is.na(df[[alpha_col]])
        df[[alpha_col]][missing] <- if (is.null(self$alpha_scale)) 0 else NA
      }
      # Keep the full grid for GeomRaster. Dropping missing rows can make
      # separated pixels look adjacent. NA stays transparent even when a
      # fixed alpha would otherwise replace the opacity of "transparent".
      if (!use_tile && !is.null(fill_scale) && (voxel_alpha || !is.null(private$pvt_alpha))) {
        if (!voxel_alpha && private$pvt_alpha < 1 && all(is.na(df[[value_col]]))) return(gg)
        fill_scale <- fill_scale$clone()
        fill_scale$na.value <- NA_character_
      }

      if (!is.null(fill_scale)) {
        # mapped fill layer -- for the multiple fill scale approach to work, column names need to be unique across layers (value1, value2, etc.)
        new_val <- paste0("value", n_layers + 1L)
        # The lookup table or an aligned image may already supply value1, value2, ...
        new_val <- make.unique(c(names(df), new_val))[ncol(df) + 1L]
        names(df)[match(value_col, names(df))] <- new_val
        # Earlier annotations and region text need no separate fill scale.
        if (!is.null(gg$scales$get_scales("fill"))) {
          gg <- gg + ggnewscale::new_scale_fill()
        }

        raster_args$data <- df
        alpha_quo <- if (!is.null(private$pvt_alpha_column)) rlang::sym(private$pvt_alpha_column) else NULL
        mapping_args <- list(
          x = rlang::sym("dim1"),
          y = rlang::sym("dim2"),
          fill = rlang::sym(new_val)
        )
        if (!is.null(alpha_quo)) mapping_args$alpha <- alpha_quo
        raster_args$mapping <- do.call(ggplot2::aes, mapping_args)
        raster_args$show.legend <- c(fill = private$pvt_show_legend, suppress_garbage = NA) # random fix to not blacken lower layers
      } else {
        raster_args$data <- df
        alpha_quo <- if (!is.null(private$pvt_alpha_column)) rlang::sym(private$pvt_alpha_column) else NULL
        mapping_args <- list(
          x = rlang::sym("dim1"),
          y = rlang::sym("dim2")
        )
        if (!is.null(alpha_quo)) mapping_args$alpha <- alpha_quo
        raster_args$mapping <- do.call(ggplot2::aes, mapping_args)
        raster_args$fill <- private$pvt_fill
        if (!use_tile && !voxel_alpha && anyNA(df$value)) {
          raster_args$fill <- ifelse(is.na(df$value), NA_character_, private$pvt_fill)
        }
        raster_args$show.legend <- c(fill=FALSE)
      }
      
      if (voxel_alpha && !is.null(self$alpha_scale)) {
        raster_args$show.legend["alpha"] <- private$pvt_show_legend
      }
      raster_args$na.rm <- TRUE # suppress warnings about missing data

      # switch to geom_tile for outline layers -- it's about 20% slower but gets rid of spurious warnings
      geom_fun <- if (use_tile) ggplot2::geom_tile else ggplot2::geom_raster

      if (use_tile) {
        # Blur maps tile opacity internally. It must not draw in a brain layer's alpha guide.
        raster_args$show.legend["alpha"] <- FALSE
        if (!is.null(raster_args$interpolate)) {
          raster_args$interpolate <- NULL # geom_tile has no interpolate argument
        }
        # A boundary tile always occupies one pixel, even for isolated voxels.
        raster_args$width <- raster_args$height <- 1
        if (is.null(raster_args$key_glyph)) {
          # With blur, boundary tiles have an explicit opacity even when alpha is NULL.
          key_alpha <- if (is.null(private$pvt_alpha_column)) private$pvt_alpha else private$pvt_alpha %||% 1
          raster_args$key_glyph <- outline_key_glyph(key_alpha)
        }
      }
      robj <- do.call(geom_fun, raster_args)
      if (!use_tile) robj$geom <- raster_grid_geom(robj$geom)

      gg <- gg + robj + fill_scale
      
      # ggnewscale carries this guide setting forward when it renames the fill aesthetic.
      if (!is.null(fill_scale) && !private$pvt_show_legend) {
        gg <- gg + ggplot2::guides(fill = "none")
      }

      return(gg)
    },

    # general private method for returning data to plot on slice
    # will be overloaded by subclasses for specific purposes
    get_plot_data = function(plot_data = private$pvt_data) {

      if (isFALSE(private$pvt_has_fill)) {
        return(NULL) # no fill data
      }

      if (isTRUE(private$pvt_map_fill)) {
        vcol <- private$pvt_fill_column # which column in the dataset has the value to map onto the raster
      } else {
        vcol <- "value" # we have a fill layer, but it is not mapped -- this occurs for outline layers built from continuous images
      }

      # Handle bisided situation
      # Note that geom_raster does best when there is a value at every square. Otherwise, it throws:
      # "Raster pixels are placed at uneven vertical intervals and will be shifted"
      # This appears to be ignorable, but is concerning and slightly annoying as a warning message
      # Thus, we create parallel data.frames with NAs, rather than a simple filter for pos or neg
      scale <- clone_fill_scale(private$pvt_fill_scale)
      bisided <- isTRUE(private$pvt_map_fill) && isTRUE(private$pvt_bisided) && !private$pvt_categorical_fill
      if (bisided) {
        df <- NULL
        df_neg <- plot_data %>%
          dplyr::mutate(!!vcol := if_else(!!sym(vcol) < 0, !!sym(vcol), NA_real_))

        df_pos <- plot_data %>%
          dplyr::mutate(!!vcol := if_else(!!sym(vcol) >= 0, !!sym(vcol), NA_real_))

        if (isTRUE(scale$symmetric)) {
          private$symmetrize_limits(df_neg[[vcol]], df_pos[[vcol]], scale)
        } else {
          neg_lim <- resolved_fill_limits(scale$neg_scale, df_neg[[vcol]])
          pos_lim <- resolved_fill_limits(scale$pos_scale, df_pos[[vcol]])
          if (!is.null(neg_lim)) scale$neg_scale$limits <- neg_lim
          if (!is.null(pos_lim)) scale$pos_scale$limits <- pos_lim
        }

        fill_scale <- NULL
        fill_scale_neg <- scale$neg_scale
        fill_scale_pos <- scale$pos_scale
      } else {
        df <- plot_data
        df_pos <- df_neg <- NULL
        if (isTRUE(private$pvt_map_fill) && !private$pvt_categorical_fill && inherits(scale, "ScaleContinuous")) {
          lim <- resolved_fill_limits(scale, df[[vcol]])
          if (!is.null(lim)) scale$limits <- lim
        }
        fill_scale <- scale
        fill_scale_pos <- fill_scale_neg <- NULL
      }

      return(named_list(df, df_pos, df_neg, fill_scale, fill_scale_pos, fill_scale_neg, vcol, bisided))

    },

    default_scale_name = function() {
      if (isTRUE(private$pvt_explicit_name)) return(self$name)
      if (inherits(self, "ggbrain_layer_brain")) {
        if (!isTRUE(self$default_fill) && !is.null(private$pvt_mapping$fill)) {
          return(rlang::as_label(private$pvt_mapping$fill))
        }
        return(self$definition %||% self$name)
      }
      if (inherits(self, "ggbrain_layer_outline") && !is.null(private$pvt_mapping$colour)) {
        return(rlang::as_label(private$pvt_mapping$colour))
      }
      self$name
    },

    refresh_scale_name = function() {
      if (!private$pvt_default_title || is.null(private$pvt_fill_scale)) return(invisible(NULL))
      private$pvt_fill_scale$name <- private$default_scale_name()
      if (private$pvt_bisided) private$pvt_fill_scale$pos_scale$name <- private$pvt_fill_scale$name
    },

    check_limit_type = function(limits, discrete) {
      if (is.null(limits)) return(invisible(NULL))
      if (discrete && is.numeric(limits)) {
        stop("Numeric limits cannot be applied to a discrete fill scale. Supply category names or a continuous fill mapping.",
             call. = FALSE)
      }
      if (!discrete && is.character(limits)) {
        stop("Character limits cannot be applied to a continuous fill scale. Supply a 2-element numeric vector.",
             call. = FALSE)
      }
    },

    # ifelse() can return logical NA on an entire slice of a numeric mapping.
    resolve_missing = function(values, scale = private$pvt_fill_scale) {
      if (is_untyped_na(values) && (is.numeric(private$pvt_limits) ||
          inherits(scale, c("ScaleContinuous", "ScaleBinned")))) return(as.numeric(values))
      values
    },

    set_scale = function(value) {
      if (is.null(value)) {
        private$pvt_default_scale <- FALSE
        private$pvt_default_title <- FALSE
        private$pvt_bisided <- FALSE
        private$pvt_fill_scale <- NULL # reset
      } else if (checkmate::test_class(value, "Scale")) {
        stopifnot(value$aesthetics == "fill")
        if (inherits(self, "ggbrain_layer_brain") && !is.null(private$pvt_fill)) {
          stop("Supply either a fixed fill or fill_scale.", call. = FALSE)
        }
        private$check_limit_type(private$pvt_limits, inherits(value, "ScaleDiscrete"))
        value <- clone_fill_scale(value)

        # make sure that NAs are always drawn as transparent
        # if na.value is NA, omit it so that NA is not shown as a factor level
        if (!is.na(value$na.value) && value$na.value != "transparent") {
          value$na.value <- "transparent"
        }

        # ggplot2 uses waiver() for automatic titles and NULL to suppress them.
        private$pvt_default_scale <- FALSE
        private$pvt_default_title <- is_waiver(value$name)
        if (private$pvt_default_title) value$name <- private$default_scale_name()

        if (inherits(value, "ScaleBisided")) {
          private$pvt_bisided <- TRUE # flag this layer as bisided

          # propagate na.value to pos and neg components
          value$pos_scale$na.value <- value$na.value
          value$neg_scale$na.value <- value$na.value
          value$pos_scale$name <- value$name
          value$neg_scale$name <- "" # no label on negative scale
        } else {
          private$pvt_bisided <- FALSE
        }

        private$pvt_fill_scale <- value

        # Apply user-supplied limits stored before the scale was attached.
        if (!is.null(private$pvt_limits)) {
          self$set_limits(private$pvt_limits)
        }

        # Apply explicit user-supplied breaks, or default continuous scales with waiver() breaks to integer_breaks().
        if (isTRUE(private$pvt_breaks_set)) {
          if (isTRUE(private$pvt_bisided)) {
            self$set_pos_breaks(private$pvt_breaks)
            self$set_neg_breaks(private$pvt_breaks)
          } else {
            self$set_breaks(private$pvt_breaks)
          }
        } else if (isTRUE(private$pvt_bisided)) {
          if (is_waiver(private$pvt_fill_scale$pos_scale$breaks)) {
            private$pvt_fill_scale$pos_scale$breaks <- integer_breaks()
          }
          if (is_waiver(private$pvt_fill_scale$neg_scale$breaks)) {
            private$pvt_fill_scale$neg_scale$breaks <- integer_breaks()
          }
        } else if (inherits(private$pvt_fill_scale, "ScaleContinuous") &&
                   is_waiver(private$pvt_fill_scale$breaks)) {
          private$pvt_fill_scale$breaks <- integer_breaks()
        }
      } else {
        stop("Cannot understand scale input. Should be a scale_fill_* object.")
      }
    },

    # finalizing function that inspects data just before attempting to plot it
    validate_layer = function() {
      if (self$is_empty()) return(invisible(NULL)) # nothing to do on empty object

      private$pvt_has_fill <- FALSE
      if (!is.null(private$pvt_fill_column)) {
        if (!private$pvt_fill_column %in% names(private$pvt_data)) {
          stop(glue::glue("Cannot find specified fill column {private$pvt_fill_column} in layer data"))
        } else {
          private$pvt_has_fill <- TRUE # we have a fill geom
          private$pvt_map_fill <- TRUE # map fill color to data

          col_vals <- private$pvt_data[[private$pvt_fill_column]]
          fcol_cat <- !inherits(col_vals, "AsIs") &&
            inherits(col_vals, c("character", "factor", "ordered", "logical"))

          # if layer does not already believe that fill is categorical column, but the fill column in the data is categorical, set to TRUE
          if (!isTRUE(private$pvt_categorical_fill)) {
            # if fill column is character or factor, then fill is categorical
            private$pvt_categorical_fill <- fcol_cat
          } else if (!fcol_cat) {
            # Fill is supposed to be categorical, but column is not a categorical data type. Convert to factor
            private$pvt_data[[private$pvt_fill_column]] <- factor(private$pvt_data[[private$pvt_fill_column]])
          }
        }
      }

      # check for fixed fill color in layer -- this will supersede mapping check in pvt_fill_column TRUE above
      if (!is.null(private$pvt_fill)) {
          private$pvt_has_fill <- TRUE # we have a fill geom
          private$pvt_map_fill <- FALSE # fixed fill color
          private$pvt_categorical_fill <- FALSE # just a fixed value, not a mapped categorical variable
      }

      # ensure that alpha is set to NA if we have an alpha mapping
      if (!is.null(private$pvt_alpha_column) && !inherits(self, "ggbrain_layer_outline")) {
        private$pvt_alpha <- NULL
      }

    },

    # helper function to make positive and negative scales symmetric
    symmetrize_limits = function(negative, positive, scale = private$pvt_fill_scale) {
      # if positive and negative limits are already set, then respect these
      # (most commonly, this is due to unify_scales)

      # don't symmetrize if not requested
      if (is.null(scale) || !scale$symmetric) return(invisible(NULL))

      neg_scale <- scale$neg_scale
      pos_scale <- scale$pos_scale
      # ggplot stores limits in transformed space. Symmetry is defined in
      # statistic units, even when the two scales use different transforms.
      negative <- neg_scale$trans$inverse(resolved_fill_limits(neg_scale, negative))
      positive <- pos_scale$trans$inverse(resolved_fill_limits(pos_scale, positive))
      values <- c(negative, positive)
      if (!length(values)) return(invisible(NULL))
      magnitudes <- abs(values)
      magnitudes <- magnitudes[is.finite(magnitudes)]
      if (!length(magnitudes)) return(invisible(NULL))

      neg_scale$limits <- continuous_fill_limits(neg_scale, -magnitudes)
      pos_scale$limits <- continuous_fill_limits(pos_scale, magnitudes)
    },

    # private method to set default fill scale when not provided
    set_default_scale = function() {
      # don't set default if no data exist or if an existing scale is present
      if ((!private$pvt_default_scale && !is.null(private$pvt_fill_scale)) ||
          is.null(private$pvt_data) || !is.null(private$pvt_fill)) {
        return(invisible(NULL)) # don't modify extant scale or assign a scale to a fixed fill
      }

      # detect appropriate default scale
      if (isTRUE(private$pvt_identity_fill)) {
        self$fill_scale <- ggplot2::scale_fill_identity(na.value = "transparent")
      } else if (private$pvt_definition == "underlay" && !private$pvt_categorical_fill) {
        self$fill_scale <- scale_fill_gradient(low = "grey8", high = "grey92")
      } else {
        if (isTRUE(private$pvt_categorical_fill)) {
          self$fill_scale <- default_categorical_scale()
        } else {
          vals <- if (inherits(self, "ggbrain_layer_outline") && isTRUE(private$pvt_map_fill)) {
            outline_mapped_values(self, private$pvt_data, strict = FALSE)
          } else {
            private$pvt_data[[private$pvt_fill_column %||% "value"]]
          }
          self$fill_scale <- default_statistic_scale(vals)
        }
        if (is.null(self$show_legend)) self$show_legend <- TRUE
      }
      private$pvt_default_scale <- TRUE
      return(invisible(NULL))
    }
  ),
  active = list(
    #' @field name the name of this layer, used for referencing in layer and panel modifications
    name = function(value) {
      if (missing(value)) {
        return(private$pvt_name)
      } else {
        checkmate::assert_string(value)
        private$pvt_name <- value
        private$pvt_explicit_name <- TRUE
        private$refresh_scale_name()
      }
    },

    #' @field all_na whether all values for this layer are NA in the \code{data} field
    all_na = function(value) {
      if (missing(value)) {
        return(private$pvt_all_na)
      } else {
        stop("Cannot directly set the all_na field. This is set via setting the $data field.")
      }
    },

    #' @field definition a character string specifying the image name or contrast that defines this layer
    definition = function(value) {
      if (missing(value)) {
        return(private$pvt_definition)
      } else {
        checkmate::assert_string(value)
        private$pvt_definition <- value
      }
    },

    #' @field source a character string specifying the layer source within a relevant ggbrain_slices object.
    #'   This is used to lookup the right layer information when combining slices and layers together
    #'   Note that multiple layers can potentially have the same source, which is why a 1:1 mapping to name does not work
    source = function(value) {
      if (missing(value)) {
        return(private$pvt_source)
      } else {
        checkmate::assert_string(value)
        private$pvt_source <- value
      }
    },

    #' @field data the data.frame containing relevant data for this layer.
    data = function(value) {
      if (missing(value)) {
        return(private$pvt_data)
      } else {
        if (is.null(value)) {
          private$pvt_data <- NULL # clear data
          private$pvt_is_empty <- TRUE
        } else {
          checkmate::assert_data_frame(value)
          if (!all(c("dim1", "dim2", "value") %in% names(value))) {
            stop("data must contain dim1, dim2, and value")
          }

          if (is.logical(value$value) && !isTRUE(private$pvt_categorical_fill) &&
              !(inherits(self, "ggbrain_layer_outline") &&
                (!is.null(private$pvt_mapping$colour) || !is.null(private$pvt_mapping$group))) &&
              !(inherits(self, "ggbrain_layer_brain") && !isTRUE(self$default_fill) &&
                !is.null(private$pvt_mapping$fill))) {
            value$value <- ifelse(!is.na(value$value) & value$value, 1, NA_real_)
          }

          # check whether all data for this layer are NA
          if (all(is.na(value$value))) {
            private$pvt_all_na <- TRUE
          } else {
            private$pvt_all_na <- FALSE
          }

          private$pvt_data <- value
          private$pvt_is_empty <- FALSE # always make is_empty FALSE when we have data
          private$validate_layer() # always validate the layer based on the data (identifies the form of fill mapping)
          private$refine_image() # trim threads, remove specks, fill holes
          private$update_voxel_alpha()
          private$set_default_scale()
        }
      }
    },

    #' @field show_legend a logical indicating whether to show or hide the fill/color scale
    show_legend = function(value) {
      if (missing(value)) {
        return(private$pvt_show_legend)
      } else {
        checkmate::assert_logical(value, len = 1L)
        private$pvt_show_legend <- value
      }
    },

    #' @field unify_scales a logical indicating whether to unify scale limits and levels when this layer
    #'   is added across many panels
    unify_scales = function(value) {
      if (missing(value)) {
        private$pvt_unify_scales
      } else {
        checkmate::assert_logical(value, len=1L)
        private$pvt_unify_scales <- value
      }
    },

    #' @field bisided read-only access to whether this layer uses a bisided color scale
    bisided = function(value) {
      if (missing(value)) private$pvt_bisided
      else stop("Cannot assign bisided")
    },

    #' @field categorical_fill read-only access to whether this layer has a categorical fill scale
    categorical_fill = function(value) {
      if (missing(value)) private$pvt_categorical_fill
      else stop("Cannot set categorical_fill field")
    },

    #' @field identity_fill read-only logical indicating whether the layer maps literal AsIs colors via `I()`
    identity_fill = function(value) {
      if (missing(value)) private$pvt_identity_fill
      else stop("Cannot set identity_fill field", call. = FALSE)
    },

    #' @field fill_column read-only access to layer fill column
    fill_column = function(value) {
      if (missing(value)) private$pvt_fill_column
      else stop("Cannot set fill_column field")
    },

    #' @field fill_scale a scale_fill_* object containing the ggplot2 fill scale for this layer
    fill_scale = function(value) {
      if (missing(value)) {
        return(private$pvt_fill_scale)
      } else {
        private$set_scale(value)
      }
    },

    #' @field alpha sets the alpha transparency of this layer.
    alpha = function(value) {
      if (missing(value)) {
        return(private$pvt_alpha)
      } else {
        checkmate::assert_number(value, lower = 0, upper = 1)
        if (inherits(self, "ggbrain_layer_brain") && !is.null(private$pvt_alpha_column)) {
          stop("Choose fixed alpha or voxelwise opacity.", call. = FALSE)
        }
        private$pvt_alpha <- value
      }
    },

    #' @field blur_edge controls the standard deviation (sigma) of a Gaussian blur applied to the layer at the edge
    blur_edge = function(value) {
      if (missing(value)) {
        return(private$pvt_blur_edge)
      } else {
        checkmate::assert_number(value, lower = 0)
        private$pvt_blur_edge <- value
      }
    },

     #' @field trim_threads iteratively trim any pixels that have fewer than this number of neighboring pixels
    trim_threads = function(value) {
      if (missing(value)) {
        return(private$pvt_trim_threads)
      }
      # if user passes in TRUE/FALSE, then use default of 3 neighbors
      if (checkmate::test_logical(value)) {
        stopifnot(length(value) == 1L)
        if (isTRUE(value)) {
          private$pvt_trim_threads <- 3L # default to trimming pixels with 3 or fewer neighbors (incl. diagonal)
        } else {
          private$pvt_trim_threads <- 0L # FALSE disables thread trimming
        }
      } else if (checkmate::test_integerish(value)) {
        value <- as.integer(value)
        checkmate::assert_integer(value, lower = 0L, upper = 8L, len = 1L)
        private$pvt_trim_threads <- value
      } else {
        stop("Cannot interpret trim_threads")
      }
    },

    #' @field fill_holes controls the size of holes to be filled for display (in pixels)
    fill_holes = function(value) {
      if (missing(value)) {
        return(private$pvt_fill_holes)
      }
      # if user passes in TRUE/FALSE, then use default size of 10 pixels
      if (checkmate::test_logical(value)) {
        stopifnot(length(value) == 1L)
        if (isTRUE(value)) {
          private$pvt_fill_holes <- 10L # default to 10 pixels or smaller
        } else {
          private$pvt_fill_holes <- 0L # FALSE disables hole filling
        }
      } else if (checkmate::test_integerish(value)) {
        value <- as.integer(value)
        checkmate::assert_integer(value, lower = 0L, len = 1L)
        private$pvt_fill_holes <- value
      } else {
        stop("Cannot interpret fill_holes")
      }
    },

    #' @field remove_specks controls the size of specks to be removed (in pixels)
    remove_specks = function(value) {
      if (missing(value)) {
        return(private$pvt_remove_specks)
      }
      # if user passes in TRUE/FALSE, then use default size of 10 pixels
      if (checkmate::test_logical(value)) {
        stopifnot(length(value) == 1L)
        if (isTRUE(value)) {
          private$pvt_remove_specks <- 10L # default to 10 pixels or smaller
        } else {
          private$pvt_remove_specks <- 0L # FALSE disables speck removal
        }
      } else if (checkmate::test_integerish(value)) {
        value <- as.integer(value)
        checkmate::assert_integer(value, lower = 0L, len = 1L)
        private$pvt_remove_specks <- value
      } else {
        stop("Cannot interpret remove_specks")
      }
    }


  ),
  public = list(
    #' @field slice_target Slice selectors resolved against the displayed montage by [ggbrain()].
    slice_target = NULL,

    #' @description create a new ggbrain_layer object
    #' @param name the name of this layer, used for referencing in layer and panel modifications
    #' @param definition an optional character string defining the image or contrast that should be used
    #'   to lookup data from a ggbrain_slices object. This is mostly used internally by the ggbrain + syntax
    #'   to allow layers to be defined without data in advance of the plot.
    #' @param limits if provided, sets the upper and lower bounds on the scale
    #' @param breaks if provided, a function to draw the breaks on the color scale
    #' @param show_legend if TRUE, show the scale on the plot legend
    #' @param unify_scales if TRUE, when this layer is reused across panels, unify the scales to match
    #' @param interpolate passes to geom_raster and controls whether the fill is interpolated over continuous space
    #' @param alpha fixed opacity of this layer, between 0 and 1
    #' @param blur_edge the standard deviation (sigma) of a Gaussian kernel applied to the edge of this layer to
    #'   smooth it. This makes the layer less jagged in appearance and is akin to antialiasing.
    #' @param fill_holes the size of holes (in pixels) inside clusters to be filled by nearest neighbor imputation prior to display
    #' @param remove_specks the size of specks (in pixels) to be removed from each slice prior to display
    #' @param trim_threads the minimum number of neighboring pixels (including diagonals) that must be present to keep a pixel
    #' @param data the data.frame containing image data for this layer. Must contain "dim1", "dim2",
    #'   and "value" as columns
    initialize = function(name = NULL, definition = NULL, limits = NULL, breaks = NULL,
      show_legend = TRUE, interpolate = NULL, unify_scales=TRUE, alpha = NULL, blur_edge = NULL,
      fill_holes = NULL, remove_specks = NULL, trim_threads = NULL, data = NULL) {

      if (inherits(definition, "uneval")) {
        geom_name <- if (inherits(self, "ggbrain_layer_outline")) "geom_outline" else "geom_brain"
        stop("Pass a layer definition first and aes() as the second argument, e.g. ",
             geom_name, '("image", aes(...)).', call. = FALSE)
      }
      if (!checkmate::test_string(definition) || !nzchar(trimws(definition))) {
        stop("definition must be a non-empty character string naming an image or contrast.", call. = FALSE)
      }

      split_name <- contrast_split(definition, no_name = "")$name
      explicit_name <- !is.null(name) || nzchar(split_name)
      if (is.null(name)) {
        # look at definition and use the name before := as layer name if available. Otherwise, use "layer".
        name <- if (nzchar(split_name)) split_name else "layer"
      }
      checkmate::assert_logical(interpolate, len=1L, null.ok = TRUE)

      # uses active bindings to validate inputs
      self$name <- name
      private$pvt_explicit_name <- explicit_name
      self$show_legend <- show_legend
      self$definition <- definition
      self$unify_scales <- unify_scales

      # allow for empty layers with data added later
      self$data <- data

      if (!is.null(interpolate)) private$pvt_interpolate <- interpolate
      if (!is.null(limits)) self$set_limits(limits)
      if (!is.null(breaks)) self$set_breaks(breaks)
      if (!is.null(alpha)) self$alpha <- alpha
      if (!is.null(blur_edge)) self$blur_edge <- blur_edge
      if (!is.null(fill_holes)) self$fill_holes <- fill_holes
      if (!is.null(remove_specks)) self$remove_specks <- remove_specks
      if (!is.null(trim_threads)) self$trim_threads <- trim_threads
    },

    #' @description set the limits for this layer's scale
    #' @param limits a 2-element numeric vector setting the lower and upper limits on a continuous scale,
    #'   or a character vector of category names for a discrete scale
    #' @param transformed logical; if TRUE, \code{limits} are already in transformed scale space. Default: FALSE.
    set_limits = function(limits, transformed = FALSE) {
      checkmate::assert_flag(transformed)
      if (is.factor(limits)) limits <- as.character(limits)
      if (is.character(limits)) {
        checkmate::assert_character(limits, min.len = 1L, any.missing = FALSE)
      } else {
        checkmate::assert_numeric(limits, len = 2L, any.missing = TRUE)
      }
      if (!is.null(private$pvt_fill_scale)) {
        private$check_limit_type(limits, inherits(private$pvt_fill_scale, "ScaleDiscrete"))
      }
      if (!transformed) private$pvt_limits <- limits
      if (!is.null(private$pvt_fill_scale)) {
        if (is.character(limits)) {
          private$pvt_fill_scale$limits <- limits
          return(self)
        }
        if (isTRUE(private$pvt_bisided)) {
          pos_scale <- private$pvt_fill_scale$pos_scale
          neg_scale <- private$pvt_fill_scale$neg_scale
          if (transformed) {
            pos_scale$limits <- limits
            neg_scale$limits <- limits
          } else if (all(is.na(limits))) {
            neg_scale$limits <- NULL
            pos_scale$limits <- NULL
          } else if ((is.na(limits[1L]) || limits[1L] < 0) && (is.na(limits[2L]) || limits[2L] > 0)) {
            neg_scale$limits <- transform_scale_limits(neg_scale, c(limits[1L], 0))
            pos_scale$limits <- transform_scale_limits(pos_scale, c(0, limits[2L]))
          } else if (!is.na(limits[1L]) && limits[1L] >= 0 && (is.na(limits[2L]) || limits[2L] >= 0)) {
            pos_scale$limits <- transform_scale_limits(pos_scale, limits)
            if (isTRUE(private$pvt_fill_scale$symmetric)) {
              neg_scale$limits <- transform_scale_limits(neg_scale, rev(-limits))
            }
          } else if (!is.na(limits[2L]) && limits[2L] <= 0 && (is.na(limits[1L]) || limits[1L] <= 0)) {
            neg_scale$limits <- transform_scale_limits(neg_scale, limits)
            if (isTRUE(private$pvt_fill_scale$symmetric)) {
              pos_scale$limits <- transform_scale_limits(pos_scale, rev(-limits))
            }
          } else {
            neg_scale$limits <- transform_scale_limits(neg_scale, limits)
            pos_scale$limits <- transform_scale_limits(pos_scale, limits)
          }
        } else {
          private$pvt_fill_scale$limits <- if (transformed) {
            limits
          } else {
            transform_scale_limits(private$pvt_fill_scale, limits)
          }
        }
      }
      return(self)
    },

    #' @description set the limits for this layer's positive scale (only relevant to bisided)
    #' @param limits a 2-element numeric vector setting the lower and upper limits on the layer's positive scale
    set_pos_limits = function(limits) {
      stopifnot(isTRUE(private$pvt_bisided))
      checkmate::assert_numeric(limits, len = 2L, any.missing = TRUE)
      private$pvt_fill_scale$pos_scale$limits <- limits
      return(self)
    },

    #' @description set the limits for this layer's negative scale (only relevant to bisided)
    #' @param limits a 2-element numeric vector setting the lower and upper limits on the layer's negative scale
    set_neg_limits = function(limits) {
      stopifnot(isTRUE(private$pvt_bisided))
      checkmate::assert_numeric(limits, len = 2L, any.missing = TRUE)
      private$pvt_fill_scale$neg_scale$limits <- limits
      return(self)
    },

    #' @description set the breaks element of this layer's scale
    #' @param breaks a function, vector, or waiver used to label the breaks
    set_breaks = function(breaks) {
      if (!is.null(breaks) && !is.function(breaks) && !is_waiver(breaks) && !is.atomic(breaks)) {
        stop("breaks must be a function, vector, NULL, or ggplot2::waiver()")
      }
      private$pvt_breaks <- breaks
      private$pvt_breaks_set <- TRUE
      if (checkmate::test_class(private$pvt_fill_scale, "Scale")) {
        if (isTRUE(private$pvt_bisided)) {
          private$pvt_fill_scale$pos_scale$breaks <- breaks
          private$pvt_fill_scale$neg_scale$breaks <- breaks
        } else {
          private$pvt_fill_scale$breaks <- breaks
        }
      }
      return(self)
    },

    #' @description set the breaks element of this layer's positive scale (only relevant to bisided)
    #' @param breaks a function, vector, or waiver used to label the positive breaks
    set_pos_breaks = function(breaks) {
      if (!is.null(breaks) && !is.function(breaks) && !is_waiver(breaks) && !is.atomic(breaks)) {
        stop("breaks must be a function, vector, NULL, or ggplot2::waiver()")
      }
      if (isTRUE(private$pvt_bisided)) {
        private$pvt_fill_scale$pos_scale$breaks <- breaks
      }
      return(self)
    },

    #' @description set the breaks element of this layer's negative scale (only relevant to bisided)
    #' @param breaks a function, vector, or waiver used to label the negative breaks
    set_neg_breaks = function(breaks) {
      if (!is.null(breaks) && !is.function(breaks) && !is_waiver(breaks) && !is.atomic(breaks)) {
        stop("breaks must be a function, vector, NULL, or ggplot2::waiver()")
      }
      if (isTRUE(private$pvt_bisided)) {
        private$pvt_fill_scale$neg_scale$breaks <- breaks
      }
      return(self)
    },

    #' @description plot this layer alone (mostly for debugging)
    plot = function() {
      if (self$is_empty()) stop("Cannot generate plot because this layer has no data! Use $data to add.")

      # create empty plot (do not map fill = value at plot level or ggnewscale layers will inherit a stale column name)
      g <- ggplot(data = private$pvt_data[, c("dim1", "dim2"), drop = FALSE], aes(x = dim1, y = dim2))

      # add relevant marks to layer
      g <- self$add_to_gg(g)

      return(g)
    },

    #' @description Resolve raster data and scales, including outline tracing and sign splitting.
    prepare_data = function() {
      private$get_plot_data()
    },

    #' @description method to add this layer to an existing ggplot object
    #' @param base_gg the ggplot object to which we add the layer
    #' @param prepared Optional raster data returned by `prepare_data()`.
    #' @param guide_order Optional internal list of default legend order slots (`fill`, `neg`, `alpha`).
    add_to_gg = function(base_gg, prepared = NULL, guide_order = NULL) {
      # skip out if no data exist in this layer
      if (self$is_empty()) {
        warning(glue::glue("No data in layer {self$name}! Not adding to ggplot object."))
        return(base_gg)
      }

      # Oct2022: disabling this because it will throw an error if the only layer is an all-NA layer
      # but I added it a while ago to handle a different problem that I can't entirely recall... I think I
      # refactored the code properly to handke NAs in layers, however.
      # } else if (isTRUE(self$all_na)) {
      #   return(base_gg) # nothing to add if the data have no non-NA values
      # }

      checkmate::assert_class(base_gg, "gg")
      n_layers <- length(base_gg$layers)
      n_scales <- length(base_gg$scales$scales) # will be less than n_layers when show.legend is FALSE
      ret <- base_gg # ggplot object to modify and return

      # if there is no fill data (mapped or set), there is nothing to add to the ggplot object
      if (!private$pvt_has_fill) return(base_gg)

      # obtain data to plot
      pdata <- prepared %||% self$prepare_data()
      if (isTRUE(pdata$bisided)) {
        df <- pdata$df_neg
        df_pos <- pdata$df_pos
        fill_scale <- pdata$fill_scale_neg
        fill_scale_pos <- pdata$fill_scale_pos
      } else {
        df <- pdata$df
        df_pos <- NULL
        fill_scale <- pdata$fill_scale
        fill_scale_pos <- NULL
      }

      raster_args <- list(interpolate = private$pvt_interpolate)
      if (!is.null(private$pvt_alpha) && is.null(private$pvt_alpha_column)) raster_args$alpha <- private$pvt_alpha # adding NULL or NA messes up alpha

      has_df <- ifelse(nrow(df) > 0L, TRUE, FALSE)
      has_pos_df <- ifelse(!is.null(df_pos) && nrow(df_pos) > 0L, TRUE, FALSE)

      # only add fills if a fill setting/mapping exists
      if (isTRUE(private$pvt_map_fill)) {
        if (isTRUE(private$pvt_show_legend)) {
          if (isTRUE(pdata$bisided)) {
            pos_order <- if (!is.null(guide_order)) guide_order$fill else if (has_df && has_pos_df) n_scales + 1L
            neg_order <- if (!is.null(guide_order)) guide_order$neg else if (has_df && has_pos_df) n_scales + 2L
            fill_scale_pos <- set_default_guide_order(fill_scale_pos, pos_order)
            fill_scale <- set_default_guide_order(fill_scale, neg_order)
          } else if (!is.null(guide_order)) {
            fill_scale <- set_default_guide_order(fill_scale, guide_order$fill)
          }
        }

        if (has_df) {
          first_args <- raster_args
          if (has_pos_df && !is.null(private$pvt_alpha_column)) {
            # Both sign rasters map the same opacity. Draw its legend swatch only once.
            first_args$key_glyph <- ggplot2::draw_key_blank
          }
          ret <- private$add_raster(ret, df, pdata$vcol, n_layers, first_args, fill_scale)
          n_layers <- n_layers + 1
        }

        if (isTRUE(private$pvt_bisided) && isTRUE(has_pos_df)) {
          ret <- private$add_raster(ret, df_pos, pdata$vcol, n_layers, raster_args, fill_scale_pos)
          n_layers <- n_layers + 1
        }
      } else {
        # fixed fill color (drop scale)
        ret <- private$add_raster(ret, df, pdata$vcol, n_layers, raster_args, fill_scale = NULL)
      }

      return(ret)
    },

    #' @description return the data.frame associated with this layer
    #' @param add_layer_name if TRUE, adds a \code{layer_name} column to the data.frame for record-keeping.
    #'   Default: FALSE.
    get_data = function(add_layer_name = FALSE) {
      if (is.null(private$pvt_data)) return(NULL)
      if (isTRUE(add_layer_name)) {
        df <- private$pvt_data
        df$layer_name <- private$pvt_name
        return(df)
      } else {
        return(private$pvt_data)
      }
    },

    #' @description returns TRUE if all values are NA or if the data has 0 rows
    is_empty = function() {
      private$pvt_is_empty
    }
  )
)

# cf. https://stackoverflow.com/questions/67279921/how-to-use-ggplot-add-inside-another-package

#' S3 method to support adding ggbrain_layer objects to an existing ggplot object
#' @param object the ggbrain_layer object to be added to an existing ggplot
#' @param plot the ggplot object
#' @param object_name not used, but required by ggplot_add
#' @param ... additional arguments, not currently used
#' @return A modified \code{ggplot} object with the layer added.
#' @importFrom ggplot2 ggplot_add
#' @export
ggplot_add.ggbrain_layer <- function(object, plot, object_name, ...) {
  object$add_to_gg(plot) # adds the layer to the extant plot
}
