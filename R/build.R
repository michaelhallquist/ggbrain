select_slice_data <- function(slice_data, image_name, slice_index, as_matrix) {
  checkmate::assert_flag(as_matrix)
  # Subset by slice index if requested
  if (!is.null(slice_index)) {
    slice_index <- checkmate::assert_integerish(slice_index, lower = 1, upper = length(slice_data),
                                              min.len = 1L, any.missing = FALSE, coerce = TRUE)
    slice_data <- slice_data[slice_index]
  }

  # Extract specific image if requested
  if (!is.null(image_name)) {
    checkmate::assert_string(image_name)
    available_images <- names(slice_data[[1]])
    if (!image_name %in% available_images) {
      stop(glue::glue(
        "Image '{image_name}' not found. Available images: {paste(available_images, collapse = ', ')}"
      ))
    }
    slice_data <- lapply(slice_data, function(s) s[[image_name]])
  }

  # Convert to matrices if requested
  if (isTRUE(as_matrix)) {
    if (!is.null(image_name)) {
      # slice_data is a flat list of data.frames (one per slice)
      slice_data <- lapply(slice_data, df2mat)
    } else {
      # slice_data is a nested list (slice -> image -> data.frame), so use nested lapply
      slice_data <- lapply(slice_data, function(s) lapply(s, df2mat))
    }
  }

  slice_data
}

#' Build and inspect a ggbrain montage
#'
#' Build a single montage to check how native voxels become display pixels,
#' how mappings change their values, and which scales the panels share.
#' This step creates no ggplots or patchwork and leaves the specification
#' and [ggplot2::last_plot()] alone. Use [render()] on the result to reuse
#' the calculations. For a composition, inspect each montage separately.
#'
#' @param x A complete [ggbrain()] specification. The extractors also accept a
#'   saved build, which avoids repeating the calculations. For
#'   `ggbrain_slice_data()`, images and slices suffice without any geoms.
#' @param layer One 1-based layer index, exact layer name, or unique source name.
#' @param slice One 1-based position in display order, after duplicate slices
#'   have been removed. This can differ from the native voxel index.
#' @param image_name Optional image or contrast name. The default selects all.
#' @param slice_index Optional vector of 1-based slice positions. The default
#'   selects every displayed slice.
#' @param as_matrix Return matrices of pixel values instead of data frames.
#' @return `ggbrain_build()` returns a `ggbrain_built` snapshot. Treat its
#'   fields as inspection results. To change the plot, edit the specification
#'   and build again.
#'   * `volumes` holds named native images, calculated contrasts, and cluster
#'     membership before display resampling. Retaining these can use substantial
#'     memory. Ordinary rendering releases derived volumes after extraction.
#'   * `slices` has one row per panel, with coordinates, pixel data, region
#'     summaries, matrices and grid geometry.
#'   * `layers` lists the index, name, geom, source, definition, mappings
#'     and per-slice data in the order added with `+`. Every geom and annotation
#'     call occupies one row, even when it draws several marks or skips a slice.
#'     Annotation names follow the function name, with suffixes for repeats
#'     (for example, `annotate_slice` and `annotate_slice.1`). Numeric layer
#'     indices include annotations. Use a layer name for a stable lookup.
#'   * `scales` reports the resolved domain of each mapped aesthetic per slice.
#'     A geom skipped by its slice selectors has no scale rows on that slice.
#'     Numeric limits use transformed scale units. Signed scales have separate
#'     positive and negative rows. Identity colors and
#'     continuous scales without enough data to resolve their limits have a
#'     `NULL` domain.
#'   * `panels` lists resolved panel settings and annotations in display order.
#'   * `clusters` contains the named native cluster results, including membership
#'     (`labels`) and the full table (`report$clusters`).
#'
#'   `ggbrain_slice_data()` returns a list by slice, nested by image if
#'   `image_name` is omitted, before layer mappings and cleanup.
#'   `ggbrain_layer_data()` returns one data frame after cleanup and mapping,
#'   before color lookup and text placement. For a custom `alpha_scale`,
#'   `.ggbrain_alpha_input` contains the statistic before transformation and
#'   `.ggbrain_alpha` gives the resulting opacity. Inspect `.ggbrain_fill` and
#'   `.ggbrain_alpha` for raster pixels, `.ggbrain_color` and (when grouped)
#'   `.ggbrain_group` for traced boundaries, and `.ggbrain_label` for visible
#'   region text. For region labels, `.ggbrain_color` and `.ggbrain_fill`
#'   contain the mapped text and background values before palette lookup.
#'   A signed raster remains one layer here. For annotations the
#'   result contains the settings for that slice, including any position
#'   keywords that are resolved at render time. An untargeted geom or annotation
#'   keeps its layer index and returns zero rows on that slice.
#' @examples
#' img <- RNifti::asNifti(array(1:18, c(3, 3, 2)))
#' p <- ggbrain() + images(list(z = img)) +
#'   define(centered := z - 9) + slices(c("k = 1", "k = 2")) +
#'   geom_brain("centered", ggplot2::aes(fill = abs(value)), name = "magnitude")
#' built <- ggbrain_build(p)
#' built$slices[c("slice_index", "coord_label")]
#' built$scales
#' ggbrain_slice_data(built, "centered", 1, as_matrix = TRUE)
#' head(ggbrain_layer_data(built, "magnitude", 1))
#' figure <- render(built)
#' @export
ggbrain_build <- function(x) {
  if (!inherits(x, "ggb")) {
    stop("Supply a single ggbrain specification. Build each montage separately.", call. = FALSE)
  }
  needed <- missing_plot_components(x)
  if (length(needed)) {
    stop("Incomplete ggbrain specification. Add ", paste(needed, collapse = ", "), ".", call. = FALSE)
  }

  # The destination owns its cache, even when x has already been rendered.
  plot <- x$ggb_plot$clone()
  plot$slices <- NULL
  volumes <- NULL
  resolved <- x$prepare(plot, volume_callback = function(data) volumes <<- data)
  panels <- lapply(resolved$panels, function(panel) {
    panel$prepared <- lapply(panel$layers, function(layer) {
      if (!layer$is_empty()) layer$prepare_data()
    })
    panel
  })
  layers <- build_layer_table(panels)
  settings <- lapply(panels, function(panel) {
    out <- panel[setdiff(names(panel), c("layers", "region_labels", "prepared", "label_color_scale",
                                         "label_fill_scale", "steps", "guide_plan", "fallback_grid"))]
    if (!is.null(out$annotations)) out$annotations <- Filter(Negate(is.null), out$annotations)
    out
  })
  structure(
    list(volumes = volumes, slices = plot$slices$as_tibble(), layers = layers,
         scales = build_scale_table(panels, layers), panels = settings, clusters = resolved$clusters),
    class = "ggbrain_built", plot = plot, panel_args = panels
  )
}

#' @export
print.ggbrain_built <- function(x, ...) {
  cat("<ggbrain_built>\n",
      "  Slices: ", nrow(x$slices), "\n",
      "  Layers: ", paste(x$layers$name, collapse = ", "), "\n",
      "  Volumes: ", paste(names(x$volumes), collapse = ", "), "\n", sep = "")
  invisible(x)
}

#' @rdname render
#' @export
render.ggbrain_built <- function(x, guides = NULL, ...) {
  rlang::check_dots_empty()
  plot <- attr(x, "plot")$clone()
  panels <- lapply(attr(x, "panel_args"), function(panel) {
    # Panel construction supplies defaults such as text color on local copies.
    panel$region_labels <- lapply(panel$region_labels, function(label) label$clone(deep = TRUE))
    panel
  })
  plot$assemble_panels(panels)
  figure <- plot$plot(guides)
  figure
}

#' @rdname ggbrain_build
#' @export
ggbrain_slice_data <- function(x, image_name = NULL, slice_index = NULL, as_matrix = FALSE) {
  if (inherits(x, "ggb")) {
    # Extracting raw pixels does not require evaluating any aesthetic mappings.
    slices <- x$prepare(plot = x$ggb_plot$clone(), slices_only = TRUE)
    data <- slices$slice_data
  } else {
    checkmate::assert_class(x, "ggbrain_built")
    data <- x$slices$slice_data
  }
  select_slice_data(data, image_name, slice_index, as_matrix)
}

#' @rdname ggbrain_build
#' @export
ggbrain_layer_data <- function(x, layer = 1L, slice = 1L) {
  if (!inherits(x, "ggbrain_built")) x <- ggbrain_build(x)
  if (is.character(layer)) {
    checkmate::assert_string(layer)
    i <- which(x$layers$name == layer)
    if (!length(i)) i <- which(x$layers$source == layer)
    if (length(i) != 1L) {
      stop(if (length(i)) "Ambiguous source '" else "Unknown layer '", layer,
           "'. Choose a layer by name or index from ", paste(x$layers$name, collapse = ", "), ".", call. = FALSE)
    }
    layer <- i
  }
  layer <- checkmate::assert_int(layer, lower = 1L, upper = nrow(x$layers), coerce = TRUE)
  slice <- checkmate::assert_int(slice, lower = 1L, upper = nrow(x$slices), coerce = TRUE)
  x$layers$data[[layer]][[slice]]
}

build_layer_table <- function(panels) {
  first <- panels[[1L]]
  info <- lapply(seq_along(first$steps), function(j) {
    step <- first$steps[[j]]
    k <- step$index
    if (step$type == "annotation") {
      data <- lapply(panels, function(panel) {
        rows <- panel$annotations[[k]]
        # Orientation padding on a sibling slice only trains the axis.
        if (is.null(rows) || !nrow(rows) || all(rows$geom == "blank")) return(tibble::tibble())
        rows
      })
      return(tibble::tibble(
        index = j, name = step$geom, geom = step$geom, source = NA_character_,
        definition = NA_character_, mapping = list(NULL), data = list(data)
      ))
    }
    region <- step$type == "label"
    obj <- if (region) first$region_labels[[k]] else first$layers[[k]]
    geom <- if (region) paste0("region_", obj$geom) else if (inherits(obj, "ggbrain_layer_outline")) "outline" else "brain"
    data <- lapply(panels, function(panel) {
      if (region) {
        label <- panel$region_labels[[k]]
        return(if (is.null(label$data)) tibble::tibble() else label$get_data())
      }
      layer <- panel$layers[[k]]
      if (layer$is_empty()) return(tibble::tibble())
      if (geom == "outline") {
        raster <- panel$prepared[[k]]
        df <- raster$df %||% rbind(raster$df_neg, raster$df_pos)
        df <- df[!is.na(df$value) & !is.na(df[[raster$vcol]]), , drop = FALSE]
        df$.ggbrain_color <- df[[".ggbrain_colour"]] %||% rep(layer$color, nrow(df))
        df$.ggbrain_colour <- NULL
        return(df)
      }
      df <- layer$get_data()
      df$.ggbrain_fill <- if (is.null(layer$fill_column)) rep(layer$fill, nrow(df)) else df[[layer$fill_column]]
      if (!is.null(layer$alpha_scale)) {
        scale <- raster_alpha_scale(layer$alpha_scale)
        df$.ggbrain_alpha_input <- alpha_input(layer)
        df$.ggbrain_alpha <- scale$map(scale$transform(df$.ggbrain_alpha_input))
      }
      if (is.null(df[[".ggbrain_alpha"]])) df$.ggbrain_alpha <- rep(layer$alpha %||% 1, nrow(df))
      df$.ggbrain_alpha[is.na(df$.ggbrain_fill) | is.na(df$.ggbrain_alpha)] <- 0
      if (is.null(layer$fill_column)) df$.ggbrain_alpha[is.na(df$value)] <- 0
      df
    })
    tibble::tibble(
      index = j, name = if (region) geom else obj$name, geom = geom,
      source = if (region) obj$image else obj$source,
      definition = if (region) obj$image else obj$definition,
      mapping = list(obj$mapping), data = list(data)
    )
  })
  result <- dplyr::bind_rows(info)
  result$name <- make.unique(result$name)
  result
}

# Keep only scale domains in the public table. Training a private discrete
# scale preserves user limits, level order, and drop = FALSE across panels.
scale_domain <- function(scale, values = NULL) {
  if (inherits(scale, c("ScaleDiscreteIdentity", "ScaleContinuousIdentity", "AsIs"))) {
    return(list(type = "identity", limits = NULL))
  }
  if (scale$is_discrete()) {
    scale <- scale$clone()
    scale$train(scale$transform(values))
    return(list(type = "discrete", limits = scale$get_limits()))
  }
  # With no finite values, automatic endpoints or a limits function can
  # remain unresolved. An empty domain has no numeric limits.
  limits <- scale$limits
  if (is.function(limits) || anyNA(limits)) limits <- NULL
  list(type = "continuous", limits = limits)
}

build_scale_table <- function(panels, layers) {
  rows <- list()
  add <- function(aesthetic, domain, side = NA_character_) {
    tibble::tibble(slice = i, layer = layers$name[j], aesthetic = aesthetic,
                   side = side, type = domain$type, limits = list(domain$limits))
  }
  for (i in seq_along(panels)) {
    panel <- panels[[i]]
    # A single panel normally lets ggplot2 infer the shared text color domain.
    shared <- panel$label_color_scale
    if (is.null(shared)) {
      defaults <- Filter(function(x) is.null(x$color_scale), panel$region_labels)
      shared <- train_region_scale(defaults)
    }
    # ggplot2::lims() returns a named list of scales.
    if (is.list(shared) && !inherits(shared, "Scale")) shared <- shared$colour
    for (j in layers$index) {
      step <- panel$steps[[j]]
      if (step$type == "annotation") next
      k <- step$index
      df <- layers$data[[j]][[i]]
      if (step$type == "label") {
        label <- panel$region_labels[[k]]
        if (is.null(label$data)) next
        for (aes in c("color", "fill")) {
          if (is.null(label$mapping[[if (aes == "color") "colour" else "fill"]])) next
          values <- df[[paste0(".ggbrain_", aes)]]
          if (is.null(values)) next
          scale <- if (aes == "color") label$color_scale %||% shared else label$fill_scale %||% panel$label_fill_scale
          if (inherits(values, "AsIs")) scale <- values
          # ggplot2 can infer a continuous scale even for all NA_real_ values.
          if (is.null(scale) && is.numeric(values)) {
            scale <- if (aes == "color") ggplot2::scale_color_continuous() else ggplot2::scale_fill_continuous()
          }
          if (!is.null(scale)) rows[[length(rows) + 1L]] <- add(aes, scale_domain(scale, values))
        }
        next
      }
      if (panel$layers[[k]]$is_empty()) next
      raster <- panel$prepared[[k]]
      aesthetic <- if (layers$geom[j] == "outline") "color" else "fill"
      if (isTRUE(raster$bisided)) {
        rows[[length(rows) + 1L]] <- add(aesthetic, scale_domain(raster$fill_scale_neg), "negative")
        rows[[length(rows) + 1L]] <- add(aesthetic, scale_domain(raster$fill_scale_pos), "positive")
      } else if (!is.null(panel$layers[[k]]$fill_column) && !is.null(raster$fill_scale)) {
        rows[[length(rows) + 1L]] <- add(aesthetic, scale_domain(raster$fill_scale, raster$df[[raster$vcol]]))
      }
      if (!is.null(panel$layers[[k]]$data[[".ggbrain_alpha"]])) {
        scale <- panel$layers[[k]]$alpha_scale
        domain <- if (is.null(scale)) {
          list(type = "identity", limits = c(0, 1))
        } else {
          scale_domain(scale, df$.ggbrain_alpha_input)
        }
        rows[[length(rows) + 1L]] <- add("alpha", domain)
      }
    }
  }
  empty <- tibble::tibble(slice = integer(), layer = character(), aesthetic = character(),
                           side = character(), type = character(), limits = list())
  dplyr::bind_rows(empty, rows)
}
