# Alpha is evaluated on the complete display grid. Only pixels retained by
# the fill can train its scale, including when the fill is a fixed color.
alpha_input <- function(layer) {
  data <- layer$data
  x <- data[[".ggbrain_alpha"]]
  x[is.na(data[[layer$fill_column %||% "value"]])] <- NA
  x
}

train_alpha_scale <- function(panels) {
  scale <- panels[[1L]]$alpha_scale$clone()
  inputs <- lapply(panels, alpha_input)
  if (scale$is_discrete()) inputs <- Filter(Negate(is_untyped_na), inputs)
  trained <- train_mapped_scale(scale, inputs)
  # Named manual scales use a limits function that warns about unmatched
  # names. An entirely masked selection has no categories to match.
  if (scale$is_discrete() && is.function(trained$limits) &&
      all(vapply(inputs, function(x) all(is.na(x)), logical(1)))) {
    trained$limits <- character()
  }
  # The panel layers already own private scale clones. Freeze the domain
  # without reevaluating mappings or sharing mutable ggplot2 ranges.
  for (panel in panels) {
    local <- panel$alpha_scale
    local$limits <- trained$limits
    if (is_waiver(local$breaks) && !is_waiver(trained$breaks)) {
      local$breaks <- trained$breaks
    }
  }
}

# In a raster NA opacity can produce an opaque pixel. Mask after ggplot2
# has mapped the statistic, even for identity scales and constant domains.
raster_alpha_scale <- function(scale) {
  parent <- scale$clone()
  # ggplot2 4.x defers its default palette until plot construction. The
  # inspection interface needs the same palette without building a ggplot.
  if (is.null(parent$palette)) parent$palette <- parent$fallback_palette
  ggplot2::ggproto(NULL, parent, map = function(self, x, ...) {
    opacity <- ggplot2::ggproto_parent(parent, self)$map(x, ...)
    if (length(opacity) == 1L && length(x) > 1L) opacity <- rep(opacity, length(x))
    # Non-finite transformed inputs (e.g. log10(0) = -Inf) pass through oob_censor
    # when only.finite = TRUE; mask them transparently unless oob mapped them to a
    # finite opacity (such as oob_squish_any).
    non_finite_input <- is.numeric(x) & !is.finite(x) & !is.finite(opacity)
    opacity[is.na(x) | is.na(opacity) | non_finite_input] <- 0
    if (!is.numeric(opacity) || any(!is.finite(opacity) | opacity < 0 | opacity > 1)) {
      stop("alpha_scale must produce numeric opacity between 0 and 1.", call. = FALSE)
    }
    opacity
  })
}

alpha_guide <- function(scale, show, order, fill) {
  if (!show) scale$guide <- "none"
  scale <- set_default_guide_order(scale, order)
  guide <- scale$guide
  if (is_waiver(guide)) {
    guide <- if (inherits(scale, "ScaleBinned")) ggplot2::guide_bins() else ggplot2::guide_legend()
  } else if (identical(guide, "legend")) {
    guide <- ggplot2::guide_legend()
  } else if (identical(guide, "bins")) {
    guide <- ggplot2::guide_bins()
  }
  if (inherits(guide, "GuideLegend")) {
    params <- guide$params
    params$override.aes$fill <- params$override.aes$fill %||% fill
    params$override.aes$ggbrain_opacity_fill <- params$override.aes$fill
    scale$guide <- ggplot2::ggproto(NULL, guide, params = params)
  }
  scale
}
