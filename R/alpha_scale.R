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
  if (inherits(scale, "ScaleContinuousIdentity")) return(invisible(NULL))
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
    opacity[is.na(x) | is.na(opacity)] <- 0
    if (!is.numeric(opacity) || any(opacity < 0 | opacity > 1)) {
      stop("alpha_scale must produce numeric opacity between 0 and 1.", call. = FALSE)
    }
    opacity
  })
}

alpha_guide <- function(scale, show, order, fill) {
  if (!show) scale$guide <- "none"
  scale <- set_default_guide_order(scale, order)
  guide <- scale$guide
  if (identical(guide, "legend")) guide <- ggplot2::guide_legend()
  if (inherits(guide, "GuideLegend")) {
    params <- guide$params
    params$override.aes$fill <- params$override.aes$fill %||% fill
    params$override.aes$ggbrain_opacity_fill <- params$override.aes$fill
    scale$guide <- ggplot2::ggproto(NULL, guide, params = params)
  }
  scale
}
