# patchwork normally draws every legend, then compares the resulting grobs.
# At draw time ggplot2 has already trained and merged guides and applied edits
# to individual panels. For standard colour bars we can compare the full inputs
# to that drawing step instead. Keep just one reference per patchwork assembly.
collect_panel_guides <- function(x) {
  # Older ggplot2 versions lack the namespaced class or the assembly hook.
  if (!inherits(x, "ggplot2::ggplot") || !inherits(x, "patchwork") ||
      !identical(x$patches$layout$guides, "collect") || length(x) < 2L) {
    return(x)
  }

  previous <- NULL
  duplicate <- function(params, theme) {
    current <- list(params, theme)
    if (identical(current, previous)) return(TRUE)
    previous <<- current
    FALSE
  }

  for (i in seq_len(length(x))) {
    panel <- x[[i]]
    # Nested layouts, wrapped plots and insets can collect guides separately.
    if (!class(panel)[1L] %in% c("ggplot2::ggplot", "ggbrain_patchwork") ||
        inherits(panel, "patchwork") || !is.function(panel$guides$assemble)) next
    panel$guides <- collecting_guides(panel$guides, duplicate)
    x[[i]] <- panel
  }
  x
}

collecting_guides <- function(parent, duplicate) {
  # Give each panel a private ggproto child. Mutating the original Guides
  # would affect later draws, including render(..., guides = "keep").
  ggplot2::ggproto(NULL, parent,
    assemble = function(self, theme, ...) {
      if (...length() == 0L && length(self$guides) > 0L &&
          length(self$params) == length(self$guides) &&
          all(vapply(self$guides, standard_colourbar, logical(1))) &&
          duplicate(self$params, theme)) {
        return(ggplot2::zeroGrob())
      }
      ggplot2::ggproto_parent(parent, self)$assemble(theme, ...)
    },
    draw = function(self, ...) {
      grobs <- ggplot2::ggproto_parent(parent, self)$draw(...)
      lapply(grobs, retain_colourbar_positions)
    }
  )
}

standard_colourbar <- function(guide) {
  # Custom guides can use drawing methods or state outside the trained params.
  # ggnewscale wraps renamed guides with an available_aes-only ggproto layer.
  fields <- ls(guide, all.names = TRUE)
  if (identical(class(guide)[1L], "GuideColourbar") &&
      setequal(fields, c("available_aes", "super")) &&
      any(grepl("_ggnewscale_", guide$available_aes, fixed = TRUE))) {
    return(standard_colourbar(guide$super()))
  }
  identical(class(guide)[1L], "GuideColourbar") &&
    identical(guide$super(), ggplot2::GuideColourbar) &&
    all(fields %in% c("super", "params", "available_aes"))
}
