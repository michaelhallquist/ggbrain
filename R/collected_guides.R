# patchwork normally draws every legend, then compares the resulting grobs.
# At draw time ggplot2 has already trained and merged guides and applied edits
# to individual panels. For standard colour bars we can compare the full inputs
# to that drawing step instead. Keep just one reference per patchwork assembly.
collect_panel_guides <- function(x) {
  if (!inherits(x, "ggplot") || !inherits(x, "patchwork") ||
      !identical(x$patches$layout$guides, "collect") || length(x) < 2L) {
    return(x)
  }

  # Older ggplot2 versions (3.5.x) lack the S7 namespaced class used for the
  # assemble() fast path, but still use Guides$draw() for guide grobs.
  can_skip_assemble <- inherits(x, "ggplot2::ggplot")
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
    if (!class(panel)[1L] %in% c("ggplot2::ggplot", "gg", "ggplot", "ggbrain_patchwork") ||
        inherits(panel, "patchwork") || !is.function(panel$guides$draw)) next
    panel$guides <- collecting_guides(
      panel$guides,
      duplicate,
      skip_assemble = can_skip_assemble && is.function(panel$guides$assemble)
    )
    x[[i]] <- panel
  }
  x
}

collecting_guides <- function(parent, duplicate, skip_assemble = TRUE) {
  # Give each panel a private ggproto child. Mutating the original Guides
  # would affect later draws, including render(..., guides = "keep").
  tag_guides <- function(grobs, params) {
    grobs <- lapply(grobs, retain_colourbar_positions)
    if (length(grobs) == length(params)) {
      for (i in seq_along(grobs)) attr(grobs[[i]], "ggbrain_order") <- params[[i]]$order
    }
    grobs
  }
  draw <- function(self, ...) {
    grobs <- ggplot2::ggproto_parent(parent, self)$draw(...)
    tag_guides(grobs, self$params)
  }
  if (!isTRUE(skip_assemble)) {
    # ggplot2 3.5 splits guides by position before returning from draw().
    # Apply order and break metadata to the individual grobs in each group.
    return(ggplot2::ggproto(NULL, parent,
      draw = function(self, theme, default_position = "right", ...) {
        groups <- ggplot2::ggproto_parent(parent, self)$draw(theme, default_position, ...)
        positions <- vapply(self$params, function(p) p$position[1L] %||% default_position, character(1))
        for (pos in names(groups)) {
          groups[[pos]] <- tag_guides(groups[[pos]], self$params[positions == pos])
        }
        groups
      }
    ))
  }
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
    draw = draw
  )
}

# Patchwork collects in panel order. A layer (or one sign of a scale) may
# first appear on a later slice. Sort the surviving guides within the montage,
# moving their row heights or column widths with them and leaving gaps intact.
collected_patchwork_grob <- function(x) {
  # Suppress hidden guides on the drawing copy only. In ggplot2 3.5
  # assembling a box at position "none" with a direction can fail.
  if (!inherits(x, "ggplot2::ggplot") && identical(x$patches$layout$guides, "collect") &&
      identical(x$patches$annotation$theme$legend.position, "none")) {
    x <- align_collected_guides(x, ggplot2::theme(legend.position = "none"), standalone = TRUE)
  }
  gt <- patchwork::patchworkGrob(collect_panel_guides(x))
  if (!isTRUE(attr(x, "ggbrain_montage"))) return(gt)
  idx <- which(gt$layout$name == "guide-box")
  if (length(idx) != 1L) return(gt)
  box <- gt$grobs[[idx]]
  ids <- which(box$layout$name == "guides")
  if (length(ids) < 2L) return(gt)

  orders <- vapply(box$grobs[ids], function(g) attr(g, "ggbrain_order") %||% 0L, numeric(1))
  orders[orders == 0] <- 99L
  if (!is.unsorted(orders)) return(gt)
  perm <- order(orders)
  cells <- box$layout[ids, , drop = FALSE]
  if (length(unique(cells$l)) == 1L && all(cells$t == cells$b)) {
    box$heights[cells$t] <- box$heights[cells$t[perm]]
  } else if (length(unique(cells$t)) == 1L && all(cells$l == cells$r)) {
    box$widths[cells$l] <- box$widths[cells$l[perm]]
  } else {
    return(gt)
  }
  box$grobs[ids] <- box$grobs[ids[perm]]
  gt$grobs[[idx]] <- box
  gt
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

# ggplot2 merges and sorts guides by order and hash. When explicit orders
# occupy the last slots, use the same compact ranks on every slice, including
# slices that omit a guide. Only the trained parameters belong to this build.
ranked_guides <- function(parent, ranks) {
  force(ranks)
  ggplot2::ggproto(NULL, parent,
    merge = function(self, ...) {
      self$params <- lapply(self$params, function(p) {
        rank <- match(p$order, ranks)
        if (!is.na(rank)) p$order <- rank
        p
      })
      ggplot2::ggproto_parent(parent, self)$merge(...)
    }
  )
}
