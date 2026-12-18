#' Compose complete ggbrain figures
#'
#' Use `a | b` for a row or `a / b` for a column. Parenthesize a composition
#' before adding settings, since `+` binds more tightly than `|`. Both operands
#' can be ggbrain figures or compositions. An ordinary ggplot can also appear
#' on either side. Each montage keeps its own slice layout, labels and legends.
#'
#' @param e1,e2 Figures to arrange. For `+` and `&`, the left operand is a
#'   composition and the right operand is a figure setting or shared theme.
#' @details
#' Add [ggplot2::labs()], [patchwork::plot_annotation()], [patchwork::plot_layout()],
#' [theme_figure()], or a theme with `+` to style the combined figure. Use
#' [theme_slices()] (with `+` or `&`) to style slice panels across child montages
#' without altering montage or outer figure titles, and `& theme_figure()` to style
#' outer and child figure annotations without altering slice panels. Use `&` with a
#' theme to also style its children; explicit `theme(legend.position = "none")` settings
#' on a child are preserved when `&` repositions legends, while
#' `& theme(legend.position = "none")` still hides legends across all children.
#' Slice-specific `theme_custom` settings still win. Add brain layers to the
#' individual specifications before combining them.
#'
#' Repeat an operator to extend a row or column. A group with its own figure
#' annotations or theme stays together when nested, and montage titles,
#' subtitles, and captions align to the outer cell edges across rows and
#' columns regardless of slice aspect ratio. Outer tags label whole montages.
#' Use `plot_layout(guides = "collect")` (or `render(x, guides = "collect")`) to
#' collect and deduplicate matching legends across composed montages. The outer
#' legend position and direction orient collected colour bars, even if children
#' used different positions. For example, use `+ theme(legend.position = "bottom")`
#' to put the collected legends below the figure. A montage with a blank legend
#' background carries its slice background behind the collected legend when it
#' differs from the outer figure background, and matching legends shared across
#' montages and ordinary ggplots deduplicate when drawn.
#' Children that explicitly set `plot_layout(guides = "keep")` keep their
#' internal legends.
#'
#' When a standalone patchwork of ordinary ggplots is the left operand and the
#' outer operator changes direction (for example `(g1 | g2) / brain` or
#' `(g1 / g2) | brain`), patchwork can take over dispatch on ggplot2 4.x. Use
#' `patchwork::wrap_elements(panel = group) / brain` in that case. Ordinary
#' ggplots, same-direction chains, and rendered ggbrain figures work directly on
#' either side.
#' @return A lazy `ggbrain_composition`. Print or save it directly with
#'   [ggplot2::ggsave()], or use [render()] to obtain a patchwork.
#' @examples
#' img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
#' base <- ggbrain(images = list(stat = img)) + geom_brain("stat")
#' a <- base + slices("k=1") + ggplot2::labs(title = "Inferior")
#' b <- base + slices("k=2") + ggplot2::labs(title = "Superior")
#' pair <- (a | b) + ggplot2::labs(title = "Two views")
#' pair & ggplot2::theme(legend.position = "bottom")
#' @name ggbrain_composition
NULL

# A plain list gives compositions copy-on-modify semantics. Keep the plots
# unbuilt until display, and render each R6 specification on a private copy.
compose_figures <- function(e1, e2, direction) {
  children <- function(x) {
    if (inherits(x, "ggbrain_composition")) {
      if (identical(x$direction, direction) && !length(x$components) && !length(x$shared)) {
        return(x$plots)
      }
    } else if (inherits(x, "ggb")) {
      if (identical(x$action, "render")) {
        stop("Cannot compose a render() component. Use + render() after composing figures.", call. = FALSE)
      }
      needed <- missing_plot_components(x)
      if (length(needed)) {
        stop("Cannot compose an incomplete ggbrain figure. Add ",
             paste(needed, collapse = ", "), " first.", call. = FALSE)
      }
    } else if (!inherits(x, "ggplot")) {
      stop("Both sides of | or / must be ggbrain figures, compositions or ggplots.", call. = FALSE)
    }
    list(x)
  }

  structure(list(plots = c(children(e1), children(e2)), direction = direction,
                 components = list(), shared = list()), class = "ggbrain_composition")
}

#' @rdname ggbrain_composition
#' @export
`|.ggb` <- function(e1, e2) compose_figures(e1, e2, "row")

#' @rdname ggbrain_composition
#' @export
`/.ggb` <- function(e1, e2) compose_figures(e1, e2, "column")

#' @rdname ggbrain_composition
#' @export
`|.ggbrain_composition` <- `|.ggb`

#' @rdname ggbrain_composition
#' @export
`/.ggbrain_composition` <- `/.ggb`

#' @exportS3Method chooseOpsMethod ggbrain_composition
chooseOpsMethod.ggbrain_composition <- function(x, y, mx, my, cl, reverse) {
  identical(mx, `+.ggbrain_composition`) || identical(mx, `&.ggbrain_composition`) ||
    identical(mx, `|.ggb`) || identical(mx, `/.ggb`)
}

# A rendered ggbrain plot also inherits S7's preference for its own
# operator. Let the unrendered operand handle mixed composition and + errors.
#' @exportS3Method chooseOpsMethod ggbrain_patchwork
chooseOpsMethod.ggbrain_patchwork <- function(x, y, mx, my, cl, reverse) {
  if (identical(my, `|.ggb`) || identical(my, `/.ggb`) ||
      identical(my, `+.ggb`) || identical(my, `+.ggbrain_composition`)) {
    return(FALSE)
  }
  NextMethod()
}

# S7 selects the left ggplot's operator before consulting the right operand.
# Patchwork implements ggplot | x and ggplot / x as ggplot + x followed by
# plot_layout(nrow = 1) or plot_layout(ncol = 1), except when a left patchwork
# already has nrow == 1 (for |) or ncol == 1 (for /), in which case patchwork
# calls e1 + e2 without a trailing plot_layout(). Infer that direction here,
# and defer direction for plain ggplots until plot_layout() arrives.
#' @export
ggplot_add.ggb <- function(object, plot, ...) {
  direction <- NULL
  if (inherits(plot, "patchwork")) {
    layout <- plot$patches$layout
    if (isTRUE(layout$ncol == 1) && is.null(layout$nrow)) {
      direction <- "column"
    } else if (isTRUE(layout$nrow == 1) && is.null(layout$ncol)) {
      direction <- "row"
    }
  }
  compose_figures(plot, object, direction)
}

#' @export
ggplot_add.ggbrain_composition <- ggplot_add.ggb

is_pure_component_ggb <- function(x) {
  inherits(x, "ggb") &&
    is.null(x$action) &&
    is.null(x$ggb_slices) &&
    is.null(x$ggb_cluster_stats) &&
    is.null(x$ggb_contrasts) &&
    (is.null(x$ggb_images) || !length(x$ggb_images$get_image_names())) &&
    is.null(x$ggb_layers) &&
    is.null(x$ggb_image_labels) &&
    is.null(x$ggb_annotations) &&
    is.null(x$ggb_region_labels) &&
    is.null(x$ggb_target_resolution) &&
    is.null(x$ggb_plot$title) &&
    length(x$ggb_plot$components) > 0L &&
    all(vapply(x$ggb_plot$components, inherits, logical(1L),
               c("theme", "ggbrain_scoped_theme", "plot_annotation", "plot_layout")))
}

extract_scoped_themes <- function(themes, classes) {
  lapply(
    Filter(function(el) inherits(el, classes), themes),
    function(el) if (inherits(el, "ggbrain_scoped_theme")) el$theme else el
  )
}

#' @rdname ggbrain_composition
#' @export
`+.ggbrain_composition` <- function(e1, e2) {
  if (!inherits(e1, "ggbrain_composition")) {
    stop("Use | or / to combine figures.", call. = FALSE)
  }
  if (inherits(e2, c("ggbrain_composition", "ggplot"))) {
    stop("Use | or / to combine figures.", call. = FALSE)
  }
  if (inherits(e2, "ggb")) {
    if (identical(e2$action, "render")) {
      return(do.call(render, c(list(x = e1), e2$ggb_render_args)))
    }
    if (is_pure_component_ggb(e2)) {
      for (comp in e2$ggb_plot$components) {
        if (inherits(comp, "ggbrain_slice_theme")) {
          e1$shared <- c(e1$shared, list(comp))
        } else {
          e1$components <- c(e1$components, list(comp))
        }
      }
      return(e1)
    }
    stop("Add brain layers to individual figures before composing them with | or /.", call. = FALSE)
  }
  component <- figure_component(e2)
  if (is.null(e1$direction) && !length(e1$components) && inherits(component, "plot_layout")) {
    if (identical(component, patchwork::plot_layout(nrow = 1))) {
      return(compose_figures(e1$plots[[1]], e1$plots[[2]], "row"))
    }
    if (identical(component, patchwork::plot_layout(ncol = 1))) {
      return(compose_figures(e1$plots[[1]], e1$plots[[2]], "column"))
    }
  }
  e1$components <- c(e1$components, list(component))
  e1
}

#' @rdname ggbrain_composition
#' @export
`&.ggbrain_composition` <- function(e1, e2) {
  if (!inherits(e1, "ggbrain_composition")) {
    stop("Use & with a ggplot2 theme, theme_figure(), or theme_slices() to style all figures.", call. = FALSE)
  }
  if (inherits(e2, "theme")) {
    e1$shared <- c(e1$shared, list(e2))
    return(e1 + e2)
  }
  if (is_pure_component_ggb(e2) &&
      all(vapply(e2$ggb_plot$components, inherits, logical(1L), c("theme", "ggbrain_scoped_theme")))) {
    for (comp in e2$ggb_plot$components) {
      e1$shared <- c(e1$shared, list(comp))
      if (!inherits(comp, "ggbrain_slice_theme")) {
        e1$components <- c(e1$components, list(comp))
      }
    }
    return(e1)
  }
  stop("Use & with a ggplot2 theme, theme_figure(), or theme_slices() to style all figures.", call. = FALSE)
}

# Apply themes to the outer annotation only. Shared themes are already
# applied to each child, beneath local slice overrides.
apply_figure_components <- function(pp, components, guides) {
  explicit_leg <- attr(pp$patches$annotation$theme, "ggbrain_explicit_legend")
  for (component in components) {
    if (inherits(component, "ggbrain_slice_theme")) next
    comp_theme <- NULL
    reset_ann <- FALSE
    if (inherits(component, "ggbrain_figure_theme")) {
      comp_theme <- component$theme
      component <- patchwork::plot_annotation(theme = comp_theme)
    } else if (inherits(component, "theme")) {
      comp_theme <- component
      component <- patchwork::plot_annotation(theme = comp_theme)
    } else if (inherits(component, "plot_annotation")) {
      if (is.null(component$theme)) {
        reset_ann <- TRUE
      } else if (inherits(component$theme, "theme")) {
        comp_theme <- component$theme
      }
    }
    pp <- pp + component
    if (reset_ann) {
      explicit_leg <- NULL
    } else if (!is.null(comp_theme)) {
      explicit_leg <- merge_explicit_legend(explicit_leg, comp_theme)
    }
  }
  ann_theme <- pp$patches$annotation$theme
  if (isTRUE(attr(ann_theme, "complete")) && inherits(explicit_leg, "theme") && length(explicit_leg)) {
    attr(pp$patches$annotation$theme, "ggbrain_explicit_legend") <- explicit_leg
  }
  if (!is.null(guides)) pp <- pp + patchwork::plot_layout(guides = guides)
  pp
}

as_ggbrain_patchwork <- function(pp) {
  class(pp) <- c("ggbrain_patchwork", class(pp))
  ggplot2::set_last_plot(pp)
  pp
}

# Apply inherited themes last, except where a child has explicitly hidden its
# legend. A complete theme or a later position can reset an earlier choice.
# On a ggb specification, plot_annotation(theme = ...) and theme_figure() style
# only the figure annotation and do not un-hide slice-level legend suppression.
inherit_figure_themes <- function(components, themes, include_slices = FALSE) {
  if (!length(themes)) return(components)
  current <- ggplot2::theme()
  slice_current <- ggplot2::theme()
  for (el in components) {
    if (inherits(el, "theme")) {
      current <- current + el
      if (include_slices) slice_current <- slice_current + el
    } else if (inherits(el, "ggbrain_figure_theme")) {
      current <- current + el$theme
    } else if (inherits(el, "ggbrain_slice_theme")) {
      if (include_slices) slice_current <- slice_current + el$theme
    } else if (inherits(el, "plot_annotation")) {
      if (is.null(el$theme)) {
        current <- ggplot2::theme()
      } else if (inherits(el$theme, "theme")) {
        current <- current + el$theme
      }
    }
  }
  # Restore suppression only in the scope where it was set. A figure may
  # hide collected guides while keeping its individual panel guides visible.
  if (identical(current$legend.position, "none")) {
    themes <- c(themes, list(scoped_theme(ggplot2::theme(legend.position = "none"), "figure")))
  }
  if (include_slices && identical(slice_current$legend.position, "none")) {
    themes <- c(themes, list(scoped_theme(ggplot2::theme(legend.position = "none"), "slice")))
  }
  c(components, themes)
}

# Patchwork 1.3.0 predates ggplot2's S7 dispatch for &. Use the public
# indexing and addition methods to theme already-compiled plots too.
theme_compiled_figure <- function(x, themes, in_montage = FALSE) {
  if (!length(themes)) return(x)
  if (!inherits(x, "patchwork")) {
    # A compiled composition stores its montages inside wrap_elements().
    if (inherits(x, "ggbrain_wrapped_patch")) {
      grobs <- attr(x, "grobs")
      grobs$panel <- theme_compiled_figure(grobs$panel, themes, in_montage = FALSE)
      attr(x, "grobs") <- grobs
      wrapper_themes <- extract_scoped_themes(themes, c("theme", "ggbrain_figure_theme"))
      if (length(wrapper_themes)) {
        hidden <- identical(x$theme$legend.position, "none")
        x <- x + wrapper_themes
        if (hidden) x <- x + ggplot2::theme(legend.position = "none")
      }
      return(x)
    }
    target_classes <- if (isTRUE(in_montage)) {
      c("theme", "ggbrain_slice_theme")
    } else {
      c("theme", "ggbrain_figure_theme")
    }
    panel_themes <- extract_scoped_themes(themes, target_classes)
    if (!length(panel_themes)) return(x)
    hidden <- identical(x$theme$legend.position, "none")
    custom <- if (in_montage) attr(x, "ggbrain_theme_custom")
    x <- x + panel_themes
    if (!is.null(custom)) x <- x + custom
    if (hidden) x <- x + ggplot2::theme(legend.position = "none")
    return(x)
  }
  is_montage <- isTRUE(attr(x, "ggbrain_montage"))
  for (i in seq_len(length(x))) {
    x[[i]] <- theme_compiled_figure(x[[i]], themes, in_montage = is_montage)
  }
  fig_themes <- Filter(function(el) inherits(el, c("theme", "ggbrain_figure_theme")), themes)
  if (length(fig_themes)) {
    ann_hidden <- identical(x$patches$annotation$theme$legend.position, "none")
    x <- apply_figure_components(x, fig_themes, NULL)
    if (ann_hidden) {
      x <- apply_figure_components(x, list(ggplot2::theme(legend.position = "none")), NULL)
    }
  }
  x
}

# A direction supplied directly to guide_colourbar() takes precedence over
# theme settings. Override only the local copy, retaining breaks, order, etc.
align_colour_bars <- function(plot) {
  guides <- plot$guides$guides
  for (scale in plot$scales$scales) {
    if (!inherits(scale$guide, "GuideColourbar")) next
    for (aes in scale$aesthetics) {
      if (is.null(guides[[aes]])) guides[[aes]] <- scale$guide
    }
  }
  overrides <- list()
  for (aes in names(guides)) {
    guide <- guides[[aes]]
    if (!inherits(guide, "GuideColourbar")) next
    params <- guide$params
    if (is.null(params$direction) && is.null(params$position)) next
    params$direction <- params$position <- NULL
    overrides[[aes]] <- ggplot2::ggproto(NULL, guide, params = params)
  }
  if (length(overrides)) plot <- plot + ggplot2::guides(overrides)
  plot
}

normalize_rgba <- function(col) {
  if (is.null(col) || !length(col)) return(NULL)
  val <- col[1L]
  if (is.na(val) || (is.character(val) && !nzchar(val))) return(NULL)
  rgba <- tryCatch(grDevices::col2rgb(val, alpha = TRUE)[, 1L], error = function(e) NULL)
  if (is.null(rgba) || rgba[["alpha"]] == 0L) return(NULL)
  unname(as.integer(rgba))
}

same_color <- function(x, y) {
  rx <- normalize_rgba(x)
  ry <- normalize_rgba(y)
  !is.null(rx) && !is.null(ry) && identical(rx, ry)
}

# A rendered montage can move between canvases. Undo only the values we
# supplied on the last pass, preserving any subsequent user edits.
align_guide_backdrop <- function(plot, outer_bg) {
  previous <- attr(plot, "ggbrain_guide_backdrop")
  for (name in names(previous)) {
    if (identical(plot$theme[[name]], previous[[name]]$applied)) {
      plot$theme[[name]] <- previous[[name]]$original
    }
  }
  attr(plot, "ggbrain_guide_backdrop") <- NULL
  if (!inherits(ggplot2::calc_element("legend.background", plot$theme), "element_blank")) return(plot)
  bg <- ggplot2::calc_element("plot.background", plot$theme)$fill
  if (is.null(bg) || is.na(bg) || same_color(bg, outer_bg)) return(plot)

  backdrop <- ggplot2::theme(legend.background = ggplot2::element_rect(fill = bg, colour = NA))
  if (identical(plot$theme$legend.margin, ggplot2::margin())) {
    backdrop$legend.margin <- ggplot2::margin(3, 4, 3, 4)
  }
  original <- plot$theme
  plot <- plot + backdrop
  changes <- list()
  for (name in names(backdrop)) {
    changes[[name]] <- list(original = original[[name]], applied = plot$theme[[name]])
  }
  attr(plot, "ggbrain_guide_backdrop") <- changes
  plot
}

# Patchwork compares already drawn guides. Train each participating plot at
# the destination position so horizontal and vertical colour bars agree.
align_collected_guides <- function(pp, legend_theme, outer_bg = NULL, standalone = FALSE) {
  if (identical(pp$patches$layout$guides, "keep")) return(pp)
  if (identical(pp$patches$annotation$theme$legend.position, "none")) {
    legend_theme <- ggplot2::theme(legend.position = "none")
  }
  montage <- isTRUE(attr(pp, "ggbrain_montage"))
  # The intermediate guide box also determines the viewport of each key.
  pp <- pp + patchwork::plot_annotation(theme = legend_theme)
  for (i in seq_len(length(pp))) {
    child <- pp[[i]]
    if (inherits(child, "patchwork")) {
      # Layout-only groups are native patchworks. Let their guides pass up
      # to this collector instead of assembling a second guide box locally.
      if (identical(child$patches$layout$guides, "collect")) {
        child <- child + patchwork::plot_layout(guides = "auto")
      }
      child <- align_collected_guides(child, legend_theme, outer_bg, standalone)
    } else if (inherits(child, "ggbrain_wrapped_patch")) {
      grobs <- attr(child, "grobs")
      grobs$panel <- align_collected_guides(grobs$panel, legend_theme, outer_bg, standalone)
      attr(child, "grobs") <- grobs
    } else if (!inherits(child, "patch") && !identical(child$theme$legend.position, "none")) {
      child <- child + legend_theme
      # Only a cross-panel collector overrides explicit guide directions.
      if (!standalone) child <- align_colour_bars(child)
      if (montage) child <- align_guide_backdrop(child, outer_bg)
    }
    pp[[i]] <- child
  }
  if (!standalone) attr(pp, "ggbrain_guide_aligned") <- TRUE
  pp
}

extract_figure_legend_theme <- function(th) {
  if (is.null(th) || !inherits(th, "theme")) return(ggplot2::theme())
  if (isTRUE(attr(th, "complete"))) {
    # Do not copy a complete theme's default legend.* elements (such as
    # legend.background) onto slice panels; retain position/direction and any
    # explicit legend.* overrides merged alongside it.
    res <- ggplot2::theme()
    if (!is.null(th$legend.position)) res <- res + ggplot2::theme(legend.position = th$legend.position)
    if (!is.null(th$legend.direction)) res <- res + ggplot2::theme(legend.direction = th$legend.direction)
    explicit <- attr(th, "ggbrain_explicit_legend")
    if (inherits(explicit, "theme") && length(explicit)) res <- res + explicit
    return(res)
  }
  nms <- grep("^legend\\.", names(th), value = TRUE)
  if (!length(nms)) return(ggplot2::theme())
  vals <- stats::setNames(lapply(nms, function(nm) th[[nm]]), nms)
  do.call(ggplot2::theme, vals)
}

merge_explicit_legend <- function(prev, incoming) {
  if (is.null(incoming) || !inherits(incoming, "theme")) return(prev)
  if (isTRUE(attr(incoming, "complete"))) {
    explicit <- attr(incoming, "ggbrain_explicit_legend")
    return(if (inherits(explicit, "theme")) explicit else ggplot2::theme())
  }
  inc_leg <- extract_figure_legend_theme(incoming)
  if (!length(inc_leg)) return(prev)
  if (is.null(prev) || !length(prev)) inc_leg else prev + inc_leg
}

prepare_composition_guides <- function(pp) {
  if (!identical(pp$patches$layout$guides, "collect")) return(pp)
  ann_theme <- pp$patches$annotation$theme
  outer <- ggplot2::theme_get() + ann_theme
  leg_theme <- extract_figure_legend_theme(ann_theme)

  standalone <- isTRUE(attr(pp, "ggbrain_montage"))
  if (standalone) {
    # A hidden figure legend must not suppress slice guides if the layout
    # subsequently changes to guides = "keep".
    if (identical(ann_theme$legend.position, "none") || !length(leg_theme)) return(pp)
    settings <- leg_theme
  } else {
    settings <- ggplot2::theme(legend.position = outer$legend.position, legend.direction = outer$legend.direction)
    if (length(leg_theme)) settings <- settings + leg_theme
  }

  outer_bg <- resolve_patchwork_bg(pp) %||% ggplot2::calc_element("plot.background", outer)$fill
  key <- list(theme = settings, background = outer_bg)
  if (identical(attr(pp, "ggbrain_guide_theme"), key)) return(pp)
  explicit_leg <- attr(ann_theme, "ggbrain_explicit_legend")
  pp <- align_collected_guides(pp, settings, outer_bg, standalone)
  if (isTRUE(attr(pp$patches$annotation$theme, "complete")) &&
      inherits(explicit_leg, "theme") && length(explicit_leg)) {
    attr(pp$patches$annotation$theme, "ggbrain_explicit_legend") <- explicit_leg
  }
  attr(pp, "ggbrain_guide_theme") <- key
  pp
}

extract_grob_labels <- function(g) {
  if (is.null(g) || inherits(g, "zeroGrob")) return(list())
  if (inherits(g, "text")) return(list(g$label))
  children <- if (inherits(g, "gtable")) g$grobs else if (inherits(g, "gTree")) as.list(g$children) else list()
  unlist(lapply(children, extract_grob_labels), recursive = FALSE, use.names = FALSE)
}

# Compare positions along the bar, ignoring perpendicular offsets from text
# margins and tick lengths. A shared palette and labels can span different limits.
colourbar_positions <- function(g) {
  if (!inherits(g, "gtable")) return(NULL)
  bar_idx <- which(g$layout$name == "bar")
  if (length(bar_idx) != 1L) return(NULL)
  bar <- g$grobs[[bar_idx]]
  if (!inherits(bar, "rastergrob") || is.null(bar$raster)) return(NULL)
  axis <- if (ncol(bar$raster) > nrow(bar$raster)) "x" else "y"
  positions <- function(grob) {
    if (inherits(grob, "gTree")) {
      return(unlist(lapply(grob$children, positions), use.names = FALSE))
    }
    as.character(grob[[axis]])
  }
  idx <- which(grepl("^label-|^ticks$", g$layout$name))
  unname(lapply(g$grobs[idx], positions))
}

# Patchwork reduces relative grid units to absolute sizes when it compares
# guides. Preserve the positions as strings on both ordinary and wrapped
# plots so distinct scales survive until the final guide comparison.
retain_colourbar_positions <- function(guide) {
  positions <- colourbar_positions(guide)
  if (!is.null(positions)) guide$ggbrain_break_positions <- positions
  guide
}

extract_rect_keys <- function(g, key_idx) {
  if (!length(key_idx)) return(NULL)
  nms <- g$layout$name
  cells <- unique(g$layout[key_idx, c("t", "l"), drop = FALSE])
  cells <- cells[order(cells$t, cells$l), , drop = FALSE]
  keys <- vector("list", nrow(cells))

  for (ci in seq_len(nrow(cells))) {
    cell_idx <- key_idx[g$layout$t[key_idx] == cells$t[ci] & g$layout$l[key_idx] == cells$l[ci]]
    fg <- list()
    for (idx in cell_idx) {
      gr <- g$grobs[[idx]]
      if (inherits(gr, "zeroGrob")) next
      if (inherits(gr, "gTree")) {
        for (ch in gr$children) {
          if (inherits(ch, "zeroGrob") || grepl("^legend\\.key", ch$name %||% "")) next
          fg <- c(fg, list(ch))
        }
      } else if (!grepl("(^|[- ])bg$", nms[idx])) {
        fg <- c(fg, list(gr))
      }
    }
    if (length(fg) != 1L || !inherits(fg[[1L]], "rect")) return(NULL)
    gp <- fg[[1L]]$gp
    fill_rgba <- normalize_rgba(gp$fill)
    col_rgba <- normalize_rgba(gp$col)
    keys[[ci]] <- list(
      fill = fill_rgba,
      col = col_rgba,
      lwd = if (!is.null(col_rgba)) gp$lwd else NULL,
      lty = if (!is.null(col_rgba)) as.character(gp$lty %||% 1L) else NULL
    )
  }

  list(
    n_rows = length(unique(cells$t)),
    n_cols = length(unique(cells$l)),
    keys = keys
  )
}

guide_signature <- function(g, outer_bg = NULL) {
  if (!inherits(g, "gtable") || !nrow(g$layout)) return(NULL)
  nms <- g$layout$name

  # Preserve guides with distinct non-matching backdrops (e.g., dark slice on white chart).
  bg <- NULL
  bg_idx <- which(nms == "background")
  if (length(bg_idx)) {
    bg_grob <- g$grobs[[bg_idx[1L]]]
    if (!inherits(bg_grob, "zeroGrob") && !is.null(bg_grob$gp$fill)) {
      bg_rgba <- normalize_rgba(bg_grob$gp$fill)
      if (!is.null(bg_rgba) && !identical(bg_rgba, normalize_rgba(outer_bg))) {
        bg <- bg_rgba
      }
    }
  }

  title_idx <- which(nms == "title")
  title_labs <- if (length(title_idx)) {
    unlist(lapply(g$grobs[title_idx], extract_grob_labels), recursive = FALSE, use.names = FALSE)
  } else {
    list()
  }

  lab_idx <- which(grepl("^label-", nms))
  if (length(lab_idx)) {
    lab_ord <- order(g$layout$t[lab_idx], g$layout$l[lab_idx])
    lab_idx <- lab_idx[lab_ord]
  }
  labels <- unlist(lapply(g$grobs[lab_idx], extract_grob_labels), recursive = FALSE, use.names = FALSE)

  # Continuous colourbar signature: identical raster colours, dimensions, title, labels, backdrop.
  bar_idx <- which(nms == "bar")
  if (length(bar_idx) == 1L) {
    bar <- g$grobs[[bar_idx]]
    if (!inherits(bar, "rastergrob") || is.null(bar$raster)) return(NULL)
    return(list(
      kind = "colorbar",
      title = title_labs,
      labels = labels,
      positions = g$ggbrain_break_positions %||% colourbar_positions(g),
      dim = dim(bar$raster),
      raster = as.character(bar$raster),
      bg = bg
    ))
  }

  # Binned rectangle-key legend (e.g. guide_bins() for scale_alpha_binned()).
  keys_idx <- which(nms == "keys")
  if (length(keys_idx) == 1L && inherits(g$grobs[[keys_idx]], "gtable")) {
    ktbl <- g$grobs[[keys_idx]]
    rect_keys <- extract_rect_keys(ktbl, which(grepl("^key", ktbl$layout$name)))
    if (is.null(rect_keys)) return(NULL)
    return(list(
      kind = "binned_rect",
      title = title_labs,
      labels = labels,
      n_rows = rect_keys$n_rows,
      n_cols = rect_keys$n_cols,
      keys = rect_keys$keys,
      has_axis = any(nms == "axis_line"),
      has_ticks = any(nms == "ticks"),
      bg = bg
    ))
  }

  # Discrete rectangle-key legend (solid fills from geom_brain/geom_col/geom_tile or
  # hollow stroked keys from geom_outline). Other glyph types (points, lines, multi-layer)
  # return NULL and fall back to patchwork's exact grob equality check.
  rect_keys <- extract_rect_keys(g, which(grepl("^key-", nms)))
  if (is.null(rect_keys)) return(NULL)

  list(
    kind = "discrete_rect",
    title = title_labs,
    labels = labels,
    n_rows = rect_keys$n_rows,
    n_cols = rect_keys$n_cols,
    keys = rect_keys$keys,
    bg = bg
  )
}

# Deduplicate semantically identical collected legends (e.g. a ggbrain fill
# legend and an ordinary ggplot2 geom_col() legend sharing the same scale, or
# matching colourbars across different theme margins) while keeping distinct
# glyphs (such as hollow outlines vs. solid fills) and contrasting backdrops separate.
deduplicate_collected_guides <- function(gt, outer_bg = NULL) {
  if (!inherits(gt, "gtable")) return(gt)
  gb_idx <- which(gt$layout$name == "guide-box")
  if (length(gb_idx) != 1L) return(gt)
  gb <- gt$grobs[[gb_idx]]
  if (!inherits(gb, "gtable")) return(gt)

  g_idx <- which(gb$layout$name == "guides")
  if (length(g_idx) < 2L) return(gt)

  sigs <- lapply(gb$grobs[g_idx], guide_signature, outer_bg = outer_bg)
  drop <- logical(length(g_idx))
  for (i in seq_along(g_idx)) {
    if (is.null(sigs[[i]])) next
    for (j in seq_len(i - 1L)) {
      if (!drop[j] && identical(sigs[[i]], sigs[[j]])) {
        drop[i] <- TRUE
        break
      }
    }
  }
  if (!any(drop)) return(gt)

  gl <- gb$layout[g_idx, , drop = FALSE]
  vertical <- length(unique(gl$l)) == 1L && all(gl$t == gl$b)
  horizontal <- length(unique(gl$t)) == 1L && all(gl$l == gl$r)
  if (!vertical && !horizontal) return(gt)

  bg_mask <- gb$layout$name == "legend.box.background"
  if (vertical) {
    kept_rows <- gl$t[!drop]
    drop_rows <- gl$t[drop]
    spacer_rows <- setdiff(drop_rows - 1L, c(kept_rows, drop_rows))
    spacer_rows <- spacer_rows[vapply(spacer_rows, function(r) {
      r >= 1L && !any(!bg_mask & gb$layout$t <= r & gb$layout$b >= r)
    }, logical(1L))]
    rows <- sort(unique(c(spacer_rows, drop_rows)))
    gb <- gb[-rows, ]
    kept_idx <- which(gb$layout$name == "guides")
    if (length(kept_idx)) {
      col_i <- gb$layout$l[kept_idx[1L]]
      gb$widths[col_i] <- do.call(grid::unit.pmax, lapply(gb$grobs[kept_idx], function(x) sum(x$widths)))
    }
  } else {
    kept_cols <- gl$l[!drop]
    drop_cols <- gl$l[drop]
    spacer_cols <- setdiff(drop_cols - 1L, c(kept_cols, drop_cols))
    spacer_cols <- spacer_cols[vapply(spacer_cols, function(c) {
      c >= 1L && !any(!bg_mask & gb$layout$l <= c & gb$layout$r >= c)
    }, logical(1L))]
    cols <- sort(unique(c(spacer_cols, drop_cols)))
    gb <- gb[, -cols]
    kept_idx <- which(gb$layout$name == "guides")
    if (length(kept_idx)) {
      row_i <- gb$layout$t[kept_idx[1L]]
      gb$heights[row_i] <- do.call(grid::unit.pmax, lapply(gb$grobs[kept_idx], function(x) sum(x$heights)))
    }
  }

  gt$grobs[[gb_idx]] <- gb
  loc <- gt$layout[gb_idx, , drop = FALSE]
  if (loc$l == loc$r && !identical(as.character(gt$widths[loc$l]), "1null")) {
    gt$widths[loc$l] <- sum(gb$widths)
  }
  if (loc$t == loc$b && !identical(as.character(gt$heights[loc$t]), "1null")) {
    gt$heights[loc$t] <- sum(gb$heights)
  }
  gt
}

extract_patchwork_guides <- function(gt) {
  if (!inherits(gt, "gtable")) return(list(gtable = gt, guides = NULL))
  gb_idx <- which(gt$layout$name == "guide-box")
  if (length(gb_idx) != 1L) return(list(gtable = gt, guides = NULL))

  gb <- gt$grobs[[gb_idx]]
  loc <- gt$layout[gb_idx, , drop = FALSE]
  guides <- if (inherits(gb, "gtable")) {
    Filter(function(el) !inherits(el, "zeroGrob"), gb$grobs[gb$layout$name == "guides"])
  } else {
    NULL
  }

  gt$layout <- gt$layout[-gb_idx, , drop = FALSE]
  gt$grobs <- gt$grobs[-gb_idx]

  p_loc <- gt$layout[gt$layout$name == "panel-area", , drop = FALSE]
  if (nrow(p_loc) == 1L) {
    non_bg <- gt$layout[!grepl("^background|^panel-area", gt$layout$name), , drop = FALSE]
    zero_row_if_empty <- function(r) {
      if (r >= 1L && r <= nrow(gt) && !any(non_bg$t <= r & non_bg$b >= r)) {
        gt$heights[r] <<- grid::unit(0, "mm")
      }
    }
    zero_col_if_empty <- function(c) {
      if (c >= 1L && c <= ncol(gt) && !any(non_bg$l <= c & non_bg$r >= c)) {
        gt$widths[c] <<- grid::unit(0, "mm")
      }
    }
    if (loc$l == loc$r && loc$l > p_loc$r) {
      zero_col_if_empty(loc$l)
      zero_col_if_empty(loc$l - 1L)
    } else if (loc$l == loc$r && loc$r < p_loc$l) {
      zero_col_if_empty(loc$r)
      zero_col_if_empty(loc$r + 1L)
    } else if (loc$t == loc$b && loc$t > p_loc$b) {
      zero_row_if_empty(loc$t)
      zero_row_if_empty(loc$t - 1L)
    } else if (loc$t == loc$b && loc$b < p_loc$t) {
      zero_row_if_empty(loc$b)
      zero_row_if_empty(loc$b + 1L)
    }
  }

  list(gtable = gt, guides = guides)
}

#' @exportS3Method patchwork::patchGrob ggbrain_wrapped_patch
patchGrob.ggbrain_wrapped_patch <- function(x, guides = "auto") {
  grobs <- attr(x, "grobs")
  panel <- grobs$panel
  collected <- NULL

  if (inherits(panel, "patchwork")) {
    keep_internal <- identical(panel$patches$layout$guides, "keep")
    if (identical(guides, "collect") && !keep_internal) {
      # Ensure nested compositions also collect their children's guides so they
      # bubble up into the outer composition's collected guide box.
      if (!identical(panel$patches$layout$guides, "collect")) {
        panel <- panel + patchwork::plot_layout(guides = "collect")
      }
      # If patchworkGrob() is called directly after adding plot_layout(guides = "collect")
      # post-render, align unaligned panels so mixed orientations never fail comparison.
      if (!isTRUE(attr(panel, "ggbrain_guide_aligned"))) {
        outer <- ggplot2::theme_get()
        outer_bg <- ggplot2::calc_element("plot.background", outer)$fill
        panel <- align_collected_guides(
          panel,
          ggplot2::theme(legend.position = outer$legend.position, legend.direction = outer$legend.direction),
          outer_bg = outer_bg
        )
      }
      gt_panel <- collected_patchwork_grob(panel)
      if (!isTRUE(attr(panel, "ggbrain_montage"))) {
        gt_panel <- deduplicate_collected_guides(
          gt_panel,
          outer_bg = resolve_patchwork_bg(panel) %||% ggplot2::calc_element("plot.background", ggplot2::theme_get())$fill
        )
      }
      extracted <- extract_patchwork_guides(gt_panel)
      collected <- lapply(extracted$guides, retain_colourbar_positions)
      grobs$panel <- extracted$gtable
    } else {
      grobs$panel <- ggbrain_patchwork_grob(panel)
    }
    attr(x, "grobs") <- grobs
  }

  table <- NextMethod()
  if (length(collected)) {
    table$collected_guides <- collected
  }
  table
}

# Patchwork discards an annotation on a nested patchwork. Wrap a complete
# figure as a single panel so its tags and internal layout survive, while
# hoisting figure-level title/subtitle/caption to the outer cell so headings
# align across rows and columns regardless of fixed-aspect slice bounds.
composition_child <- function(x, themes) {
  if (inherits(x, "ggbrain_composition")) {
    pp <- build_composition(x, themes)
    if (!any(vapply(x$components, inherits, logical(1L), c("plot_annotation", "theme", "ggbrain_figure_theme")))) {
      return(pp)
    }
  } else if (inherits(x, "ggb")) {
    child <- x$clone(deep = TRUE)
    child$ggb_plot$components <- inherit_figure_themes(child$ggb_plot$components, themes, include_slices = TRUE)
    pp <- child$render()
  } else {
    pp <- theme_compiled_figure(x, themes)
    if (!inherits(pp, "patchwork")) return(pp)
  }

  # Fill unused space around fixed-aspect panels just as grid.draw() does
  # for a standalone montage. Keep the outer tag outside its slice panels.
  bg <- resolve_patchwork_bg(pp)
  background <- if (is.null(bg)) ggplot2::element_blank() else ggplot2::element_rect(fill = bg, color = NA)

  ann <- pp$patches$annotation
  hoist <- list(title = ann$title, subtitle = ann$subtitle, caption = ann$caption)
  hoist <- hoist[!vapply(hoist, is.null, logical(1L))]
  if (length(hoist)) {
    pp$patches$annotation$title <- NULL
    pp$patches$annotation$subtitle <- NULL
    pp$patches$annotation$caption <- NULL
  }

  wrapper <- patchwork::wrap_elements(panel = pp, clip = FALSE) +
    ggplot2::theme(text = ggplot2::element_text(color = infer_text_color_from_bg(bg)))
  if (length(hoist)) {
    wrapper <- wrapper + do.call(ggplot2::labs, hoist, quote = TRUE)
    if (inherits(ann$theme, "theme")) {
      wrapper <- wrapper + ann$theme
    }
  }
  wrapper_themes <- extract_scoped_themes(themes, c("theme", "ggbrain_figure_theme"))
  wrapper <- wrapper + wrapper_themes +
    ggplot2::theme(plot.margin = ggplot2::margin(), plot.background = background)
  class(wrapper) <- c("ggbrain_wrapped_patch", class(wrapper))
  wrapper
}

build_composition <- function(x, themes = list(), guides = NULL) {
  child_themes <- inherit_figure_themes(x$shared, themes, include_slices = TRUE)
  plots <- lapply(x$plots, composition_child, themes = child_themes)
  pp <- patchwork::wrap_plots(plots)
  pp <- apply_figure_components(pp, inherit_figure_themes(x$components, themes), guides)
  layout <- pp$patches$layout
  if (is.null(layout$nrow) && is.null(layout$ncol) && is.null(layout$design)) {
    if (identical(x$direction, "column")) {
      pp <- pp + patchwork::plot_layout(ncol = 1)
    } else {
      pp <- pp + patchwork::plot_layout(nrow = 1)
    }
  }
  prepare_composition_guides(pp)
}

#' @rdname render
#' @order 2
#' @param guides Optional legend override for the outer layout (`"collect"`,
#'   `"keep"`, or `"auto"`).
#' @export
render.ggbrain_composition <- function(x, guides = NULL, ...) {
  rlang::check_dots_empty()
  checkmate::assert_choice(guides, c("collect", "keep", "auto"), null.ok = TRUE)
  as_ggbrain_patchwork(build_composition(x, guides = guides))
}

#' @rdname plot.ggb
#' @order 2
#' @export
plot.ggbrain_composition <- function(x, ..., newpage = is.null(vp), vp = NULL) {
  p <- render(x, ...)
  plot(p, newpage = newpage, vp = vp)
  invisible(p)
}

#' @rdname plot.ggb
#' @order 2
#' @export
print.ggbrain_composition <- function(x, ...) {
  plot(x, ...)
  invisible(x)
}

#' @rdname plot.ggb
#' @order 2
#' @export
grid.draw.ggbrain_composition <- function(x, recording = TRUE) {
  draw_ggbrain_patchwork(render(x), recording)
}
