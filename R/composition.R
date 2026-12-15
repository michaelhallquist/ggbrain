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
#' background carries its slice background behind the collected legend.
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
  for (component in components) {
    if (inherits(component, "ggbrain_slice_theme")) next
    if (inherits(component, "ggbrain_figure_theme")) {
      component <- patchwork::plot_annotation(theme = component$theme)
    } else if (inherits(component, "theme")) {
      component <- patchwork::plot_annotation(theme = component)
    }
    pp <- pp + component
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

# Patchwork compares already drawn guides. Train each participating plot at
# the destination position so horizontal and vertical colour bars agree.
align_collected_guides <- function(pp, legend_theme) {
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
      child <- align_collected_guides(child, legend_theme)
    } else if (inherits(child, "ggbrain_wrapped_patch")) {
      grobs <- attr(child, "grobs")
      grobs$panel <- align_collected_guides(grobs$panel, legend_theme)
      attr(child, "grobs") <- grobs
    } else if (!inherits(child, "patch") && !identical(child$theme$legend.position, "none")) {
      child <- align_colour_bars(child + legend_theme)
      # A transparent guide from a dark slice can land over a light chart.
      # Carry its original backdrop unless the guide already has its own.
      if (montage && inherits(ggplot2::calc_element("legend.background", child$theme), "element_blank")) {
        bg <- ggplot2::calc_element("plot.background", child$theme)$fill
        if (!is.null(bg) && !is.na(bg)) {
          backdrop <- ggplot2::theme(legend.background = ggplot2::element_rect(fill = bg, colour = NA))
          if (identical(child$theme$legend.margin, ggplot2::margin())) {
            backdrop$legend.margin <- ggplot2::margin(3, 4, 3, 4)
          }
          child <- child + backdrop
        }
      }
    }
    pp[[i]] <- child
  }
  attr(pp, "ggbrain_guide_aligned") <- TRUE
  pp
}

prepare_composition_guides <- function(pp) {
  if (!identical(pp$patches$layout$guides, "collect")) return(pp)
  outer <- ggplot2::theme_get() + pp$patches$annotation$theme
  settings <- ggplot2::theme(legend.position = outer$legend.position, legend.direction = outer$legend.direction)
  if (identical(attr(pp, "ggbrain_guide_theme"), settings)) return(pp)
  pp <- align_collected_guides(pp, settings)
  attr(pp, "ggbrain_guide_theme") <- settings
  pp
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
        panel <- align_collected_guides(
          panel,
          ggplot2::theme(legend.position = outer$legend.position, legend.direction = outer$legend.direction)
        )
      }
      gt_panel <- patchwork::patchworkGrob(collect_panel_guides(panel))
      extracted <- extract_patchwork_guides(gt_panel)
      collected <- extracted$guides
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
