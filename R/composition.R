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
#' Add [ggplot2::labs()], [patchwork::plot_annotation()], [patchwork::plot_layout()]
#' or a theme with `+` to style the combined figure. Use `&` with a theme to
#' also style its children. Slice-specific `theme_custom` settings still win.
#' Add brain layers to the individual specifications before combining them.
#'
#' Repeat an operator to extend a row or column. A group with its own figure
#' annotations or theme stays together when nested. Outer tags label whole
#' montages. Guide collection at the outer level cannot extract legends from a
#' montage.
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
      if (identical(x$direction, direction) && !length(x$components)) return(x$plots)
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
  if (!inherits(e1, "ggbrain_composition") || !inherits(e2, "theme")) {
    stop("Use & with a ggplot2 theme to style all figures.", call. = FALSE)
  }
  e1$shared <- c(e1$shared, list(e2))
  e1 + e2
}

# Apply themes to the outer annotation only. Shared themes are already
# applied to each child, beneath local slice overrides.
apply_figure_components <- function(pp, components, guides) {
  for (component in components) {
    if (inherits(component, "theme")) component <- patchwork::plot_annotation(theme = component)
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

# Patchwork 1.3.0 predates ggplot2's S7 dispatch for &. Use the public
# indexing and addition methods to theme already-compiled plots too.
theme_compiled_figure <- function(x, themes) {
  if (!length(themes)) return(x)
  if (!inherits(x, "patchwork")) return(x + themes)
  for (i in seq_len(length(x))) {
    x[[i]] <- theme_compiled_figure(x[[i]], themes)
  }
  apply_figure_components(x, themes, NULL)
}

# Patchwork discards an annotation on a nested patchwork. Wrap a complete
# figure as a single panel so its titles, tags and internal guides survive.
composition_child <- function(x, themes) {
  if (inherits(x, "ggbrain_composition")) {
    pp <- build_composition(x, themes)
    if (!any(vapply(x$components, inherits, logical(1L), c("plot_annotation", "theme")))) {
      return(pp)
    }
  } else if (inherits(x, "ggb")) {
    child <- x$clone(deep = TRUE)
    child$ggb_plot$components <- c(child$ggb_plot$components, themes)
    pp <- child$render()
  } else {
    pp <- theme_compiled_figure(x, themes)
    if (!inherits(pp, "patchwork")) return(pp)
  }

  # Fill unused space around fixed-aspect panels just as grid.draw() does
  # for a standalone montage. Keep the outer tag outside its slice panels.
  bg <- resolve_patchwork_bg(pp)
  background <- if (is.null(bg)) ggplot2::element_blank() else ggplot2::element_rect(fill = bg, color = NA)
  wrapper <- patchwork::wrap_elements(panel = pp) +
    ggplot2::theme(text = ggplot2::element_text(color = infer_text_color_from_bg(bg)))
  wrapper + themes + ggplot2::theme(plot.margin = ggplot2::margin(), plot.background = background)
}

build_composition <- function(x, themes = list(), guides = NULL) {
  plots <- lapply(x$plots, composition_child, themes = c(x$shared, themes))
  pp <- patchwork::wrap_plots(plots)
  pp <- apply_figure_components(pp, c(x$components, themes), guides)
  layout <- pp$patches$layout
  if (is.null(layout$nrow) && is.null(layout$ncol) && is.null(layout$design)) {
    if (identical(x$direction, "column")) {
      pp <- pp + patchwork::plot_layout(ncol = 1)
    } else {
      pp <- pp + patchwork::plot_layout(nrow = 1)
    }
  }
  pp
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
