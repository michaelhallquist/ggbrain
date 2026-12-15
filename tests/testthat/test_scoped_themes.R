scoped_theme_fixture <- function() {
  img <- RNifti::asNifti(array(seq_len(24), c(3, 4, 2)))
  base <- ggbrain(bg_color = "white", text_color = "#202830", base_size = 10, images = list(stat = img)) +
    geom_brain("stat")
  list(
    montage = base +
      slices("k = 1", title = "Inferior", subtitle = "Slice 1") +
      slices("k = 2", title = "Superior", subtitle = "Slice 2"),
    a = base + slices("k = 1", title = "Slice A") + ggplot2::labs(title = "Montage A"),
    b = base + slices("k = 2", title = "Slice B") + ggplot2::labs(title = "Montage B"),
    g = ggplot2::ggplot(data.frame(x = 1:2, y = 1:2), ggplot2::aes(x, y)) +
      ggplot2::geom_point() +
      ggplot2::labs(title = "Ordinary chart")
  )
}

test_that("theme_figure() and theme_slices() style montage and slice titles independently", {
  f <- scoped_theme_fixture()

  p1 <- f$montage +
    ggplot2::labs(title = "B   Montage heading") +
    theme_slices(
      plot.title = ggplot2::element_text(size = 9.5, face = "bold", hjust = 0.5, colour = "navy"),
      plot.subtitle = ggplot2::element_text(size = 8.4, hjust = 0.5, colour = "#475569")
    ) +
    theme_figure(
      plot.title = ggplot2::element_text(size = 11, face = "bold", hjust = 0)
    )

  # Order independence: applying theme_figure() before theme_slices() gives identical result
  p2 <- f$montage +
    ggplot2::labs(title = "B   Montage heading") +
    theme_figure(
      plot.title = ggplot2::element_text(size = 11, face = "bold", hjust = 0)
    ) +
    theme_slices(
      plot.title = ggplot2::element_text(size = 9.5, face = "bold", hjust = 0.5, colour = "navy"),
      plot.subtitle = ggplot2::element_text(size = 8.4, hjust = 0.5, colour = "#475569")
    )

  for (p in list(p1, p2)) {
    r <- render(p)
    # Figure title gets theme_figure() only; colour = "navy" from theme_slices() does NOT leak
    fig_title <- ggplot2::calc_element("plot.title", r$patches$annotation$theme)
    expect_equal(fig_title$size, 11)
    expect_equal(fig_title$hjust, 0)
    expect_identical(fig_title$face, "bold")
    expect_identical(fig_title$colour, "#202830")

    # Both slice titles get theme_slices() only
    for (i in 1:2) {
      slc_title <- ggplot2::calc_element("plot.title", r[[i]]$theme)
      slc_sub <- ggplot2::calc_element("plot.subtitle", r[[i]]$theme)
      expect_equal(slc_title$size, 9.5)
      expect_equal(slc_title$hjust, 0.5)
      expect_identical(slc_title$colour, "navy")
      expect_equal(slc_sub$size, 8.4)
      expect_identical(slc_sub$colour, "#475569")
    }
  }
})

test_that("theme_figure() and theme_slices() accept theme objects, respect theme_custom and complete themes", {
  img <- RNifti::asNifti(array(seq_len(24), c(3, 4, 2)))
  section_th <- ggplot2::theme(plot.title = ggplot2::element_text(size = 12, hjust = 0, face = "bold"))
  slice_th <- ggplot2::theme(plot.title = ggplot2::element_text(size = 9, hjust = 0.5, colour = "steelblue"))

  # Reusable style fragment combining both scoped themes and mixed theme object + named overrides
  style <- theme_slices(slice_th, plot.margin = ggplot2::margin(3, 5, 3, 5)) +
    theme_figure(section_th, plot.title = ggplot2::element_text(colour = "firebrick"))

  p <- ggbrain(bg_color = "grey10", images = list(stat = img)) +
    slices("k = 1", title = "Custom",
           theme_custom = ggplot2::theme(plot.title = ggplot2::element_text(colour = "gold"))) +
    slices("k = 2", title = "Default") +
    geom_brain("stat") +
    ggplot2::labs(title = "Figure") +
    style

  r <- render(p)
  # Per-slice theme_custom still beats theme_slices()
  expect_identical(r[[1L]]$theme$plot.title$colour, "gold")
  expect_equal(r[[1L]]$theme$plot.title$size, 9)
  expect_identical(r[[2L]]$theme$plot.title$colour, "steelblue")
  expect_equal(r[[2L]]$theme$plot.title$size, 9)

  # Figure theme merges section_th + override without touching slices
  expect_equal(r$patches$annotation$theme$plot.title$size, 12)
  expect_equal(r$patches$annotation$theme$plot.title$hjust, 0)
  expect_identical(r$patches$annotation$theme$plot.title$colour, "firebrick")

  # Complete theme scoped to figure leaves dark slice background intact
  r_fig_bw <- render(
    ggbrain(bg_color = "grey10", images = list(stat = img)) +
      slices("k = 1") + geom_brain("stat") +
      theme_figure(ggplot2::theme_bw())
  )
  expect_identical(resolve_patchwork_bg(r_fig_bw), "white")
  expect_identical(r_fig_bw[[1L]]$theme$panel.background$fill, "grey10")

  # Complete theme scoped to slices leaves dark figure background intact
  r_slc_min <- render(
    ggbrain(bg_color = "grey10", images = list(stat = img)) +
      slices("k = 1") + geom_brain("stat") +
      theme_slices(ggplot2::theme_minimal())
  )
  expect_identical(resolve_patchwork_bg(r_slc_min), "grey10")
  expect_s3_class(r_slc_min[[1L]]$theme$panel.background, "element_blank")

  # Empty calls are valid no-ops; invalid unnamed arguments error
  expect_s3_class(theme_figure(), "ggb")
  expect_s3_class(theme_slices(), "ggb")
  expect_error(theme_figure(123), "ggplot2 theme")
  expect_error(theme_slices("bold"), "ggplot2 theme")
})

test_that("theme_figure() and theme_slices() work cleanly on compositions with + and &", {
  f <- scoped_theme_fixture()

  # + theme_figure() styles only the outer composition title
  c_fig <- (f$a | f$b) +
    ggplot2::labs(title = "Outer") +
    theme_figure(plot.title = ggplot2::element_text(size = 14, colour = "darkred", hjust = 0))
  r_fig <- render(c_fig)
  expect_identical(r_fig$patches$annotation$theme$plot.title$colour, "darkred")
  expect_equal(r_fig$patches$annotation$theme$plot.title$size, 14)
  expect_false(identical(r_fig[[1L]]$theme$plot.title$colour, "darkred"))
  expect_false(identical(attr(r_fig[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "darkred"))

  # + theme_slices() and & theme_slices() style only child slice panels, not montage or outer titles
  a_styled <- f$a + theme_figure(plot.title = ggplot2::element_text(colour = "darkgreen", size = 11))
  b_styled <- f$b + theme_figure(plot.title = ggplot2::element_text(colour = "darkgreen", size = 11))
  for (comp in list(
    (a_styled | b_styled) + ggplot2::labs(title = "Outer") +
      theme_slices(plot.title = ggplot2::element_text(size = 8.5, colour = "purple", hjust = 0.5)),
    ((a_styled | b_styled) + ggplot2::labs(title = "Outer")) &
      theme_slices(plot.title = ggplot2::element_text(size = 8.5, colour = "purple", hjust = 0.5))
  )) {
    r <- render(comp)
    # Outer figure title untouched
    expect_false(identical(r$patches$annotation$theme$plot.title$colour, "purple"))
    # Hoisted montage titles stay darkgreen 11pt
    expect_identical(r[[1L]]$theme$plot.title$colour, "darkgreen")
    expect_equal(r[[1L]]$theme$plot.title$size, 11)
    expect_identical(r[[2L]]$theme$plot.title$colour, "darkgreen")
    # Inner slice titles become purple 8.5pt
    expect_identical(attr(r[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "purple")
    expect_equal(attr(r[[1L]], "grobs")$panel[[1L]]$theme$plot.title$size, 8.5)
    expect_identical(attr(r[[2L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "purple")
  }

  # & theme_figure() styles outer AND child montage titles, without touching slice titles
  c_all_fig <- ((f$a | f$b) + ggplot2::labs(title = "Outer")) &
    theme_figure(plot.title = ggplot2::element_text(size = 11.5, colour = "darkblue", hjust = 0))
  r_all_fig <- render(c_all_fig)
  expect_identical(r_all_fig$patches$annotation$theme$plot.title$colour, "darkblue")
  expect_identical(r_all_fig[[1L]]$theme$plot.title$colour, "darkblue")
  expect_equal(r_all_fig[[1L]]$theme$plot.title$size, 11.5)
  expect_identical(r_all_fig[[2L]]$theme$plot.title$colour, "darkblue")
  expect_false(identical(attr(r_all_fig[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "darkblue"))

  # Combined reusable fragment on a composition routes each scope properly
  combo_style <- theme_slices(plot.title = ggplot2::element_text(size = 8, colour = "orange")) +
    theme_figure(plot.title = ggplot2::element_text(size = 13, colour = "navy"))
  r_combo <- render((f$a | f$b) + ggplot2::labs(title = "Outer") + combo_style)
  expect_identical(r_combo$patches$annotation$theme$plot.title$colour, "navy")
  expect_identical(attr(r_combo[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "orange")
  expect_false(identical(r_combo[[1L]]$theme$plot.title$colour, "orange"))
})

test_that("scoped themes handle ordinary ggplots, rendered children, legend suppression, and collected guides", {
  f <- scoped_theme_fixture()

  # Mixed with ordinary ggplot: theme_slices skips ordinary ggplot; theme_figure styles it
  r_mix_slc <- render((f$a | f$g) & theme_slices(plot.title = ggplot2::element_text(colour = "magenta")))
  expect_identical(attr(r_mix_slc[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "magenta")
  expect_false(identical(r_mix_slc[[2L]]$theme$plot.title$colour, "magenta"))

  r_mix_fig <- render((f$a | f$g) & theme_figure(plot.title = ggplot2::element_text(colour = "teal")))
  expect_identical(r_mix_fig[[1L]]$theme$plot.title$colour, "teal")
  expect_identical(r_mix_fig[[2L]]$theme$plot.title$colour, "teal")
  expect_false(identical(attr(r_mix_fig[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "teal"))

  # Already-rendered child respects theme_slices() and theme_figure() under &
  r_pre_slc <- render((render(f$a) | f$b) & theme_slices(plot.title = ggplot2::element_text(colour = "brown")))
  expect_identical(attr(r_pre_slc[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "brown")
  expect_false(identical(r_pre_slc[[1L]]$theme$plot.title$colour, "brown"))

  r_pre_fig <- render((render(f$a) | f$b) & theme_figure(plot.title = ggplot2::element_text(colour = "cyan4")))
  expect_identical(r_pre_fig[[1L]]$theme$plot.title$colour, "cyan4")
  expect_false(identical(attr(r_pre_fig[[1L]], "grobs")$panel[[1L]]$theme$plot.title$colour, "cyan4"))

  # Legend suppression preserved when child uses theme_slices(legend.position = "none")
  # or theme(legend.position = "none") + theme_figure(theme_bw())
  for (suppressed in list(
    f$a + theme_slices(legend.position = "none"),
    f$a + ggplot2::theme(legend.position = "none") + theme_figure(ggplot2::theme_bw())
  )) {
    r_sup <- render((suppressed | f$b) & ggplot2::theme(legend.position = "bottom"))
    expect_identical(attr(r_sup[[1L]], "grobs")$panel[[1L]]$theme$legend.position, "none")
    expect_identical(attr(r_sup[[2L]], "grobs")$panel[[1L]]$theme$legend.position, "bottom")
  }

  # Collected guides follow outer theme_figure(legend.position = "bottom")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  r_col <- render(
    (f$a | f$b) +
      patchwork::plot_layout(guides = "collect") +
      theme_figure(legend.position = "bottom")
  )
  gt <- ggbrain_patchwork_grob(r_col)
  gb <- gt$layout[gt$layout$name == "guide-box", , drop = FALSE]
  pa <- gt$layout[gt$layout$name == "panel-area", , drop = FALSE]
  expect_equal(nrow(gb), 1L)
  expect_gt(gb$t, pa$b)

  # Invalid additions to compositions still error
  expect_error((f$a | f$b) & slices("k = 1"), "Use &")
  expect_error((f$a | f$b) + (ggbrain(title = "X") + theme_figure(plot.title = ggplot2::element_text(size = 10))))
})

test_that("theme_figure() propagates legend styling to collected legends without leaking plot framing", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  f <- scoped_theme_fixture()

  guide_text_gp <- function(gt, target = "label-") {
    box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    g <- box$grobs[[which(box$layout$name == "guides")[1L]]]
    idx <- which(grepl(target, g$layout$name))
    extract_gp <- function(gr) {
      if (inherits(gr, "text")) return(list(gr$gp))
      kids <- if (inherits(gr, "gTree")) as.list(gr$children) else if (inherits(gr, "gtable")) gr$grobs else list()
      unlist(lapply(kids, extract_gp), recursive = FALSE)
    }
    unlist(lapply(g$grobs[idx], extract_gp), recursive = FALSE)
  }

  # 1. Standalone montage: theme_figure() styles collected legend text, title, and key size
  # while keeping per-slice titles untouched.
  p_fig <- f$montage +
    ggplot2::labs(title = "Main heading") +
    theme_slices(plot.title = ggplot2::element_text(size = 9, colour = "navy")) +
    theme_figure(
      plot.title = ggplot2::element_text(size = 12, hjust = 0, colour = "black"),
      legend.position = "top",
      legend.text = ggplot2::element_text(size = 13, colour = "darkgreen"),
      legend.title = ggplot2::element_text(size = 14, colour = "firebrick"),
      legend.key.size = grid::unit(0.25, "in")
    )
  r_fig <- render(p_fig)
  gt_fig <- ggbrain_patchwork_grob(r_fig)
  lab_gps <- guide_text_gp(gt_fig, "^label-")
  title_gps <- guide_text_gp(gt_fig, "^title$")
  expect_true(length(lab_gps) > 0L)
  expect_identical(lab_gps[[1L]]$col, "darkgreen")
  expect_equal(as.numeric(lab_gps[[1L]]$fontsize), 13)
  expect_identical(title_gps[[1L]]$col, "firebrick")
  expect_equal(as.numeric(title_gps[[1L]]$fontsize), 14)
  expect_identical(r_fig[[1L]]$theme$plot.title$colour, "navy")
  expect_equal(r_fig[[1L]]$theme$legend.key.size, grid::unit(0.25, "in"))

  # 2. Standalone montage with legend.text only (default right position) still applies.
  r_text_only <- render(f$montage + theme_figure(legend.text = ggplot2::element_text(colour = "purple")))
  expect_identical(guide_text_gp(ggbrain_patchwork_grob(r_text_only), "^label-")[[1L]]$col, "purple")

  # 3. Post-render plot_annotation(theme = ...) updates collected legend styling.
  r_post <- render(f$montage) +
    patchwork::plot_annotation(theme = ggplot2::theme(legend.text = ggplot2::element_text(colour = "orange4")))
  expect_identical(guide_text_gp(ggbrain_patchwork_grob(r_post), "^label-")[[1L]]$col, "orange4")

  # 4. Composed figure with guides = "collect" propagates theme_figure() legend styling
  # to participating panels while leaving guides = "keep" children untouched.
  kept_b <- f$b + patchwork::plot_layout(guides = "keep")
  r_comp <- render(
    (f$a | kept_b) +
      patchwork::plot_layout(guides = "collect") +
      theme_figure(
        legend.position = "bottom",
        legend.text = ggplot2::element_text(size = 11.5, colour = "darkcyan")
      )
  )
  gt_comp <- ggbrain_patchwork_grob(r_comp)
  expect_identical(guide_text_gp(gt_comp, "^label-")[[1L]]$col, "darkcyan")
  expect_equal(as.numeric(guide_text_gp(gt_comp, "^label-")[[1L]]$fontsize), 11.5)
  expect_false(identical(attr(r_comp[[2L]], "grobs")$panel[[1L]]$theme$legend.text$colour, "darkcyan"))

  # 5. Complete theme_figure(theme_bw()) on a dark montage preserves dark legend backdrop
  # and honors explicit legend.* overrides merged alongside it.
  dark <- ggbrain(bg_color = "grey10", images = list(stat = RNifti::asNifti(array(seq_len(24), c(3, 4, 2))))) +
    slices("k = 1") + geom_brain("stat")
  r_dark_bw <- render(dark + theme_figure(ggplot2::theme_bw(), legend.text = ggplot2::element_text(size = 13)))
  gt_dark <- ggbrain_patchwork_grob(r_dark_bw)
  expect_equal(as.numeric(guide_text_gp(gt_dark, "^label-")[[1L]]$fontsize), 13)
  expect_identical(r_dark_bw[[1L]]$theme$panel.background$fill, "grey10")
  expect_identical(r_dark_bw[[1L]]$theme$legend.background$fill, "grey10")
})
