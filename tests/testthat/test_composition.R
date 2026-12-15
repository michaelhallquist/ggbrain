composition_fixture <- function() {
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  # Both views should share one scale. The sagittal slice alone spans 2:23.
  base <- ggbrain(images = list(stat = img), bg_color = "navy", base_size = 10) +
    geom_brain("stat", name = "Intensity", limits = c(1, 24))
  list(
    a = base + slices("k=1", title = "First", theme_custom = ggplot2::theme(
      plot.title = ggplot2::element_text(color = "orange")
    )) + slices("k=2", title = "Second") +
      ggplot2::labs(title = "Axial", caption = "Source") +
      patchwork::plot_layout(ncol = 2) + patchwork::plot_annotation(tag_levels = "i"),
    b = base + slices("i=2") + ggplot2::labs(title = "Sagittal"),
    g = ggplot2::ggplot(data.frame(x = 1:2), ggplot2::aes(x, x)) +
      ggplot2::geom_point() + ggplot2::labs(title = "Chart")
  )
}

# Inspect the final grobs. Patchwork can retain annotation metadata even
# when a nested title disappears from the drawing.
composition_text <- function(g) {
  if (inherits(g, "text")) return(list(g))
  unlist(lapply(c(g$grobs, g$children), composition_text), recursive = FALSE, use.names = FALSE)
}

composition_labels <- function(x) {
  text <- composition_text(patchwork::patchworkGrob(x))
  unlist(lapply(text, function(g) as.character(g$label)), use.names = FALSE)
}

test_that("composition is lazy, repeatable and independent of its inputs", {
  f <- composition_fixture()
  pair <- f$a | f$b
  expect_s3_class(pair, "ggbrain_composition")
  expect_null(f$a$ggb_plot$slices)
  expect_null(f$b$ggb_plot$slices)
  styled <- pair + ggplot2::labs(title = "Combined", subtitle = "Both") +
    patchwork::plot_annotation(title = "Updated", tag_levels = "A")
  expect_null(f$a$ggb_plot$slices)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  direct <- withVisible(render(styled))
  chained <- withVisible(styled + render())
  expect_length(grid::grid.ls(print = FALSE)$name, 0L)
  for (result in list(direct, chained)) {
    expect_true(result$visible)
    expect_s3_class(result$value, "ggbrain_patchwork")
    expect_length(result$value, 2L)
    expect_equal(result$value$patches$layout$nrow, 1)
    labels <- composition_labels(result$value)
    expect_true(all(c("First", "Second", "Axial", "Source", "Sagittal",
                      "Updated", "Both", "i", "ii", "A", "B") %in% labels))
    expect_equal(sum(labels == "Intensity"), 2L)
    expect_false("Combined" %in% labels)
  }
  expect_null(render(pair)$patches$annotation$title)
  expect_null(render(styled + ggplot2::labs(title = NULL))$patches$annotation$title)
  expect_null(f$a$ggb_plot$slices)
  expect_null(f$b$ggb_plot$slices)
  expect_s3_class(f$a + annotate_coordinates(), "ggb")
  expect_s3_class(f$a + f$b, "ggb")
})

test_that("chains, nested groups, and layout overrides preserve the requested arrangement", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  row <- f$a | f$b | f$g
  expect_length(render(row), 3L)
  column <- f$a / f$b / f$g
  expect_equal(render(column)$patches$layout$ncol, 1)
  nested <- ((f$a | f$b) / f$g) + patchwork::plot_annotation(tag_levels = "A")
  rn <- render(nested)
  expect_length(rn, 2L)
  expect_equal(rn$patches$layout$ncol, 1)
  expect_true(all(c("A", "B", "C", "Axial", "Sagittal", "Chart") %in% composition_labels(rn)))
  grouped <- ((f$a | f$b) + ggplot2::labs(title = "Group")) | f$g
  expect_length(render(grouped), 2L)
  expect_true("Group" %in% composition_labels(render(grouped)))

  stacked <- (f$a | f$b) + patchwork::plot_layout(ncol = 1, heights = c(2, 1), guides = "keep")
  r <- render(stacked)
  expect_null(r$patches$layout$nrow)
  expect_equal(r$patches$layout$heights, c(2, 1))
  gt <- patchwork::patchworkGrob(r)$layout
  expect_gt(gt$t[gt$name == "panel-2"], gt$t[gt$name == "panel-1"])
  expect_identical((stacked + render(guides = "collect"))$patches$layout$guides, "collect")
  expect_identical(render(stacked)$patches$layout$guides, "keep")
  rev <- render((f$a / f$b) + patchwork::plot_layout(design = "BA"))
  gt <- patchwork::patchworkGrob(rev)$layout
  expect_gt(gt$l[gt$name == "panel-1"], gt$l[gt$name == "panel-2"])

  # Layout-only nested groups stay unwrapped so outer tags still label each montage
  weighted <- ((f$a | f$b) + patchwork::plot_layout(widths = c(2, 1))) / f$g +
    patchwork::plot_annotation(tag_levels = "A")
  rw <- render(weighted)
  expect_equal(rw[[1]]$patches$layout$widths, c(2, 1))
  expect_true(all(c("A", "B", "C") %in% composition_labels(rw)))
})

test_that("ordinary ggplots and rendered ggbrain figures work on either side", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  a <- f$a
  g <- f$g
  pair <- a | f$b
  compiled <- render(f$b)
  for (x in list(g | a, a | g, g | pair, pair | g, compiled | a, a | compiled)) {
    expect_s3_class(x, "ggbrain_composition")
    r <- render(x)
    expect_equal(r$patches$layout$nrow, 1)
    expect_true("Axial" %in% composition_labels(r))
  }
  for (x in list(g / a, a / g, g / pair, pair / g, compiled / a, a / compiled)) {
    expect_s3_class(x, "ggbrain_composition")
    r <- render(x)
    expect_equal(r$patches$layout$ncol, 1)
    expect_true("Axial" %in% composition_labels(r))
  }
  expect_length(render(g | pair), 3L)
  expect_true(all(c("Chart", "Axial") %in% composition_labels(render(g / a))))
  themed <- (compiled | a) & ggplot2::theme(legend.position = "none")
  labels <- composition_labels(render(themed))
  expect_true(all(c("Axial", "Sagittal") %in% labels))
  expect_false("Intensity" %in% labels)
  expect_true("Intensity" %in% composition_labels(compiled))
  native <- (g | g) + patchwork::plot_annotation(title = "Charts")
  expect_s3_class(native, "patchwork")
  mixed <- patchwork::wrap_elements(panel = native) / a
  expect_true(all(c("Charts", "Axial") %in% composition_labels(render(mixed))))

  # Same-direction native patchwork chains on the left preserve direction and flatten
  col_chain <- (g / g) / a
  expect_s3_class(col_chain, "ggbrain_composition")
  expect_identical(col_chain$direction, "column")
  r_col <- render(col_chain)
  expect_equal(r_col$patches$layout$ncol, 1)
  gt_col <- patchwork::patchworkGrob(r_col)$layout
  expect_gt(gt_col$t[gt_col$name == "panel-2"], gt_col$t[gt_col$name == "panel-1"])
  expect_length(render(col_chain / f$b), 3L)

  row_chain <- (g | g) | a
  expect_s3_class(row_chain, "ggbrain_composition")
  expect_identical(row_chain$direction, "row")
  expect_length(render(row_chain | f$b), 3L)

  expect_s3_class(compiled + ggplot2::labs(title = "Last"), "patchwork")
})

test_that("recursive themes reach individual figures and preserve slice overrides", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  x <- ((f$a | f$b) / f$g) + ggplot2::labs(title = "All")
  styled <- (x & ggplot2::theme(plot.title = ggplot2::element_text(color = "red"),
                                legend.position = "none")) +
    ggplot2::theme(plot.title = ggplot2::element_text(color = "blue"))
  r <- render(styled)
  text <- composition_text(patchwork::patchworkGrob(r))
  color <- function(label) {
    found <- Filter(function(g) identical(g$label, label), text)
    expect_length(found, 1L)
    found[[1]]$gp$col
  }
  expect_identical(color("All"), "blue")
  expect_identical(color("First"), "orange")
  for (label in c("Axial", "Second", "Sagittal", "Chart")) expect_identical(color(label), "red")
  expect_false("Intensity" %in% composition_labels(r))
  expect_true("Intensity" %in% composition_labels(render(x)))
  expect_identical(render(f$a | f$b)[[1]]$theme$plot.background$fill, "navy")
  clear <- f$a + ggplot2::theme(plot.background = ggplot2::element_blank())
  expect_s3_class(render(clear | f$b)[[1]]$theme$plot.background, "element_blank")
})

test_that("printing, grid drawing and both ggsave paths display complete compositions", {
  f <- composition_fixture()
  x <- (f$a | f$g) + ggplot2::labs(title = "Full comparison")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  shown <- withVisible(print(x))
  expect_false(shown$visible)
  expect_identical(shown$value, x)
  expect_identical(ggplot2::last_plot()$patches$annotation$title, "Full comparison")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "cell"))
  grid::grid.draw(x, recording = FALSE)
  expect_identical(grid::current.viewport()$name, "cell")
  expect_length(grid::grid.ls(print = FALSE)$name, 0L)
  plotted <- withVisible(plot(x, newpage = FALSE))
  expect_false(plotted$visible)
  expect_s3_class(plotted$value, "ggbrain_patchwork")
  expect_identical(grid::current.viewport()$name, "cell")
  default <- tempfile(fileext = ".pdf")
  explicit <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(default, explicit)), add = TRUE)
  ggplot2::ggsave(default, width = 9, height = 5, compress = FALSE, useKerning = FALSE)
  ggplot2::ggsave(explicit, plot = x, width = 9, height = 5, compress = FALSE, useKerning = FALSE)
  for (path in c(default, explicit)) {
    contents <- readBin(path, "raw", file.size(path))
    for (label in c("Full comparison", "Axial", "First", "Second", "Chart")) {
      expect_length(grepRaw(label, contents, fixed = TRUE), 1L)
    }
  }
})

test_that("invalid composition operands give actionable errors", {
  f <- composition_fixture()
  compiled <- render(f$b)
  expect_error(f$a | 1, "Both sides")
  expect_error(ggbrain() / f$a, "incomplete.*images")
  expect_error(f$a | slices("k=1"), "incomplete.*geom_brain")
  expect_error(render() | f$a, "render\\(\\) component")
  expect_error(f$a | render(), "render\\(\\) component")
  expect_error((f$a | f$b) + geom_brain("stat"), "individual figures")
  expect_error((f$a | f$b) + (f$a | f$b), "Use \\| or /")
  expect_error((f$a | f$b) + f$g, "Use \\| or /")
  expect_error(f$a + f$g, "Use \\| or /")
  expect_error(compiled + f$a, "Use \\| or /")
  expect_error(compiled + (f$a | f$b), "Use \\| or /")
  expect_error((f$a | f$b) & ggplot2::labs(title = "Bad"), "theme")
  expect_error((f$a / f$b) + ggplot2::labs(fill = "Bad"), "layer scales")
  expect_error(
    (f$a | f$b) + ggplot2::guides(fill = "none"),
    "Cannot add guides\\(\\) directly.*separate internal scales"
  )
  expect_error(render(f$a | f$b, guides = "bad"), "guides")
})

test_that("composed montage titles, subtitles, and captions align to outer layout cells", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  left_theme <- ggplot2::theme(
    plot.title = ggplot2::element_text(hjust = 0, color = "darkgreen"),
    plot.subtitle = ggplot2::element_text(hjust = 0)
  )
  wide_row <- f$a + patchwork::plot_annotation(
    title = "Row A", subtitle = "Two slices", caption = "Row caption", theme = left_theme
  )
  narrow_row <- f$b + patchwork::plot_annotation(
    title = "Row B", subtitle = "One slice", theme = left_theme
  )

  gt_stack <- patchwork::patchworkGrob(render(wide_row / narrow_row))
  t1 <- gt_stack$layout[gt_stack$layout$name == "title-1", ]
  t2 <- gt_stack$layout[gt_stack$layout$name == "title-2", ]
  expect_equal(nrow(t1), 1L)
  expect_equal(nrow(t2), 1L)
  expect_identical(t1$l, t2$l)
  expect_identical(t1$clip, "off")
  expect_identical(t2$clip, "off")
  labels_stack <- composition_labels(render(wide_row / narrow_row))
  expect_equal(sum(labels_stack == "Row A"), 1L)
  expect_equal(sum(labels_stack == "Row B"), 1L)
  expect_equal(sum(labels_stack == "Two slices"), 1L)
  expect_equal(sum(labels_stack == "Row caption"), 1L)
  expect_true(all(c("i", "ii") %in% labels_stack))

  # Title style from plot_annotation(theme = ...) survives hoisting
  text_stack <- composition_text(gt_stack)
  row_a_grob <- Filter(function(g) identical(g$label, "Row A"), text_stack)
  expect_length(row_a_grob, 1L)
  expect_identical(row_a_grob[[1]]$gp$col, "darkgreen")

  # Side-by-side brain montage and ordinary ggplot share the exact same title row
  gt_side <- patchwork::patchworkGrob(render(narrow_row | f$g))
  s1 <- gt_side$layout[gt_side$layout$name == "title-1", ]
  s2 <- gt_side$layout[gt_side$layout$name == "title-2", ]
  expect_identical(s1$t, s2$t)
  expect_identical(s1$b, s2$b)

  # Expression titles hoist without premature evaluation
  expr_fig <- (f$b + ggplot2::labs(title = expression(alpha + beta))) | f$g
  expect_s3_class(patchwork::patchworkGrob(render(expr_fig)), "gtable")
})

test_that("outer guides = 'collect' deduplicates legends across montages and nested groups", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # Default keeps each montage's own legend
  expect_equal(sum(composition_labels(render(f$a / f$b)) == "Intensity"), 2L)

  # Outer plot_layout(guides = "collect") and render(..., guides = "collect") collapse to one
  for (r in list(
    render((f$a / f$b) + patchwork::plot_layout(guides = "collect")),
    render(f$a / f$b, guides = "collect")
  )) {
    gt <- patchwork::patchworkGrob(r)
    gb_idx <- which(gt$layout$name == "guide-box")
    expect_length(gb_idx, 1L)
    expect_equal(sum(gt$grobs[[gb_idx]]$layout$name == "guides"), 1L)
    expect_equal(sum(composition_labels(r) == "Intensity"), 1L)
  }

  # Paired with & theme(legend.position = "bottom"), collected colorbar is horizontal at bottom
  r_bot <- render((f$a / f$b) + patchwork::plot_layout(guides = "collect") &
                    ggplot2::theme(legend.position = "bottom"))
  gt_bot <- patchwork::patchworkGrob(r_bot)
  gb_loc <- gt_bot$layout[gt_bot$layout$name == "guide-box", ]
  pa_loc <- gt_bot$layout[gt_bot$layout$name == "panel-area", ]
  expect_gt(gb_loc$t, pa_loc$b)
  gb_grob <- gt_bot$grobs[[which(gt_bot$layout$name == "guide-box")]]
  expect_gt(
    grid::convertWidth(sum(gb_grob$widths), "mm", TRUE),
    grid::convertHeight(sum(gb_grob$heights), "mm", TRUE)
  )
  expect_equal(sum(composition_labels(r_bot) == "Intensity"), 1L)

  # Nested annotated group bubbles guides up to the outer collected guide box
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  shared_base <- ggbrain(images = list(stat = img), bg_color = "navy", base_size = 10) +
    geom_brain("stat", name = "Intensity", limits = c(1, 24))
  n_a <- shared_base + slices(c("k=1", "k=2")) + ggplot2::labs(title = "Axial")
  n_b <- shared_base + slices("i=2") + ggplot2::labs(title = "Sagittal")
  n_c <- shared_base + slices("j=2") + ggplot2::labs(title = "Coronal")
  top_group <- (n_a | n_b) + patchwork::plot_annotation(title = "Top group")
  nested_collected <- (top_group / n_c) + patchwork::plot_layout(guides = "collect") &
    ggplot2::theme(legend.position = "bottom")
  r_nested <- render(nested_collected)
  labels_nested <- composition_labels(r_nested)
  expect_true("Top group" %in% labels_nested)
  expect_equal(sum(labels_nested == "Intensity"), 1L)

  # Distinct scales across montages are both collected into the outer guide box
  other <- ggbrain(images = list(stat = img), bg_color = "navy", base_size = 10) +
    geom_brain("stat", name = "Other scale",
               fill_scale = ggplot2::scale_fill_gradient(low = "white", high = "purple")) +
    slices("k=1")
  gt_two <- patchwork::patchworkGrob(render((f$b | other) + patchwork::plot_layout(guides = "collect")))
  gb_two <- gt_two$grobs[[which(gt_two$layout$name == "guide-box")]]
  expect_equal(sum(gb_two$layout$name == "guides"), 2L)

  # Bisided multi-guide montages with matching ranges deduplicate both guides
  signed_img <- RNifti::asNifti(array(rep(c(-4:-1, 1:4, -3, -2, 2, 3), 2), c(3, 4, 2)))
  bi_base <- ggbrain(images = list(stat = signed_img), bg_color = "white", base_size = 10) +
    geom_brain("stat", fill_scale = scale_fill_bisided())
  bi_comb <- ((bi_base + slices("k=1")) | (bi_base + slices("k=2"))) +
    patchwork::plot_layout(guides = "collect")
  gt_bi <- patchwork::patchworkGrob(render(bi_comb))
  gb_bi <- gt_bi$grobs[[which(gt_bi$layout$name == "guide-box")]]
  expect_equal(sum(gb_bi$layout$name == "guides"), 2L)

  # Child opting out with guides = "keep" retains its internal legends
  kept_a <- f$a + patchwork::plot_layout(guides = "keep")
  r_keep <- render((kept_a / f$b) + patchwork::plot_layout(guides = "collect"))
  gt_keep <- patchwork::patchworkGrob(r_keep)
  expect_equal(sum(gt_keep$layout$name == "guide-box"), 1L)
  expect_equal(sum(composition_labels(r_keep) == "Intensity"), 3L)

  # Mixed ggbrain + ordinary ggplot collects both legends into one outer guide box
  g_leg <- ggplot2::ggplot(data.frame(x = 1:2, z = 1:2), ggplot2::aes(x, x, colour = z)) +
    ggplot2::geom_point()
  gt_mix <- patchwork::patchworkGrob(render((f$b | g_leg) + patchwork::plot_layout(guides = "collect")))
  gb_mix <- gt_mix$grobs[[which(gt_mix$layout$name == "guide-box")]]
  expect_equal(sum(gb_mix$layout$name == "guides"), 2L)
})

test_that("composition & themes preserve explicit child legend.position = 'none'", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  hidden_a <- f$a + ggplot2::theme(legend.position = "none")
  pair <- (hidden_a / f$b) & ggplot2::theme(
    legend.position = "bottom",
    plot.title = ggplot2::element_text(color = "purple")
  )
  r <- render(pair)
  expect_equal(sum(composition_labels(r) == "Intensity"), 1L)
  # Non-legend theme attributes from & still reach hidden_a
  text <- composition_text(patchwork::patchworkGrob(r))
  axial_grob <- Filter(function(g) identical(g$label, "Axial"), text)
  expect_length(axial_grob, 1L)
  expect_identical(axial_grob[[1]]$gp$col, "purple")

  # Complete themes applied via & also preserve explicit legend.position = "none"
  r_complete <- render((hidden_a / f$b) & ggplot2::theme_minimal())
  expect_equal(sum(composition_labels(r_complete) == "Intensity"), 1L)

  # A figure-annotation complete theme on a ggb does not un-hide slice-level legend suppression
  hidden_ann_bw <- hidden_a + patchwork::plot_annotation(title = "Annotated", theme = ggplot2::theme_bw())
  expect_equal(sum(composition_labels(render((hidden_ann_bw / f$b) & ggplot2::theme(legend.position = "bottom"))) == "Intensity"), 1L)

  # Nested composition with & legend.position = "none" stays hidden under outer & bottom
  inner_hidden <- (f$a | f$b) & ggplot2::theme(legend.position = "none")
  outer <- (inner_hidden / f$b) & ggplot2::theme(legend.position = "bottom")
  expect_equal(sum(composition_labels(render(outer)) == "Intensity"), 1L)

  # Compiled patchwork and ordinary ggplot children also preserve legend.position = "none"
  compiled_hidden <- render(hidden_a)
  g_hidden <- ggplot2::ggplot(data.frame(x = 1:2, z = 1:2), ggplot2::aes(x, x, colour = z)) +
    ggplot2::geom_point() + ggplot2::labs(colour = "ChartLegend") +
    ggplot2::theme(legend.position = "none")
  r_mixed <- render((compiled_hidden | g_hidden | f$b) & ggplot2::theme(legend.position = "bottom"))
  labels_mixed <- composition_labels(r_mixed)
  expect_equal(sum(labels_mixed == "Intensity"), 1L)
  expect_false("ChartLegend" %in% labels_mixed)

  # Explicitly re-enabling a child's legend before composing allows & to reposition it
  reenabled <- hidden_a + ggplot2::theme(legend.position = "right")
  expect_equal(sum(composition_labels(render((reenabled / f$b) & ggplot2::theme(legend.position = "bottom"))) == "Intensity"), 2L)

  # Outer & theme(legend.position = "none") still hides legends on children with explicit positions
  bot_a <- f$a + ggplot2::theme(legend.position = "bottom")
  expect_false("Intensity" %in% composition_labels(render((bot_a / f$b) & ggplot2::theme(legend.position = "none"))))
})

test_that("outer collection orients colour bars before comparing them and preserves contrast", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  bottom <- ggplot2::theme(legend.position = "bottom")
  mixed <- (f$a + bottom) | f$b
  for (position in c("right", "bottom")) {
    r <- render(mixed + ggplot2::theme(legend.position = position), guides = "collect")
    gt <- patchwork::patchworkGrob(r)
    box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    expect_equal(sum(box$layout$name == "guides"), 1L)
    wide <- grid::convertWidth(sum(box$widths), "mm", TRUE) >
      grid::convertHeight(sum(box$heights), "mm", TRUE)
    expect_identical(wide, position == "bottom")
  }
  expect_equal(sum(composition_labels(render(mixed, guides = "collect")) == "Intensity"), 1L)
  post_collect <- render(mixed) + patchwork::plot_layout(guides = "collect")
  expect_no_error(plot(post_collect))
  expect_equal(sum(composition_labels(post_collect) == "Intensity"), 1L)
  expect_false("Intensity" %in% composition_labels(render(
    mixed + ggplot2::theme(legend.position = "none"), guides = "collect"
  )))

  # Explicit colour bar directions are local to the source plot.
  horizontal <- ggplot2::guide_colourbar(direction = "horizontal")
  compiled <- render(f$b)
  compiled[[1]] <- compiled[[1]] + ggplot2::guides(fill = horizontal)
  expect_equal(sum(composition_labels(render(compiled | f$b, guides = "collect")) == "Intensity"), 1L)
  expect_identical(horizontal$params$direction, "horizontal")

  # The default light text must travel with its background onto a white chart.
  background <- function(brain) {
    gt <- patchwork::patchworkGrob(render(brain | f$g, guides = "collect"))
    box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    guide <- box$grobs[[which(box$layout$name == "guides")]]
    bg <- which(guide$layout$name == "background")
    if (length(bg)) guide$grobs[[bg]]$gp$fill
  }
  expect_identical(background(f$b), "navy")
  custom <- ggplot2::theme(legend.background = ggplot2::element_rect(fill = "purple"))
  expect_identical(background(f$b + custom), "purple")
})

test_that("nested guide collection is independent of titles and preserves group suppression", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  group <- (f$a | f$b) + patchwork::plot_layout(guides = "collect")
  hide <- ggplot2::theme(legend.position = "none")
  bottom <- ggplot2::theme(legend.position = "bottom")
  nleg <- function(x, ...) sum(composition_labels(render(x, ...)) == "Intensity")

  expect_equal(nleg(group / f$b, guides = "collect"), 1L)
  expect_equal(nleg((group + ggplot2::labs(title = "Group")) / f$b, guides = "collect"), 1L)
  expect_equal(nleg(group / f$b), 2L)
  kept <- (f$a + patchwork::plot_layout(guides = "keep") + bottom) | f$b
  expect_equal(nleg(kept, guides = "collect"), 3L)
  for (suppressed in list(group + hide, group + patchwork::plot_annotation(theme = hide))) {
    expect_equal(nleg((suppressed / f$b) & bottom), 1L)
  }
  compiled <- render(f$a | f$b)
  expect_equal(nleg((compiled / f$b) & hide), 0L)
  expect_equal(sum(composition_labels(compiled) == "Intensity"), 2L)
})

test_that("default montage plot.title uses vjust = 1 to match ggplot2 headings", {
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  p <- ggbrain(images = list(stat = img), bg_color = "white", base_size = 10) +
    slices("k=1") + geom_brain("stat") +
    ggplot2::labs(title = "B   Brain view", subtitle = "Subheading")
  r <- render(p)
  expect_equal(r$patches$annotation$theme$plot.title$vjust, 1)

  # Overriding size/hjust without explicit vjust inherits vjust = 1 (not 0)
  styled <- p + patchwork::plot_annotation(
    theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 11, hjust = 0))
  )
  r_styled <- render(styled)
  resolved <- ggplot2::theme_get() + r_styled$patches$annotation$theme
  expect_equal(resolved$plot.title$vjust, 1)
})

test_that("standalone montages orient collected legends under annotation legend.position", {
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  sc <- ggplot2::scale_fill_gradient2("z statistic", limits = c(-5, 5))
  p <- ggbrain(images = list(stat = img), bg_color = "white", base_size = 10) +
    slices(c("k=1", "k=2")) +
    geom_brain("stat", fill_scale = sc, unify_scales = FALSE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  guide_dims <- function(gt) {
    gb <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    c(
      w = grid::convertWidth(sum(gb$widths), "mm", TRUE),
      h = grid::convertHeight(sum(gb$heights), "mm", TRUE)
    )
  }

  for (pos in c("bottom", "top", "right")) {
    r <- render(p + patchwork::plot_annotation(theme = ggplot2::theme(legend.position = pos)))
    dims <- guide_dims(patchwork::patchworkGrob(r))
    expect_identical(unname(dims["w"] > dims["h"]), pos %in% c("bottom", "top"))
  }

  # Post-render plot_annotation(theme = theme(legend.position = "bottom")) also aligns
  r_post <- render(p) + patchwork::plot_annotation(theme = ggplot2::theme(legend.position = "bottom"))
  dims_post <- guide_dims(ggbrain:::ggbrain_patchwork_grob(r_post))
  expect_gt(dims_post["w"], dims_post["h"])

  # Without an outer annotation override, explicit guide_colorbar(direction) is preserved
  p_horiz <- ggbrain(images = list(stat = img), bg_color = "white", base_size = 10) +
    slices(c("k=1", "k=2")) +
    geom_brain("stat",
      fill_scale = ggplot2::scale_fill_gradient2(
        "z", limits = c(-5, 5), guide = ggplot2::guide_colorbar(direction = "horizontal")
      ),
      unify_scales = FALSE
    )
  dims_h <- guide_dims(patchwork::patchworkGrob(render(p_horiz)))
  expect_gt(dims_h["w"], dims_h["h"])

  # Annotation legend.position = "none" does not mutate slice panels so guides = "keep" still works
  r_none <- render(p + patchwork::plot_annotation(theme = ggplot2::theme(legend.position = "none")))
  expect_false(identical(r_none[[1]]$theme$legend.position, "none"))
})

test_that("cross-panel guide collection skips redundant backdrops and deduplicates matching ggplot legends", {
  img <- RNifti::asNifti(array(rep(1:3, length.out = 24), c(3, 4, 2)))
  classes <- c("Both maps" = "#DFA126", "Signed only" = "#007B91", "Magnitude only" = "#995298")
  labs_df <- data.frame(value = 1:3, label = factor(names(classes), levels = names(classes)))
  brain_cls <- ggbrain(bg_color = "white", text_color = "#202830", base_size = 10) +
    images(list(cls = img), labels = labs_df) +
    slices("k=1") +
    geom_brain("cls", ggplot2::aes(fill = label),
               fill_scale = ggplot2::scale_fill_manual(NULL, values = classes))
  df_bars <- data.frame(
    network = factor(c("A", "A", "A", "B", "B", "B")),
    class_id = factor(rep(names(classes), 2), levels = names(classes)),
    percent = c(40, 10, 5, 20, 15, 3)
  )
  bars_min <- ggplot2::ggplot(df_bars, ggplot2::aes(percent, network, fill = class_id)) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(NULL, values = classes) +
    ggplot2::theme_minimal(base_size = 10)
  bars_grey <- ggplot2::ggplot(df_bars, ggplot2::aes(percent, network, fill = class_id)) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(NULL, values = classes)
  pts <- ggplot2::ggplot(df_bars, ggplot2::aes(percent, network, colour = class_id)) +
    ggplot2::geom_point() +
    ggplot2::scale_colour_manual(NULL, values = classes) +
    ggplot2::theme_minimal(base_size = 10)
  brain_out <- ggbrain(bg_color = "white", text_color = "#202830", base_size = 10) +
    images(list(cls = img), labels = labs_df) +
    slices("k=1") +
    geom_outline("cls", ggplot2::aes(color = label),
                 color_scale = ggplot2::scale_color_manual(NULL, values = classes))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  count_drawn_guides <- function(expr) {
    gt <- ggbrain:::ggbrain_patchwork_grob(render(expr))
    gb <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    sum(gb$layout$name == "guides")
  }

  # Matching discrete fill legend between ggbrain and geom_col collapses to 1 (top, bottom, right)
  for (pos in c("top", "bottom", "right")) {
    expect_equal(
      count_drawn_guides((brain_cls | bars_min) + patchwork::plot_layout(guides = "collect") &
                           ggplot2::theme(legend.position = pos)),
      1L
    )
  }
  expect_equal(count_drawn_guides((brain_cls | bars_grey) + patchwork::plot_layout(guides = "collect")), 1L)

  # Distinct key glyphs (solid fill vs hollow outline, solid fill vs points) stay separate
  expect_equal(
    count_drawn_guides((brain_cls | brain_out) + patchwork::plot_layout(guides = "collect") &
                         ggplot2::theme(legend.position = "top")),
    2L
  )
  expect_equal(
    count_drawn_guides((brain_cls | pts) + patchwork::plot_layout(guides = "collect") &
                         ggplot2::theme(legend.position = "top")),
    2L
  )

  # Three-guide mix [fill, outline, duplicate geom_col fill] collapses cleanly to 2
  expect_equal(
    count_drawn_guides((brain_cls | brain_out | bars_min) + patchwork::plot_layout(guides = "collect") &
                         ggplot2::theme(legend.position = "top")),
    2L
  )

  # White-background montage on white canvas does not inject a redundant legend background rect
  gt_white <- patchwork::patchworkGrob(render((brain_cls | bars_min) + patchwork::plot_layout(guides = "collect")))
  gb_white <- gt_white$grobs[[which(gt_white$layout$name == "guide-box")]]
  first_guide <- gb_white$grobs[[which(gb_white$layout$name == "guides")[1L]]]
  expect_false("background" %in% first_guide$layout$name)

  # Matching continuous colourbars with identical breaks deduplicate across ggbrain and ggplot2
  sc_cont <- ggplot2::scale_fill_gradient2("z statistic", limits = c(-5, 5), breaks = c(-5, 0, 5))
  brain_cont <- ggbrain(images = list(stat = img), bg_color = "white", base_size = 10) +
    slices("k=1") + geom_brain("stat", fill_scale = sc_cont, unify_scales = FALSE)
  gp_cont <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3, z = c(-3, 0, 3)), ggplot2::aes(x, y, fill = z)) +
    ggplot2::geom_col() + sc_cont + ggplot2::theme_minimal(base_size = 10)
  expect_equal(
    count_drawn_guides((brain_cont | gp_cont) + patchwork::plot_layout(guides = "collect") &
                         ggplot2::theme(legend.position = "bottom")),
    1L
  )

  # Contrasting dark montage keeps its backdrop and does not merge into a light ggplot legend
  brain_dark <- ggbrain(images = list(stat = img), bg_color = "navy", base_size = 10) +
    slices("k=1") + geom_brain("stat", fill_scale = sc_cont, unify_scales = FALSE)
  expect_equal(
    count_drawn_guides((brain_dark | gp_cont) + patchwork::plot_layout(guides = "collect") &
                         ggplot2::theme(legend.position = "bottom")),
    2L
  )
})

test_that("extending a row or column preserves slice styling on the original group", {
  a <- composition_fixture()$b
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  hide <- theme_slices(legend.position = "none")
  pair <- (a | a) + hide
  expect_equal(sum(composition_labels(render(pair)) == "Intensity"), 0L)
  expect_equal(sum(composition_labels(render(pair | a)) == "Intensity"), 1L)
  expect_equal(sum(composition_labels(render(a / ((a / a) & hide))) == "Intensity"), 1L)
})

test_that("parent legend positioning preserves a nested group's hidden slice legends", {
  a <- composition_fixture()$b
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  pair <- (a | a) & theme_slices(legend.position = "none")
  r <- render((pair / a) & ggplot2::theme(legend.position = "bottom"))
  expect_equal(sum(composition_labels(r) == "Intensity"), 1L)
})

test_that("figure-only legend suppression leaves kept panel guides alone", {
  a <- composition_fixture()$b
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  h <- a + theme_figure(legend.position = "none") + patchwork::plot_layout(guides = "keep")
  expect_equal(sum(composition_labels(render(h | a)) == "Intensity"), 2L)
  expect_equal(sum(composition_labels(render((h | a) + theme_slices())) == "Intensity"), 2L)
})

test_that("theme_custom wins over shared slice themes for rendered children too", {
  f <- composition_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  style <- theme_slices(plot.title = ggplot2::element_text(colour = "magenta"))
  for (child in list(f$a, render(f$a))) {
    text <- composition_text(patchwork::patchworkGrob(render((child | f$b) + style)))
    title_colour <- function(label) Filter(function(g) identical(g$label, label), text)[[1L]]$gp$col
    expect_identical(title_colour("First"), "orange")
    expect_identical(title_colour("Second"), "magenta")
  }
})
