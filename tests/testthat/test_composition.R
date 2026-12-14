composition_fixture <- function() {
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  base <- ggbrain(images = list(stat = img), bg_color = "navy", base_size = 10) +
    geom_brain("stat", name = "Intensity")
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
  expect_error(render(f$a | f$b, guides = "bad"), "guides")
})
