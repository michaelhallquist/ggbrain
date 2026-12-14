rendering_fixture <- function() {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  ggbrain(bg_color = "ivory") +
    images(list(stat = img)) +
    slices(c("k=1", "k=2"), bg_color = "navy") +
    geom_brain("stat")
}

test_that("both render forms return a visible patchwork without drawing", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "before"))
  p <- rendering_fixture()
  direct <- withVisible(render(p, guides = "keep"))
  chained <- withVisible(p + render(guides = "keep"))
  for (result in list(direct, chained)) {
    expect_true(result$visible)
    expect_s3_class(result$value, "ggbrain_patchwork")
    expect_identical(result$value$patches$layout$guides, "keep")
    expect_length(result$value, 2L)
  }
  expect_identical(grid::current.viewport()$name, "before")
  expect_length(grid::grid.ls(print = FALSE)$name, 0L)
  expect_s3_class(direct$value + patchwork::plot_annotation(title = "Title"), "patchwork")
  expect_s3_class(p + annotate_coordinates(), "ggb")
})

test_that("printing draws once and keeps the specification editable", {
  directory <- tempfile()
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  p <- rendering_fixture()
  draw <- function() {
    grDevices::pdf(file.path(directory, "page-%d.pdf"), onefile = FALSE)
    on.exit(grDevices::dev.off())
    printed <- withVisible(print(p))
    expect_false(printed$visible)
    expect_identical(printed$value, p)
    expect_true("layout" %in% grid::grid.ls(print = FALSE)$name)
    plotted <- withVisible(plot(p, guides = "keep"))
    expect_false(plotted$visible)
    expect_s3_class(plotted$value, "ggbrain_patchwork")
    expect_identical(plotted$value$patches$layout$guides, "keep")
    expect_false(withVisible(print(plotted$value))$visible)
  }
  draw()
  expect_length(list.files(directory), 3L)
  expect_length(p$get_slice_data("stat"), 2L)
  expect_s3_class(render(p + annotate_coordinates()), "patchwork")
})

test_that("grid drawing respects the viewport, recording, and figure background", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "cell", width = 0.5))
  p <- rendering_fixture()
  grid::grid.draw(p, recording = FALSE)
  expect_identical(grid::current.viewport()$name, "cell")
  expect_length(grid::grid.ls(print = FALSE)$name, 0L)
  expect_false(withVisible(grid::grid.draw(p))$visible)
  expect_identical(grid::current.viewport()$name, "cell")
  drawn <- grid::grid.ls(print = FALSE)$name
  expect_identical(grid::grid.get(drawn[1])$gp$fill, "ivory")
  expect_true("layout" %in% drawn)
})

test_that("ggsave draws a complete specification directly to a single PDF page", {
  directory <- tempfile()
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  p <- rendering_fixture()
  original_device <- grDevices::dev.cur()
  ggplot2::ggsave(file.path(directory, "brain-%d.pdf"), plot = p,
                  width = 5, height = 3, onefile = FALSE)
  expect_identical(grDevices::dev.cur(), original_device)
  expect_identical(list.files(directory), "brain-1.pdf")
  expect_gt(file.size(file.path(directory, "brain-1.pdf")), 0)
  expect_false(is.null(p$ggb_plot$slices))
  expect_s3_class(p + geom_outline("stat"), "ggb")
})

test_that("incomplete plots and standalone components print a hint without drawing", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  expect_output(print(ggbrain()), "images.*slices.*geom_brain")
  expect_output(print(geom_brain("stat")), "images.*slices")
  expect_output(print(slices("k=1")), "images.*geom_brain")
  expect_output(print(ggbrain() + slices("k=1") + geom_outline("stat")), "images")
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  expect_output(print(ggbrain(images = list(stat = img)) + geom_brain("stat")), "slices")
  expect_output(print(ggbrain(images = list(stat = img), slices = "k=1")), "geom_brain")
  expect_length(grid::grid.ls(print = FALSE)$name, 0)
  expect_error(grid::grid.draw(ggbrain()), "incomplete ggbrain")
  expect_warning(plot(ggbrain()), "No brain layers")
  expect_error(print(rendering_fixture() + geom_brain("absent")), "absent")

  # The constructor stores slices on the image collection.
  complete <- ggbrain(images = list(stat = img), slices = "k=1") + geom_outline("stat")
  expect_silent(print(complete))
  expect_true("layout" %in% grid::grid.ls(print = FALSE)$name)
})

test_that("displaying or rendering updates ggplot2::last_plot() for default ggsave()", {
  directory <- tempfile()
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE))
  p <- rendering_fixture()

  rendered <- render(p)
  expect_s3_class(ggplot2::last_plot(), "ggbrain_patchwork")
  expect_length(ggplot2::last_plot(), 2L)

  grDevices::pdf(NULL)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
  print(p)
  lp <- ggplot2::last_plot()
  expect_s3_class(lp, "ggbrain_patchwork")
  expect_length(lp, 2L)

  modified <- rendered + patchwork::plot_annotation(title = "Saved from last_plot")
  print(modified)
  expect_identical(ggplot2::last_plot()$patches$annotation$title, "Saved from last_plot")

  default_pdf <- file.path(directory, "default.pdf")
  explicit_pdf <- file.path(directory, "explicit.pdf")
  # An empty patchwork wrapper also produces a nonempty PDF. Check that
  # the figure-level title actually made it into both files.
  ggplot2::ggsave(default_pdf, width = 5, height = 3, compress = FALSE, useKerning = FALSE)
  ggplot2::ggsave(explicit_pdf, plot = modified, width = 5, height = 3,
                  compress = FALSE, useKerning = FALSE)
  for (path in c(default_pdf, explicit_pdf)) {
    contents <- readBin(path, "raw", file.size(path))
    expect_length(grepRaw("Saved from last_plot", contents, fixed = TRUE), 1L)
  }
})

test_that("rendered patchwork grid.draw, newpage/vp, and blank/NULL figure backgrounds work", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- rendering_fixture()
  rendered <- render(p)

  # grid.draw on ggbrain_patchwork respects viewport and recording
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "pw_cell", width = 0.5))
  grid::grid.draw(rendered, recording = FALSE)
  expect_identical(grid::current.viewport()$name, "pw_cell")
  expect_length(grid::grid.ls(print = FALSE)$name, 0L)
  expect_false(withVisible(grid::grid.draw(rendered))$visible)
  expect_identical(grid::current.viewport()$name, "pw_cell")
  drawn <- grid::grid.ls(print = FALSE)$name
  expect_identical(grid::grid.get(drawn[1])$gp$fill, "ivory")
  expect_true("layout" %in% drawn)

  # print(rendered, newpage = FALSE, vp = ...) respects newpage and vp
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "outer_vp"))
  grid::pushViewport(grid::viewport(name = "target_vp", width = 0.5))
  grid::upViewport()
  print(rendered, newpage = FALSE, vp = "target_vp")
  expect_identical(grid::current.viewport()$name, "outer_vp")
  expect_true("layout" %in% grid::grid.ls(print = FALSE)$name)

  # element_blank() on annotation background does not fall back to last slice's navy fill
  blank_bg <- rendered + patchwork::plot_annotation(
    theme = ggplot2::theme(plot.background = ggplot2::element_blank())
  )
  print(blank_bg)
  drawn_blank <- grid::grid.ls(print = FALSE)$name
  expect_false(any(grepl("^GRID\\.rect\\.", drawn_blank)))
  expect_true("layout" %in% drawn_blank)

  # theme_void() with NULL fill does not draw an opaque default background rectangle
  void_bg <- rendered + patchwork::plot_annotation(theme = ggplot2::theme_void())
  print(void_bg)
  drawn_void <- grid::grid.ls(print = FALSE)$name
  expect_false(any(grepl("^GRID\\.rect\\.", drawn_void)))
  expect_true("layout" %in% drawn_void)
})

test_that("standalone components combine with images() and render() prints a dedicated hint", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))

  # Following print() hints on standalone components works without crashing
  from_geom <- geom_brain("stat") + images(list(stat = img)) + slices("k=1")
  expect_s3_class(render(from_geom), "ggbrain_patchwork")

  from_slices <- slices("k=1") + images(list(stat = img)) + geom_brain("stat")
  expect_s3_class(render(from_slices), "ggbrain_patchwork")

  # Missing images errors cleanly in render() and plot()
  expect_error(render(geom_brain("stat")), "No images added")
  expect_error(plot(geom_brain("stat")), "No images added")

  # Standalone render() component has its own print and grid.draw guidance
  expect_output(print(render()), "\\+ render\\(\\)")
  expect_output(print(render(guides = "keep")), "\\+ render\\(\\)")
  expect_error(grid::grid.draw(render()), "render\\(\\) component")
})

test_that("drawing restores the caller's viewport across branches and failed lookups", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- rendering_fixture()
  rendered <- render(p)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(name = "outer"), grid::viewport(name = "target"))
  grid::upViewport(0)
  grid::pushViewport(grid::viewport(name = "caller"), grid::viewport(name = "cell"))
  before <- grid::current.vpPath()

  for (x in list(p, rendered)) {
    print(x, vp = "target")
    expect_identical(grid::current.vpPath(), before)
    plot(x, vp = grid::viewport(name = "child"))
    expect_identical(grid::current.vpPath(), before)
    print(x, newpage = FALSE)
    expect_identical(grid::current.vpPath(), before)
    expect_error(plot(x, vp = "absent"), "absent")
    expect_identical(grid::current.vpPath(), before)
  }
  grid::upViewport(0)
  print(rendered, vp = "target")
  expect_null(grid::current.vpPath())
})

test_that("figure labels merge by field and leave slice titles alone", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  base <- ggbrain(title = "Original", images = list(stat = img)) +
    slices("k=1", title = "Inferior") + slices("k=2", title = "Superior")
  styled <- base +
    ggplot2::labs(title = "First", caption = "Source") +
    patchwork::plot_annotation(subtitle = "Whole brain", title = "Second", tag_levels = "A") +
    ggplot2::ggtitle("Final") + geom_brain("stat")
  expect_s3_class(styled, "ggb")
  expect_null(styled$ggb_plot$slices)
  r <- render(styled)
  a <- r$patches$annotation
  expect_identical(a$title, "Final")
  expect_identical(a$subtitle, "Whole brain")
  expect_identical(a$caption, "Source")
  expect_identical(a$tag_levels, "A")
  expect_identical(r[[1]]$labels$title, "Inferior")
  expect_identical(r[[2]]$labels$title, "Superior")

  cleared <- render(styled + ggplot2::labs(title = NULL) + patchwork::plot_annotation(caption = NULL))
  expect_null(cleared$patches$annotation$title)
  expect_null(cleared$patches$annotation$caption)
  expect_identical(cleared$patches$annotation$subtitle, "Whole brain")
  expect_identical(render(styled)$patches$annotation$title, "Final")
  expect_identical(render(base + geom_brain("stat"))$patches$annotation$title, "Original")
  expect_null(base$ggb_plot$slices)
  math <- render(styled + ggplot2::labs(title = quote(alpha + beta)))
  expect_identical(math$patches$annotation$title, quote(alpha + beta))
})

test_that("shared themes apply in order beneath slice overrides and preserve native patchwork behavior", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  p <- ggbrain(images = list(stat = img)) +
    ggplot2::theme(legend.position = "top") + ggplot2::theme_minimal() +
    slices("k=1", theme_custom = ggplot2::theme(plot.title = ggplot2::element_text(color = "red"))) +
    geom_brain("stat") + slices("k=2") +
    ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(color = "blue")) +
    patchwork::plot_annotation(theme = ggplot2::theme(plot.title = ggplot2::element_text(color = "green")))
  r <- render(p)
  expect_identical(r[[1]]$theme$plot.title$colour, "red")
  expect_identical(r[[2]]$theme$plot.title$colour, "blue")
  expect_identical(r$patches$annotation$theme$plot.title$colour, "green")
  expect_identical(r$patches$annotation$theme$legend.position, "bottom")
  for (i in 1:2) {
    expect_identical(r[[i]]$theme$legend.position, "bottom")
    expect_s3_class(r[[i]]$theme$panel.background, "element_blank")
  }
  last <- r + ggplot2::theme(legend.position = "left") + ggplot2::labs(title = "Last")
  expect_identical(last[[1]]$theme$legend.position, "bottom")
  expect_identical(last[[2]]$theme$legend.position, "left")
  expect_identical(last[[2]]$labels$title, "Last")
  expect_null(last$patches$annotation$title)
  expect_null(resolve_patchwork_bg(render(p + ggplot2::theme_void())))
})

test_that("layouts combine in order and explicit guide overrides last for one rendering", {
  p <- rendering_fixture()
  expect_identical(render(p)$patches$layout$guides, "collect")
  settings <- ggbrain() + patchwork::plot_layout(ncol = 2, guides = "keep") +
    patchwork::plot_layout(ncol = 1, byrow = FALSE) + ggplot2::labs(title = "Stacked")
  styled <- p + settings
  expect_null(styled$ggb_plot$slices)
  expect_false(is.null(p$ggb_plot$slices))
  r <- render(styled)
  expect_equal(r$patches$layout$ncol, 1)
  expect_false(r$patches$layout$byrow)
  expect_identical(r$patches$layout$guides, "keep")
  expect_identical(r$patches$annotation$title, "Stacked")
  expect_identical(render(styled, guides = "auto")$patches$layout$guides, "auto")
  expect_identical((styled + render(guides = "collect"))$patches$layout$guides, "collect")
  expect_identical(styled$plot()$patches$layout$guides, "keep")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  gt <- patchwork::patchworkGrob(r)$layout
  expect_gt(gt$t[gt$name == "background-2"], gt$t[gt$name == "background-1"])
  reversed <- render(p + patchwork::plot_layout(design = "BA"))
  gt <- patchwork::patchworkGrob(reversed)$layout
  expect_gt(gt$l[gt$name == "background-1"], gt$l[gt$name == "background-2"])
})

test_that("printing and saving retain figure annotations, tags and a shared bottom legend", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- rendering_fixture() + ggplot2::labs(title = "Full montage", caption = "Data source") +
    ggplot2::theme(legend.position = "bottom") + patchwork::plot_layout(ncol = 2) +
    patchwork::plot_annotation(tag_levels = "A", tag_prefix = "Slice ") +
    annotate_coordinates()
  print(p)
  r <- ggplot2::last_plot()
  expect_identical(r$patches$annotation$title, "Full montage")
  gt <- patchwork::patchworkGrob(r)$layout
  expect_equal(sum(gt$name == "guide-box"), 1L)
  expect_gt(gt$t[gt$name == "guide-box"], gt$b[gt$name == "panel-area"])
  grid::grid.draw(p)
  expect_identical(ggplot2::last_plot()$patches$annotation$caption, "Data source")
  for (obj in list(p, render(p))) {
    path <- tempfile(fileext = ".pdf")
    ggplot2::ggsave(path, plot = obj, width = 6, height = 4, compress = FALSE, useKerning = FALSE)
    contents <- readBin(path, "raw", file.size(path))
    for (label in c("Full montage", "Data source", "Slice A", "Slice B")) {
      expect_length(grepRaw(label, contents, fixed = TRUE), 1L)
    }
    unlink(path)
  }
})

test_that("complete themes resolve inherited figure backgrounds while blank and transparent themes skip them", {
  p <- rendering_fixture()
  for (th in list(ggplot2::theme_bw(), ggplot2::theme_gray(),
                  ggplot2::theme_classic(), ggplot2::theme_dark())) {
    expect_identical(resolve_patchwork_bg(render(p + th)), "white")
  }
  expect_identical(
    resolve_patchwork_bg(render(p + patchwork::plot_annotation(theme = ggplot2::theme_bw()))),
    "white"
  )
  expect_identical(
    resolve_patchwork_bg(render(p + ggplot2::theme_bw() + ggplot2::theme(rect = ggplot2::element_rect(fill = "ivory")))),
    "ivory"
  )
  for (th in list(ggplot2::theme_void(),
                  ggplot2::theme(plot.background = ggplot2::element_blank()),
                  ggplot2::theme(plot.background = ggplot2::element_rect(fill = NA)),
                  ggplot2::theme(plot.background = ggplot2::element_rect(fill = "transparent")))) {
    expect_null(resolve_patchwork_bg(render(p + th)))
  }

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::grid.draw(p + ggplot2::theme_bw())
  drawn <- grid::grid.ls(print = FALSE)$name
  expect_identical(grid::grid.get(drawn[1])$gp$fill, "white")
})

test_that("figure text inherits base_size and centers subtitles while remaining overridable", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  p <- ggbrain(images = list(stat = img), base_size = 20) +
    slices("k=1") + geom_brain("stat") +
    ggplot2::labs(title = "Main", subtitle = "Sub", caption = "Cap")
  r <- render(p)
  ann <- r$patches$annotation$theme
  expect_equal(ann$text$size, 20)
  expect_equal(ann$plot.title$size, 28)
  expect_equal(ann$plot.title$hjust, 0.5)
  expect_equal(ann$plot.subtitle$hjust, 0.5)

  resolved <- ggplot2::theme_get() + ann
  expect_equal(ggplot2::calc_element("plot.subtitle", resolved)$size, 20)
  expect_equal(ggplot2::calc_element("plot.caption", resolved)$size, 16)

  custom <- render(p + ggplot2::theme(plot.subtitle = ggplot2::element_text(hjust = 0, size = 12)))
  expect_equal(custom$patches$annotation$theme$plot.subtitle$hjust, 0)
  expect_equal(custom$patches$annotation$theme$plot.subtitle$size, 12)
})
