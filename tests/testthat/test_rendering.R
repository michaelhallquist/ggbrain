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
