# Inspect guides after both patchwork collection and ggbrain's final comparison.
drawn_guides <- function(x) {
  gt <- ggbrain_patchwork_grob(x)
  box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
  box$grobs[box$layout$name == "guides"]
}

guide_montage <- function(scale, bg = "white") {
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  ggbrain(images = list(stat = img), bg_color = bg) + slices("k=1") +
    geom_brain("stat", fill_scale = scale, unify_scales = FALSE)
}

test_that("matching colourbar labels at different positions retain both scales", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  scale <- function(upper) {
    ggplot2::scale_fill_gradient("Signal", limits = c(0, upper), breaks = c(0, 5, 10))
  }
  brain <- guide_montage(scale(10))
  chart <- ggplot2::ggplot(data.frame(x = 1:10), ggplot2::aes(x, x, fill = x)) +
    ggplot2::geom_col() + ggplot2::theme_minimal()
  for (pos in c("right", "bottom")) {
    count <- function(other) {
      x <- (brain | other) + ggplot2::theme(legend.position = pos)
      length(drawn_guides(render(x, guides = "collect")))
    }
    expect_equal(count(chart + scale(20)), 2L)
    expect_equal(count(guide_montage(scale(20))), 2L)
    expect_equal(count(chart + scale(10)), 1L)
    expect_equal(count(guide_montage(scale(10))), 1L)
  }

  # Patchwork compares the ordinary charts before ggbrain sees the guide box.
  short <- chart + scale(10)
  long <- chart + scale(20)
  expect_length(drawn_guides(render(brain | short | long, guides = "collect")), 2L)
  expect_length(drawn_guides(render(brain | long | short, guides = "collect")), 2L)
})

test_that("rectangle keys preserve different linewidth mappings", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  brain <- guide_montage(ggplot2::scale_fill_gradient()) + ggplot2::theme(legend.position = "none")
  bars <- function(widths) {
    ggplot2::ggplot(data.frame(x = 1:3, group = factor(1:3)), ggplot2::aes(x, x, linewidth = group)) +
      ggplot2::geom_col(fill = NA, colour = "red") +
      ggplot2::scale_linewidth_manual("Group", values = widths)
  }
  w <- c(0.1, 0.5, 2)
  expect_length(drawn_guides(render(brain | bars(w) | bars(rev(w)), guides = "collect")), 2L)
  expect_length(drawn_guides(render(brain | bars(w) | bars(w), guides = "collect")), 1L)
})

test_that("standalone figure themes respect explicit colourbar directions", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- guide_montage(ggplot2::scale_fill_gradient(
    "Signal", guide = ggplot2::guide_colourbar(direction = "horizontal")
  ))
  horizontal <- function(r) {
    guide <- drawn_guides(r)[[1L]]
    bar <- guide$grobs[[which(guide$layout$name == "bar")]]
    ncol(bar$raster) > nrow(bar$raster)
  }
  expect_true(horizontal(render(p + theme_figure(legend.position = "right"))))
  expect_true(horizontal(render(p + patchwork::plot_annotation(theme = ggplot2::theme_bw()))))
  expect_true(horizontal(render(p) + patchwork::plot_annotation(theme = ggplot2::theme(legend.position = "right"))))
  expect_false(horizontal(render(p | p, guides = "collect")))
})

test_that("a hidden figure legend with direction leaves kept slice guides visible", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- guide_montage(ggplot2::scale_fill_gradient("Signal")) +
    theme_figure(legend.position = "none", legend.direction = "horizontal")
  r <- render(p)
  expect_false(identical(r[[1]]$theme$legend.position, "none"))
  expect_false("guide-box" %in% ggbrain_patchwork_grob(r)$layout$name)
  kept <- r + patchwork::plot_layout(guides = "keep")
  labels <- unlist(extract_grob_labels(ggbrain_patchwork_grob(kept)))
  expect_equal(sum(labels == "Signal"), 1L)
})

test_that("post-render canvas changes refresh automatic legend backdrops", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- guide_montage(ggplot2::scale_fill_gradient("Signal"))
  chart <- ggplot2::ggplot(data.frame(x = 1), ggplot2::aes(x, x)) + ggplot2::geom_point()
  canvas <- function(colour) {
    patchwork::plot_annotation(theme = ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = colour, colour = NA)
    ))
  }
  backdrop <- function(r) {
    guide <- drawn_guides(r)[[1L]]
    i <- which(guide$layout$name == "background")
    if (length(i)) guide$grobs[[i]]$gp$fill
  }
  light <- render(p | chart, guides = "collect")
  dark <- render((p | chart) + canvas("black"), guides = "collect")
  expect_identical(backdrop(light + canvas("black")), "white")
  expect_null(backdrop(dark + canvas("white")))
  expect_null(backdrop(light))
  expect_identical(backdrop(dark), "white")
  custom <- p + ggplot2::theme(legend.background = ggplot2::element_rect(fill = "purple"))
  expect_identical(backdrop(render(custom | chart, guides = "collect") + canvas("black")), "purple")
})
