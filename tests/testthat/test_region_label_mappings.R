test_that("all region geoms map label expressions and preserve colors across slices", {
  atlas <- array(0, c(12, 12, 3))
  atlas[2:4, 2:4, 1] <- 1
  atlas[7:9, 7:9, 1:2] <- 2
  atlas[2:4, 2:4, 2] <- 3
  atlas[11, 11, ] <- 4
  lookup <- data.frame(value = 1:4, region = c("A", "B", "C", "tiny"),
                       network = c("Front", "Motor", "Visual", "Hidden"))
  base <- ggbrain(text_color = "white") +
    images(list(underlay = RNifti::asNifti(atlas * 0 + 1))) +
    images(list(atlas = RNifti::asNifti(atlas)), labels = lookup) +
    slices(c("k=1", "k=2", "k=3")) + geom_brain("underlay")
  suffix <- " ROI"
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    p <- base + geom("atlas", ggplot2::aes(label = paste0(region, suffix), color = network), min_px = 2L)
    fig <- render(p)
    built <- lapply(1:3, function(i) ggplot2::ggplot_build(fig[[i]]))
    marks <- lapply(built, function(panel) tail(panel$data, 1L)[[1L]])
    expect_equal(marks[[1]]$label, c("A ROI", "B ROI"))
    expect_equal(marks[[2]]$label, c("B ROI", "C ROI"))
    expect_length(marks[[3]]$label, 0L)
    expect_identical(marks[[1]]$colour[2L], marks[[2]]$colour[1L])
    expect_length(unique(marks[[1]]$colour), 2L)
    expect_equal(built[[1]]$plot$scales$get_scales("colour")$get_limits(), c("Front", "Motor", "Visual"))
    expect_equal(fig[[1]]$labels$colour, "network")

    montage <- patchwork::patchworkGrob(fig)
    legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
    expect_equal(sum(legend$layout$name == "guides"), 1L)
  }

  hidden <- render(base + geom_region_text("atlas", ggplot2::aes(label = region, color = network),
                                          show.legend = FALSE))
  expect_false("guide-box" %in% patchwork::patchworkGrob(hidden)$layout$name)

  fixed <- render(base + geom_region_text("atlas", ggplot2::aes(label = region)))
  expect_identical(unique(tail(ggplot2::ggplot_build(fixed[[1]])$data, 1L)[[1]]$colour), "white")

  fig <- render(base + geom_region_text("atlas", ggplot2::aes(label = value, color = 2 * value), min_px = 2L))
  expect_equal(fig[[1]]$scales$get_scales("colour")$get_limits(), c(2, 6))
  expect_equal(fig[[2]]$scales$get_scales("colour")$get_limits(), c(2, 6))
})

test_that("default and mapped region labels retain fixed styling", {
  d <- data.frame(dim1 = 1:2, dim2 = 1:2, n = 2L, label = c("a", "b"), id = 2:3)
  build <- function(...) {
    ggplot2::ggplot_build(ggplot2::ggplot() + ggbrain_label$new(data = d, geom = "label", ...))$data[[1]]
  }
  expect_identical(build()$label, d$label)
  expect_identical(build(mapping = ggplot2::aes(label = id))$label, d$id)
  mapped <- build(mapping = ggplot2::aes(color = id), fill = "beige")
  expect_identical(mapped$label, d$label)
  expect_true(all(mapped$fill == "beige"))
  expect_error(build(mapping = ggplot2::aes(color = id), color = "red"), "fixed color")
  expect_error(build(mapping = ggplot2::aes(x = id)), "Unsupported region label")
  expect_error(build(mapping = ggplot2::aes(label = absent)), "absent")
  expect_error(build(mapping = ggplot2::aes(label = if (FALSE) id)), "label mapping")
  expect_error(build(mapping = ggplot2::aes(color = if (FALSE) id)), "color mapping")
  literal <- build(mapping = ggplot2::aes(color = I(c("red", "blue"))))
  expect_equal(as.character(literal$colour), c("red", "blue"))
})

test_that("all region geoms reject the old label column syntax at construction", {
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    expect_error(geom("atlas", "region"), "aes(label = region)", fixed = TRUE)
    expect_error(geom("atlas", label_column = "region"), "aes(label = region)", fixed = TRUE)
    expect_error(geom("atlas", ggplot2::aes(label = id), label_column = "region"), "label_column")
  }
})

test_that("single slices and montages use only visible labels for color limits", {
  d <- data.frame(dim1 = 1:4, dim2 = 1:4, n = 5L, label = c("A", "B", "", NA), id = 1:4)
  layer <- ggbrain_label$new(d, mapping = ggplot2::aes(color = id))
  single <- ggplot2::ggplot_build(ggplot2::ggplot() + layer)
  expect_identical(single$data[[1]]$label, c("A", "B"))
  expect_equal(single$plot$scales$get_scales("colour")$get_limits(), c(1, 2))
  layer$mapping <- ggplot2::aes(label = NA_character_, color = id)
  expect_length((ggplot2::ggplot() + layer)$layers, 0L)
  expect_null(shared_region_color_scale(list(list(layer), list(layer))))
})

test_that("ordered color mappings preserve the atlas order and ggplot2 palette", {
  d <- data.frame(dim1 = 1:3, dim2 = 1:3, n = 5L, label = c("B", "C", "A"))
  d$group <- ordered(d$label, levels = c("A", "B", "C", "unused"))
  layer <- function(rows, mapping = ggplot2::aes(color = group)) {
    ggbrain_label$new(d[rows, ], mapping = mapping)
  }
  a <- layer(1:2)
  b <- layer(2:3)
  scale <- shared_region_color_scale(list(list(a), list(b)))
  expect_identical(scale$get_limits(), c("A", "B", "C"))
  full <- ggplot2::ggplot_build(ggplot2::ggplot() + layer(1:3))
  first <- ggplot2::ggplot_build(ggplot2::ggplot() + scale + a)
  expect_identical(first$data[[1]]$colour, full$data[[1]]$colour[1:2])

  local_order <- ggplot2::aes(color = ordered(label))
  slices <- list(list(layer(1:2, local_order)), list(layer(2:3, local_order)))
  expect_setequal(shared_region_color_scale(slices)$get_limits(), c("A", "B", "C"))
})

test_that("a slice with all missing colors can share a numeric scale", {
  d <- data.frame(dim1 = 1:2, dim2 = 1:2, n = 5L, label = c("A", "B"))
  a <- ggbrain_label$new(d, mapping = ggplot2::aes(color = NA))
  b <- ggbrain_label$new(d, mapping = ggplot2::aes(color = dim1))
  scale <- shared_region_color_scale(list(list(a), list(b)))
  first <- ggplot2::ggplot_build(ggplot2::ggplot() + scale + a)
  expect_equal(first$plot$scales$get_scales("colour")$get_limits(), c(1, 2))
  a$mapping <- ggplot2::aes(color = label)
  expect_error(shared_region_color_scale(list(list(a), list(b))), "discrete or all use continuous")
})
