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
  }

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
})

test_that("all region geoms reject the old label column syntax at construction", {
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    expect_error(geom("atlas", "region"), "aes(label = region)", fixed = TRUE)
    expect_error(geom("atlas", label_column = "region"), "aes(label = region)", fixed = TRUE)
    expect_error(geom("atlas", ggplot2::aes(label = id), label_column = "region"), "label_column")
  }
})
