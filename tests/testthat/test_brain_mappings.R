test_that("geom_brain validates mappings and distinguishes fixed aesthetics", {
  expect_identical(names(formals(geom_brain))[1:3], c("definition", "mapping", "name"))
  expect_error(geom_brain("atlas", "old name"), "aes")
  expect_error(geom_brain("atlas", ggplot2::aes(color = value)), "geom_outline")
  expect_error(geom_brain("atlas", ggplot2::aes(fill = value, size = value)), "size")
  expect_error(geom_brain("atlas", ggplot2::aes(fill = value), fill = "red"), "fixed fill")
  expect_error(geom_brain("atlas", ggplot2::aes(alpha = value), alpha = 0.5), "fixed alpha")
  expect_error(geom_brain("atlas", alpha_cutoff = 2, alpha = 0.5), "fixed alpha")
  expect_no_error(geom_brain("atlas", ggplot2::aes(alpha = value), fill = "red"))
  expect_no_error(geom_brain("atlas", ggplot2::aes(fill = value), alpha = 0.5))
})

test_that("fill expressions train, draw and control cutoff opacity from the same pixels", {
  atlas <- array(c(0, 1, 2, 1, 0, 3, 4, 3), c(2, 2, 2))
  stats <- data.frame(value = 1:4, beta = c(-6, -8, 0, 10), se = c(2, 4, 1, 2))
  base <- ggbrain() + images(list(atlas = RNifti::asNifti(atlas)), labels = stats) +
    slices(c("k=1", "k=2"))
  calls <- 0L
  ratio <- function(x, y) {
    calls <<- calls + 1L
    x / y
  }
  column <- "se"
  layer <- geom_brain("atlas", ggplot2::aes(fill = ratio(beta, .data[[column]])),
                      name = "Estimate", alpha_cutoff = 5, alpha_power = 1,
                      fill_scale = ggplot2::scale_fill_gradient2())
  fig <- render(base + layer)
  expect_equal(calls, 2L)
  for (i in 1:2) {
    panel <- ggplot2::ggplot_build(fig[[i]])
    scale <- panel$plot$scales$get_scales("fill")
    expect_equal(scale$get_limits(), c(-3, 5))
    expect_identical(scale$name, "Estimate")
    pixels <- panel$data[[1]]
    ids <- atlas[cbind(pixels$x, pixels$y, i)]
    expected <- (stats$beta / stats$se)[match(ids, stats$value)]
    expect_equal(pixels$alpha, ifelse(is.na(expected), 0, abs(expected) / 5))
    expect_equal(pixels$fill, scale$map(expected))
    expect_match(panel$plot$scales$get_scales("alpha")$name, "ratio")
  }
  expect_equal(calls, 2L)
  signed <- render(base + geom_brain("atlas", ggplot2::aes(fill = beta / se)))
  expect_length(signed[[1]]$layers, 2L)
  expect_length(signed[[2]]$layers, 2L)
  local <- render(base + geom_brain("atlas", ggplot2::aes(fill = beta / se), unify_scales = FALSE))
  expect_equal(ggplot2::ggplot_build(local[[1]])$plot$scales$get_scales("fill")$get_limits(), c(-3, -2))
  expect_equal(ggplot2::ggplot_build(local[[2]])$plot$scales$get_scales("fill")$get_limits(), c(0, 5))
})

test_that("expressions support categorical results, caller variables and masked constants", {
  atlas <- array(c(0, 1, 2, 1, 0, 2, 3, 2), c(2, 2, 2))
  stats <- data.frame(value = 1:3, region = c("A", "B", "C"), side = c("L", "R", "L"))
  base <- ggbrain() + images(list(atlas = RNifti::asNifti(atlas)), labels = stats) +
    slices(c("k=1", "k=2"))
  order <- c("L-C", "R-B", "L-A")
  fig <- render(base + geom_brain("atlas", ggplot2::aes(
    fill = factor(paste(side, region, sep = "-"), levels = .env$order)
  )))
  for (i in 1:2) {
    panel <- ggplot2::ggplot_build(fig[[i]])
    expect_equal(panel$plot$scales$get_scales("fill")$get_limits(), order)
    px <- panel$data[[1]]
    expect_true(px$fill[px$x == 1 & px$y == 1] %in% c(NA, "transparent"))
  }
  fig <- render(base + geom_brain("atlas", ggplot2::aes(fill = "all parcels")))
  pixels <- ggplot2::ggplot_build(fig[[1]])$data[[1]]
  expect_equal(sum(!pixels$fill %in% c(NA, "transparent")), 3L)
})

test_that("fill can reference aligned images and contrasts, including measured zeros", {
  effect <- array(1:8, c(2, 2, 2))
  offset <- array(rep(c(0, 1, 2, 3), 2), dim(effect))
  base <- ggbrain() + images(list(effect = RNifti::asNifti(effect), offset = RNifti::asNifti(offset))) +
    define(double := effect * 2) + slices("k=1")
  fig <- render(base + geom_brain("effect", ggplot2::aes(fill = double - offset)))
  expect_equal(fig[[1]]$scales$get_scales("fill")$get_limits(), c(2, 5))
})

test_that("invalid or replaced expressions do not leave stale fill or alpha", {
  d <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d$value <- c(1, 2, 3, NA)
  d$se <- 2
  layer <- ggbrain_layer_brain$new(definition = "atlas", data = d, alpha_cutoff = 2,
                                   mapping = ggplot2::aes(fill = value / se))
  before <- layer$data
  expect_error(layer$mapping <- ggplot2::aes(fill = c(1, 2)), "one value per pixel")
  expect_error(layer$mapping <- ggplot2::aes(fill = list(value)), "Mapped fill")
  expect_error(layer$mapping <- ggplot2::aes(fill = value + absent), "absent")
  expect_identical(layer$data, before)
  layer$mapping <- ggplot2::aes(fill = ifelse(value > 1, "high", "low"))
  expect_true(layer$categorical_fill)
  expect_s3_class(layer$fill_scale, "ScaleDiscrete")
  layer$mapping <- ggplot2::aes(fill = value + se)
  expect_false(layer$categorical_fill)
  expect_s3_class(layer$fill_scale, "ScaleContinuous")
  expect_equal(layer$data$value, d$value)
})

test_that("cleaned pixels determine computed fill, cutoff opacity and scale limits", {
  atlas <- array(1, c(5, 5, 2))
  atlas[3, 3, ] <- 0
  stats <- data.frame(value = 1, beta = 6, se = 2)
  g <- ggbrain() + images(list(atlas = RNifti::asNifti(atlas)), labels = stats) +
    slices("k=1") + geom_brain("atlas", ggplot2::aes(fill = beta / se),
                                fill_holes = 1L, alpha_cutoff = 6)
  panel <- ggplot2::ggplot_build(render(g)[[1]])
  expect_equal(panel$plot$scales$get_scales("fill")$get_limits(), c(3, 3))
  expect_equal(panel$data[[1]]$alpha, rep(0.25, 25))
})

test_that("an empty result on one slice shares the numeric scale of the next", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  base <- ggbrain() + images(list(stat = img)) + slices(c("k=1", "k=2"))
  fig <- render(base + geom_brain("stat", ggplot2::aes(fill = ifelse(value > 4, value, NA))))
  for (i in 1:2) {
    expect_equal(ggplot2::ggplot_build(fig[[i]])$plot$scales$get_scales("fill")$get_limits(), c(5, 8))
  }
  coords <- render(base + geom_brain("stat", ggplot2::aes(fill = dim1)))
  expect_equal(ggplot2::ggplot_build(coords[[1]])$data[[1]]$x, c(1, 2, 1, 2))
})
