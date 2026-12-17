alpha_fixture <- function() {
  img <- RNifti::asNifti(array(1:16, c(4, 2, 2)))
  ggbrain() + images(list(z = img)) + slices(c("k=1", "k=2"))
}

test_that("alpha scales use displayed pixels, transformations and independent fill limits", {
  scale <- ggplot2::scale_alpha_continuous(
    "Magnitude", range = c(0.2, 1), transform = "sqrt",
    breaks = c(1, 4, 9), labels = c("one", "four", "nine"),
    guide = ggplot2::guide_legend(order = 7, override.aes = list(fill = "orange"))
  )
  p <- alpha_fixture() + geom_brain("z", ggplot2::aes(
    fill = ifelse(value == 16, NA, value - 4.5), alpha = value
  ), alpha_scale = scale)
  b <- ggbrain_build(p)
  domains <- b$scales[b$scales$aesthetic == "alpha", ]
  expect_equal(domains$limits, rep(list(sqrt(c(1, 15))), 2))
  expect_equal(domains$type, rep("continuous", 2))
  fig <- render(b)
  expect_no_warning(patchwork::patchworkGrob(fig))
  for (i in 1:2) {
    d <- ggbrain_layer_data(b, 1, i)
    expected <- ifelse(d$value == 16, 0, 0.2 + 0.8 * (sqrt(d$value) - 1) / (sqrt(15) - 1))
    expect_equal(d$.ggbrain_alpha, expected)
    expect_equal(d$.ggbrain_alpha_input, ifelse(d$value == 16, NA, d$value))
    built <- ggplot2::ggplot_build(fig[[i]])
    expect_equal(Reduce(`+`, lapply(built$data, "[[", "alpha")), expected)
    key <- built$plot$scales$get_scales("alpha")
    expect_identical(key$name, "Magnitude")
    expect_equal(key$get_breaks(), 1:3)
    expect_equal(key$get_labels(), c("one", "four", "nine"))
    expect_equal(key$guide$params$order, 7)
    expect_identical(key$guide$params$override.aes$fill, "orange")
  }
  expect_null(scale$limits)
  expect_null(scale$range$range)
  expect_null(scale$guide$params$override.aes$ggbrain_opacity_fill)
})

test_that("fixed fills train alpha locally or across slices without training on background", {
  base <- alpha_fixture() + define("visible := z[z < 16]")
  make <- function(unify, limits = NULL) {
    base + geom_brain("visible", ggplot2::aes(alpha = z), fill = "navy",
                      alpha_scale = ggplot2::scale_alpha_continuous(limits = limits),
                      unify_scales = unify)
  }
  b <- ggbrain_build(make(FALSE))
  expect_equal(b$scales$limits, list(c(1, 8), c(9, 15)))
  panel <- render(b)[[2]]
  key <- panel$scales$get_scales("alpha")
  expect_identical(key$name, "z")
  expect_identical(key$guide$params$override.aes$fill, "navy")
  expect_equal(ggplot2::ggplot_build(panel)$data[[1]]$alpha, c(seq(0.1, 1, length.out = 7), 0))
  expect_equal(ggbrain_build(make(TRUE, c(0, NA)))$scales$limits, rep(list(c(0, 15)), 2))
  expect_equal(ggbrain_build(make(TRUE, function(x) c(0, max(x) * 2)))$scales$limits,
               rep(list(c(0, 30)), 2))
})

test_that("discrete alpha respects factor order, missing values and repeated scale isolation", {
  p <- alpha_fixture() +
    geom_brain("z", ggplot2::aes(alpha = factor(ifelse(value <= 8, "low", "high"),
                                               levels = c("high", "low"))),
               alpha_scale = ggplot2::scale_alpha_manual(values = c(0.9, 0.3)), fill = "navy") +
    geom_brain("z", ggplot2::aes(alpha = ifelse(value <= 8, NA, value)),
               alpha_scale = ggplot2::scale_alpha_continuous(range = c(0.2, 1), guide = "none"))
  b <- ggbrain_build(p)
  expect_equal(b$scales$limits[b$scales$type == "discrete"], rep(list(c("high", "low")), 2))
  fig <- render(b)
  expect_no_warning(patchwork::patchworkGrob(fig))
  for (i in 1:2) {
    panel <- ggplot2::ggplot_build(fig[[i]])
    expect_equal(panel$data[[1]]$alpha_ggnewscale_1, rep(c(0.3, 0.9)[i], 8))
    expect_equal(panel$data[[2]]$alpha, if (i == 1) rep(0, 8) else seq(0.2, 1, length.out = 8))
    expect_identical(panel$plot$scales$get_scales("alpha")$guide, "none")
  }
})

test_that("identity, binned and continuous scales keep missing pixels transparent", {
  for (scale in list(ggplot2::scale_alpha_identity(), ggplot2::scale_alpha_binned(),
                     ggplot2::scale_alpha_continuous(range = c(0.3, 1)))) {
    p <- alpha_fixture() + geom_brain("z", ggplot2::aes(alpha = ifelse(value == 2, NA, value / 16)),
                                     alpha_scale = scale, show_legend = FALSE)
    b <- ggbrain_build(p)
    panel <- render(b)[[1]]
    expect_identical(panel$scales$get_scales("alpha")$guide, "none")
    pixels <- ggplot2::ggplot_build(panel)$data[[1]]$alpha
    expect_equal(pixels, ggbrain_layer_data(b, 1)$.ggbrain_alpha)
    expect_equal(pixels[2], 0)
    expect_true(all(pixels[-2] > 0))
  }
})

test_that("alpha scales reject incompatible settings and preserve valid mappings on errors", {
  scale <- ggplot2::scale_alpha_continuous()
  m <- ggplot2::aes(alpha = value)
  expect_error(geom_brain("z", alpha_scale = scale), "requires aes")
  expect_error(geom_brain("z", m, alpha = 0.4, alpha_scale = scale), "fixed alpha")
  expect_error(geom_brain("z", m, alpha_cutoff = 2, alpha_scale = scale), "alpha_cutoff")
  expect_error(geom_brain("z", m, alpha_scale = ggplot2::scale_fill_gradient()), "alpha only")
  expect_error(geom_brain("z", m, alpha_scale = "alpha"), "alpha only")
  d <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d$value <- 1:4
  layer <- ggbrain_layer_brain$new(data = d, definition = "z", mapping = m, alpha_scale = scale)
  expect_error(layer$mapping <- ggplot2::aes(fill = value), "requires aes")
  expect_error(layer$mapping <- ggplot2::aes(alpha = value > 2), "both be continuous")
  expect_error(layer$alpha_scale <- ggplot2::scale_alpha_manual(values = 1), "both be continuous")
  expect_error(layer$alpha_scale <- NULL, "between 0 and 1")
  expect_equal(layer$data$.ggbrain_alpha, 1:4)
  layer$mapping <- ggplot2::aes(alpha = value / 4)
  layer$alpha_scale <- NULL
  expect_equal(layer$data$.ggbrain_alpha, (1:4) / 4)
  expect_error(ggbrain_build(alpha_fixture() + geom_brain("z", m, alpha_scale = ggplot2::scale_alpha_identity())),
               "between 0 and 1")
})

test_that("named manual scales handle an empty selection and a real zero input", {
  p <- alpha_fixture() +
    geom_brain("z", ggplot2::aes(alpha = ifelse(value > 8, "high", NA)),
               alpha_scale = ggplot2::scale_alpha_manual(values = c(high = 0.8)),
               unify_scales = FALSE, fill = "red") +
    geom_brain("z", ggplot2::aes(alpha = value - 1),
               alpha_scale = ggplot2::scale_alpha_continuous(range = c(0.25, 1)))
  expect_no_warning(b <- ggbrain_build(p))
  expect_equal(ggbrain_layer_data(b, 1, 1)$.ggbrain_alpha, rep(0, 8))
  expect_equal(ggbrain_layer_data(b, 1, 2)$.ggbrain_alpha, rep(0.8, 8))
  expect_equal(ggbrain_layer_data(b, 2, 1)$.ggbrain_alpha[1], 0.25)
  expect_no_warning(patchwork::patchworkGrob(render(b)))
})
