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

test_that("binned alpha scales handle constant slices and order = 0 swatch overrides", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (val in c(0, 5)) {
    for (unify in c(TRUE, FALSE)) {
      p <- alpha_fixture() + geom_brain(
        "z", ggplot2::aes(alpha = ifelse(value == 16, NA, val)),
        alpha_scale = ggplot2::scale_alpha_binned(range = c(0.2, 1)),
        unify_scales = unify
      )
      b <- ggbrain_build(p)
      fig <- render(b)
      expect_no_warning(ggbrain_patchwork_grob(fig))
      for (i in 1:2) {
        d <- ggbrain_layer_data(b, 1, i)$.ggbrain_alpha
        expected <- ifelse(ggbrain_layer_data(b, 1, i)$value == 16, 0, 0.6)
        expect_equal(d, expected)
        expect_equal(ggplot2::ggplot_build(fig[[i]])$data[[1]]$alpha, expected)
      }
    }
  }

  # Binned scales keep ggbrain's swatch override even when order = 0.
  d4 <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d4$value <- 1:4
  layer <- ggbrain_layer_brain$new(
    definition = "z", data = d4, mapping = ggplot2::aes(alpha = value), fill = "navy",
    alpha_scale = ggplot2::scale_alpha_binned("Binned", range = c(0.2, 1))
  )
  g <- layer$add_to_gg(ggplot2::ggplot(), guide_order = list(alpha = 0L))
  sc <- g$scales$get_scales("alpha")
  expect_s3_class(sc$guide, "GuideBins")
  expect_identical(sc$guide$params$override.aes$fill, "navy")
  expect_identical(sc$guide$params$override.aes$ggbrain_opacity_fill, "navy")
})

test_that("identity alpha scales with legends unify limits and deduplicate across slices", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (breaks in list(c(0.25, 0.5, 1), ggplot2::waiver())) {
    p <- alpha_fixture() + geom_brain(
      "z", ggplot2::aes(alpha = value / 16), fill = "navy",
      alpha_scale = ggplot2::scale_alpha_identity("IdAlpha", guide = "legend", breaks = breaks)
    )
    fig <- render(p)
    gt <- ggbrain_patchwork_grob(fig)
    box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    expect_equal(sum(box$layout$name == "guides"), 1L)
    for (i in 1:2) {
      sc <- ggplot2::ggplot_build(fig[[i]])$plot$scales$get_scales("alpha")
      expect_equal(sc$get_limits(), c(1 / 16, 1))
      if (is.numeric(breaks)) expect_equal(sc$get_breaks(), breaks)
    }
  }
})

test_that("log transforms mask non-finite transformed inputs cleanly and honor oob_squish_any", {
  p <- alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value - 3),
    alpha_scale = ggplot2::scale_alpha_continuous(transform = "log10", range = c(0.2, 1))
  )
  b <- suppressWarnings(ggbrain_build(p))
  fig <- suppressWarnings(render(b))
  d1 <- ggbrain_layer_data(b, 1, 1)$.ggbrain_alpha
  g1 <- suppressWarnings(ggplot2::ggplot_build(fig[[1]])$data[[1]]$alpha)
  expect_equal(d1, g1)
  expect_equal(d1[1:3], c(0, 0, 0))
  expect_equal(d1[4], 0.2)

  p_sq <- alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value - 1),
    alpha_scale = ggplot2::scale_alpha_continuous(
      transform = "log10", range = c(0.2, 1), oob = scales::oob_squish_any
    )
  )
  b_sq <- suppressWarnings(ggbrain_build(p_sq))
  fig_sq <- suppressWarnings(render(b_sq))
  d_sq <- ggbrain_layer_data(b_sq, 1, 1)$.ggbrain_alpha
  g_sq <- suppressWarnings(ggplot2::ggplot_build(fig_sq[[1]])$data[[1]]$alpha)
  expect_equal(d_sq, g_sq)
  expect_equal(d_sq[1], 0.2)
})

test_that("waiver and guide_none guides work cleanly on alpha scales", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p_cont <- alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value), fill = "navy",
    alpha_scale = ggplot2::scale_alpha_continuous("Cont", guide = ggplot2::waiver())
  )
  fig_cont <- render(p_cont)
  expect_no_warning(ggbrain_patchwork_grob(fig_cont))
  expect_s3_class(fig_cont[[1]]$scales$get_scales("alpha")$guide, "GuideLegend")
  expect_false(inherits(fig_cont[[1]]$scales$get_scales("alpha")$guide, "GuideColourbar"))

  p_bin <- alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value), fill = "navy",
    alpha_scale = ggplot2::scale_alpha_binned("Bin", guide = ggplot2::waiver())
  )
  fig_bin <- render(p_bin)
  expect_no_warning(ggbrain_patchwork_grob(fig_bin))
  expect_s3_class(fig_bin[[1]]$scales$get_scales("alpha")$guide, "GuideBins")

  p_none <- alpha_fixture() +
    geom_brain("z", ggplot2::aes(alpha = value),
               fill_scale = ggplot2::scale_fill_gradient("Fill1"),
               alpha_scale = ggplot2::scale_alpha_continuous("Hidden", guide = ggplot2::guide_none())) +
    geom_brain("z", fill_scale = ggplot2::scale_fill_gradient("Fill2"))
  fig_none <- render(p_none)
  expect_true(guide_is_suppressed(ggplot2::guide_none()))
  gt <- ggbrain_patchwork_grob(fig_none)
  box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
  expect_equal(sum(box$layout$name == "guides"), 2L)
})

test_that("decreasing transforms with one-sided NA limits resolve in data space consistently with fill_scale", {
  b_low <- ggbrain_build(alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value),
    alpha_scale = ggplot2::scale_alpha_continuous(transform = "reverse", limits = c(0, NA), range = c(0.2, 1))
  ))
  expect_equal(b_low$scales$limits[b_low$scales$aesthetic == "alpha"], rep(list(c(-16, 0)), 2))
  fig_low <- render(b_low)
  expect_equal(
    ggbrain_layer_data(b_low, 1, 1)$.ggbrain_alpha,
    ggplot2::ggplot_build(fig_low[[1]])$data[[1]]$alpha
  )

  b_high <- ggbrain_build(alpha_fixture() + geom_brain(
    "z", ggplot2::aes(alpha = value),
    alpha_scale = ggplot2::scale_alpha_continuous(transform = "reverse", limits = c(NA, 20), range = c(0.2, 1))
  ))
  expect_equal(b_high$scales$limits[b_high$scales$aesthetic == "alpha"], rep(list(c(-20, -1)), 2))
  fig_high <- render(b_high)
  expect_equal(
    ggbrain_layer_data(b_high, 1, 1)$.ggbrain_alpha,
    ggplot2::ggplot_build(fig_high[[1]])$data[[1]]$alpha
  )
})

test_that("collected guides deduplicate matching continuous and binned alpha legends across plots", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  count_guides <- function(fig) {
    gt <- ggbrain_patchwork_grob(fig)
    box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
    sum(box$layout$name == "guides")
  }

  sc_cont <- ggplot2::scale_alpha_continuous("Opacity", limits = c(1, 16), range = c(0.2, 1), breaks = c(1, 8, 16))
  sc_bin <- ggplot2::scale_alpha_binned("Binned", limits = c(1, 16), range = c(0.2, 1), breaks = c(4, 8, 12))
  sc_bin_diff <- ggplot2::scale_alpha_binned("Binned", limits = c(1, 16), range = c(0.6, 1), breaks = c(4, 8, 12))

  brain_base <- ggbrain(bg_color = "white") +
    images(list(z = RNifti::asNifti(array(1:16, c(4, 2, 2))))) + slices("k=1")
  chart_base <- ggplot2::ggplot(data.frame(x = 1:16), ggplot2::aes(x, x, alpha = x)) +
    ggplot2::geom_col(fill = "navy") + ggplot2::theme_minimal()

  expect_equal(
    count_guides(render(
      (brain_base + geom_brain("z", ggplot2::aes(alpha = value), fill = "navy", alpha_scale = sc_cont)) |
        (chart_base + sc_cont),
      guides = "collect"
    )),
    1L
  )
  expect_equal(
    count_guides(render(
      (brain_base + geom_brain("z", ggplot2::aes(alpha = value), fill = "navy", alpha_scale = sc_bin)) |
        (chart_base + sc_bin),
      guides = "collect"
    )),
    1L
  )
  expect_equal(
    count_guides(render(
      (brain_base + geom_brain("z", ggplot2::aes(alpha = value), fill = "navy", alpha_scale = sc_bin)) |
        (chart_base + sc_bin_diff),
      guides = "collect"
    )),
    2L
  )
})

test_that("discrete mapped alpha without alpha_scale gives an actionable error while untyped NA still works", {
  expect_error(
    ggbrain_build(alpha_fixture() + geom_brain("z", ggplot2::aes(alpha = ifelse(value > 8, "high", "low")))),
    "discrete alpha_scale"
  )
  b <- ggbrain_build(alpha_fixture() + geom_brain("z", ggplot2::aes(alpha = ifelse(value > 100, value / 16, NA))))
  expect_equal(ggbrain_layer_data(b, 1, 1)$.ggbrain_alpha, rep(0, 8))
})
