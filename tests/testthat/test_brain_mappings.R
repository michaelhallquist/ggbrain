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

test_that("all-NA untyped expressions work with continuous scales across slices", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  base <- ggbrain() + images(list(stat = img)) + slices(c("k=1", "k=2"))
  for (unify in c(TRUE, FALSE)) {
    fig <- render(base + geom_brain(
      "stat",
      ggplot2::aes(fill = ifelse(value > 100, value, NA)),
      fill_scale = ggplot2::scale_fill_viridis_c(),
      unify_scales = unify
    ))
    for (i in 1:2) {
      built <- ggplot2::ggplot_build(fig[[i]])
      expect_s3_class(built$plot$scales$get_scales("fill"), "ScaleContinuous")
    }
  }
})

test_that("logical contrasts stay discrete when mapped directly or referenced in fill", {
  stat <- RNifti::asNifti(array(c(1, 3, 1, 4, 2, 5, 1, 0), c(2, 2, 2)))
  base <- ggbrain() + images(list(stat = stat)) + define(mask := stat > 2) + slices(c("k=1", "k=2"))

  # Referenced in another layer's fill mapping
  ref_fig <- render(base + geom_brain("stat", ggplot2::aes(fill = mask)))
  ref_scale <- ggplot2::ggplot_build(ref_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(ref_scale, "ScaleDiscrete")
  expect_equal(ref_scale$get_limits(), c("FALSE", "TRUE"))

  # Explicit fill mapping on a logical mask preserves FALSE pixels
  mapped_fig <- render(base + geom_brain("mask", ggplot2::aes(fill = ifelse(value, "Hi", "Lo"))))
  mapped_scale <- ggplot2::ggplot_build(mapped_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(mapped_scale, "ScaleDiscrete")
  expect_equal(mapped_scale$get_limits(), c("Hi", "Lo"))

  direct_fig <- render(base + geom_brain("mask", ggplot2::aes(fill = value)))
  direct_scale <- ggplot2::ggplot_build(direct_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(direct_scale, "ScaleDiscrete")
  expect_equal(direct_scale$get_limits(), c("FALSE", "TRUE"))

  # Unmapped logical contrast still masks to TRUE pixels only
  unmapped_fig <- render(base + geom_brain("mask"))
  unmapped_scale <- ggplot2::ggplot_build(unmapped_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(unmapped_scale, "ScaleContinuous")
  expect_equal(unmapped_scale$get_limits(), c(1, 1))
})

test_that("explicit aes(fill = value) is respected on categorical contrasts", {
  z <- RNifti::asNifti(array(c(3, 3, 0, 0, 0, 0, 4, 4, 3, 3, 0, 0, 0, 0, 4, 4), c(4, 2, 2)))
  base <- ggbrain() + images(list(z = z)) +
    define(regions := cluster_voxels(z[z != 0], min_clust_size = 1)) +
    slices("k=1")

  default_fig <- render(base + geom_brain("regions"))
  default_scale <- ggplot2::ggplot_build(default_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(default_scale, "ScaleDiscrete")
  expect_identical(default_scale$name, "regions")

  explicit_fig <- render(base + geom_brain("regions", ggplot2::aes(fill = value)))
  explicit_scale <- ggplot2::ggplot_build(explicit_fig[[1]])$plot$scales$get_scales("fill")
  expect_s3_class(explicit_scale, "ScaleContinuous")
  expect_identical(explicit_scale$name, "value")
})

test_that("aes(fill = I(...)) draws literal identity colors across slices", {
  atlas <- array(c(0, 1, 2, 1, 0, 2, 3, 2), c(2, 2, 2))
  stats <- data.frame(value = 1:3, hex = c("#FF0000", "#00FF00", "#0000FF"))
  base <- ggbrain() + images(list(atlas = RNifti::asNifti(atlas)), labels = stats) +
    slices(c("k=1", "k=2"))

  fig <- render(base + geom_brain("atlas", ggplot2::aes(fill = I(hex))))
  p1 <- ggplot2::ggplot_build(fig[[1]])$data[[1]]
  p2 <- ggplot2::ggplot_build(fig[[2]])$data[[1]]
  expect_setequal(na.omit(p1$fill), c("#FF0000", "#00FF00"))
  expect_setequal(na.omit(p2$fill), c("#00FF00", "#0000FF"))
  expect_true(is.na(p1$fill[p1$x == 1 & p1$y == 1]))

  const_fig <- render(base + geom_brain("atlas", ggplot2::aes(fill = I("#123456"))))
  pc <- ggplot2::ggplot_build(const_fig[[1]])$data[[1]]
  expect_equal(unique(na.omit(pc$fill)), "#123456")
})

test_that("R6 active bindings allow setting fill on default layers and refresh default scales", {
  d <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d$value <- c(1, 2, 3, NA)

  default_layer <- ggbrain_layer_brain$new(definition = "atlas")
  expect_no_error(default_layer$fill <- "red")
  expect_identical(default_layer$fill, "red")

  explicit_layer <- ggbrain_layer_brain$new(definition = "atlas", mapping = ggplot2::aes(fill = value))
  expect_error(explicit_layer$fill <- "red", "fixed fill")

  layer <- ggbrain_layer_brain$new(definition = "atlas", data = d)
  pos_colors <- layer$fill_scale$palette(c(0, 1))
  layer$mapping <- ggplot2::aes(fill = -value)
  expect_false(identical(layer$fill_scale$palette(c(0, 1)), pos_colors))
  expect_false(layer$bisided)
  layer$mapping <- ggplot2::aes(fill = value - 2)
  expect_true(layer$bisided)
})

test_that("legend titles, swatches, validation, discrete limits and outline parity match ggplot2 UX", {
  expect_error(geom_brain(), "definition")
  expect_error(geom_brain(ggplot2::aes(fill = value)), "second argument")
  expect_error(geom_outline(ggplot2::aes(color = value)), "second argument")
  expect_error(geom_brain("atlas", fill = "red", fill_scale = ggplot2::scale_fill_viridis_c()), "fill_scale")

  t1 <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  atlas <- array(c(0, 1, 2, 1, 0, 2, 3, 2), c(2, 2, 2))
  other <- array(c(0, 10, 20, 10, 0, 20, 30, 20), c(2, 2, 2))
  stats <- data.frame(value = 1:3, region = c("A", "B", "C"), beta = c(-6, 4, 8), se = c(2, 2, 2), conf = c(0.2, 0.6, 1))
  base <- ggbrain() +
    images(list(underlay = t1, atlas = RNifti::asNifti(atlas), other = RNifti::asNifti(other)),
           labels = list(atlas = stats)) +
    slices(c("k=1", "k=2"))

  # Default fill legend uses expression rather than "layer" / "layer.1"
  f_expr <- render(base + geom_brain("underlay") + geom_brain("atlas", ggplot2::aes(fill = beta / se)))
  b_expr <- ggplot2::ggplot_build(f_expr[[1]])
  fill_scales <- Filter(function(s) grepl("^fill", s$aesthetics[1]), b_expr$plot$scales$scales)
  expect_true(any(vapply(fill_scales, function(s) identical(s$name, "beta/se"), logical(1))))

  # Unthresholded mapped alpha uses expression title and fixed fill swatch
  f_alpha <- render(base + geom_brain("atlas", ggplot2::aes(alpha = conf), fill = "navy"))
  alpha_scale <- ggplot2::ggplot_build(f_alpha[[1]])$plot$scales$get_scales("alpha")
  expect_identical(alpha_scale$name, "conf")
  expect_identical(alpha_scale$guide$params$override.aes$fill, "navy")

  # Discrete limits on geom_brain()
  f_lim <- render(base + geom_brain("atlas", ggplot2::aes(fill = region), limits = c("C", "A")))
  expect_equal(ggplot2::ggplot_build(f_lim[[1]])$plot$scales$get_scales("fill")$get_limits(), c("C", "A"))
  expect_error(
    render(base + geom_brain("atlas", ggplot2::aes(fill = region), limits = c(1, 3))),
    "Numeric limits"
  )
  expect_error(
    render(base + geom_brain("atlas", ggplot2::aes(fill = beta), limits = c("A", "B"))),
    "Character limits"
  )

  # Cross-image parity in geom_outline()
  f_out <- render(base + geom_outline("atlas", ggplot2::aes(group = value, color = other)))
  out_scale <- ggplot2::ggplot_build(f_out[[1]])$plot$scales$get_scales("fill")
  expect_equal(out_scale$get_limits(), c(10, 30))
  expect_identical(out_scale$name, "other")
})

test_that("an empty leading slice honors numeric limits and continuous outline mappings", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  base <- ggbrain() + images(list(stat = img)) + slices(c("k=1", "k=2"))
  for (unify in c(TRUE, FALSE)) {
    fill <- render(base + geom_brain("stat", ggplot2::aes(fill = ifelse(value > 4, value, NA)),
                                     limits = c(0, 8), unify_scales = unify))
    for (i in 1:2) {
      sc <- ggplot2::ggplot_build(fill[[i]])$plot$scales$get_scales("fill")
      expect_s3_class(sc, "ScaleContinuous")
      expect_equal(sc$get_limits(), c(0, 8))
    }
  }
  ordered_fill <- ggplot2::aes(fill = if (max(value) < 5) NA else factor(value, levels = 8:5))
  categories <- render(base + geom_brain("stat", ordered_fill))
  for (i in 1:2) {
    scale <- ggplot2::ggplot_build(categories[[i]])$plot$scales$get_scales("fill")
    expect_identical(scale$get_limits(), as.character(8:5))
  }
  mapping <- ggplot2::aes(group = value, color = ifelse(value > 4, value, NA))
  outline <- render(base + geom_outline("stat", mapping))
  expect_equal(ggplot2::ggplot_build(outline[[2]])$plot$scales$get_scales("fill")$get_limits(), c(5, 8))
  bounded <- render(base + geom_outline("stat", mapping, limits = c(0, 8)))
  expect_equal(ggplot2::ggplot_build(bounded[[2]])$plot$scales$get_scales("fill")$get_limits(), c(0, 8))
})

test_that("automatic titles follow the mapping and explicit scale titles take precedence", {
  outline <- ggbrain_layer_outline$new(definition = "atlas", mapping = ggplot2::aes(color = region),
                                       color_scale = ggplot2::scale_color_brewer())
  expect_identical(outline$color_scale$name, "region")
  d <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d$value <- 1:4
  for (title in list(ggplot2::waiver(), "Estimate", NULL)) {
    layer <- ggbrain_layer_brain$new(definition = "stat", data = d, mapping = ggplot2::aes(fill = value),
                                     fill_scale = ggplot2::scale_fill_gradient(name = title))
    layer$mapping <- ggplot2::aes(fill = abs(value))
    expected <- if (inherits(title, "waiver")) "abs(value)" else title
    expect_identical(ggplot2::ggplot_build(layer$plot())$plot$scales$get_scales("fill")$name, expected)
  }
  expect_error(geom_brain("   "), "definition")
  expect_error(geom_brain(ggplot2::aes(fill = value)), 'geom_brain("image", aes(...))', fixed = TRUE)
})

test_that("failed mapping and limit changes preserve a usable layer", {
  d <- expand.grid(dim1 = 1:2, dim2 = 1:2)
  d$value <- 1:4
  d$group <- rep(c("A", "B"), 2)
  layer <- ggbrain_layer_brain$new(definition = "stat", data = d, limits = c(0, 5))
  before <- ggplot2::ggplot_build(layer$plot())$data
  expect_error(layer$mapping <- ggplot2::aes(fill = group), "Numeric limits")
  expect_error(layer$set_limits(c("A", "B")), "Character limits")
  expect_error(layer$fill_scale <- ggplot2::scale_fill_hue(), "Numeric limits")
  expect_true(layer$default_fill)
  expect_identical(ggplot2::ggplot_build(layer$plot())$data, before)
  layer$mapping <- ggplot2::aes(fill = 2 * value)
  expect_equal(layer$fill_scale$get_limits(), c(0, 5))

  explicit <- ggbrain_layer_brain$new(definition = "stat", data = d, fill_scale = ggplot2::scale_fill_gradient())
  expect_error(explicit$mapping <- ggplot2::aes(fill = group), "fill_scale")
  expect_true(explicit$default_fill)
})

test_that("raster column names do not collide with aligned image names", {
  img <- RNifti::asNifti(array(1:8, c(2, 2, 2)))
  g <- ggbrain() + images(list(stat = img, value1 = img)) + slices("k=1") +
    geom_brain("stat", ggplot2::aes(fill = value + value1))
  built <- ggplot2::ggplot_build(render(g)[[1]])
  expect_equal(built$plot$scales$get_scales("fill")$get_limits(), c(2, 8))
})
