region_color_fixture <- function() {
  atlas <- array(0, c(12, 12, 3))
  atlas[2:4, 2:4, 1] <- 1
  atlas[7:9, 7:9, 1:2] <- 2
  atlas[2:4, 2:4, 2] <- 3
  atlas[11, 11, ] <- 4
  lookup <- data.frame(value = 1:4, region = c("A", "B", "C", "tiny"),
                       network = c("Front", "Motor", "Visual", "Hidden"))
  ggbrain(text_color = "white") +
    images(list(underlay = RNifti::asNifti(atlas * 0 + 1))) +
    images(list(atlas = RNifti::asNifti(atlas)), labels = lookup) +
    slices(c("k=1", "k=2", "k=3")) + geom_brain("underlay")
}

test_that("all region geoms map label expressions and preserve colors across slices", {
  base <- region_color_fixture()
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
  expect_null(shared_region_scale(list(list(layer), list(layer))))
})

test_that("ordered color mappings preserve the atlas order and ggplot2 palette", {
  d <- data.frame(dim1 = 1:3, dim2 = 1:3, n = 5L, label = c("B", "C", "A"))
  d$group <- ordered(d$label, levels = c("A", "B", "C", "unused"))
  layer <- function(rows, mapping = ggplot2::aes(color = group)) {
    ggbrain_label$new(d[rows, ], mapping = mapping)
  }
  a <- layer(1:2)
  b <- layer(2:3)
  scale <- shared_region_scale(list(list(a), list(b)))
  expect_identical(scale$get_limits(), c("A", "B", "C"))
  full <- ggplot2::ggplot_build(ggplot2::ggplot() + layer(1:3))
  first <- ggplot2::ggplot_build(ggplot2::ggplot() + scale + a)
  expect_identical(first$data[[1]]$colour, full$data[[1]]$colour[1:2])

  local_order <- ggplot2::aes(color = ordered(label))
  slices <- list(list(layer(1:2, local_order)), list(layer(2:3, local_order)))
  expect_setequal(shared_region_scale(slices)$get_limits(), c("A", "B", "C"))
})

test_that("a slice with all missing colors can share a numeric scale", {
  d <- data.frame(dim1 = 1:2, dim2 = 1:2, n = 5L, label = c("A", "B"))
  a <- ggbrain_label$new(d, mapping = ggplot2::aes(color = NA))
  b <- ggbrain_label$new(d, mapping = ggplot2::aes(color = dim1))
  scale <- shared_region_scale(list(list(a), list(b)))
  first <- ggplot2::ggplot_build(ggplot2::ggplot() + scale + a)
  expect_equal(first$plot$scales$get_scales("colour")$get_limits(), c(1, 2))
  a$mapping <- ggplot2::aes(color = label)
  expect_error(shared_region_scale(list(list(a), list(b))), "discrete or all use continuous")
})

test_that("all four geoms train custom palettes across slices and control their legends", {
  base <- region_color_fixture()
  palette <- c(Front = "#A50000", Motor = "#00A500", Visual = "#0000A5", Hidden = "#000000")
  scale <- ggplot2::scale_color_manual("Networks", values = palette, breaks = c("Visual", "Motor"))
  mapping <- ggplot2::aes(label = region, color = network)
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    draw <- function(show) {
      render(base + geom("atlas", mapping, min_px = 2, color_scale = scale, show_legend = show))
    }
    fig <- draw(TRUE)
    panels <- lapply(1:2, function(i) ggplot2::ggplot_build(fig[[i]]))
    for (panel in panels) {
      sc <- panel$plot$scales$get_scales("colour")
      expect_equal(sc$get_limits(), c("Front", "Motor", "Visual"))
      expect_equal(as.character(sc$get_breaks()), c("Visual", "Motor"))
      expect_identical(sc$name, "Networks")
    }
    expect_identical(tail(panels[[1]]$data, 1)[[1]]$colour, unname(palette[1:2]))
    expect_identical(tail(panels[[2]]$data, 1)[[1]]$colour, unname(palette[2:3]))
    expect_length(tail(ggplot2::ggplot_build(fig[[3]])$data, 1)[[1]]$label, 0)
    montage <- patchwork::patchworkGrob(fig)
    legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
    expect_equal(sum(legend$layout$name == "guides"), 1)

    hidden <- draw(FALSE)
    expect_false("guide-box" %in% patchwork::patchworkGrob(hidden)$layout$name)
    expect_equal(ggplot2::ggplot_build(hidden[[2]])$data, panels[[2]]$data)
  }
  expect_null(scale$range$range)
  expect_true(is.function(scale$limits))
})

test_that("transformed scales train on visible labels and can be reused", {
  base <- region_color_fixture()
  scale <- ggplot2::scale_color_gradient(name = NULL, transform = "log10", limits = c(0.1, NA))
  fig <- render(base + geom_region_text("atlas", ggplot2::aes(label = region, color = 10^value),
                                        color_scale = scale, min_px = 2))
  panels <- lapply(1:2, function(i) ggplot2::ggplot_build(fig[[i]]))
  for (panel in panels) {
    sc <- panel$plot$scales$get_scales("colour")
    expect_equal(sc$get_limits(), c(-1, 3))
    expect_null(sc$name)
  }
  expect_identical(tail(panels[[1]]$data, 1)[[1]]$colour[2], tail(panels[[2]]$data, 1)[[1]]$colour[1])

  filtered <- render(base + geom_region_label(
    "atlas", ggplot2::aes(label = ifelse(value > 2, "", region), color = 10^value), color_scale = scale
  ))
  expect_equal(filtered[[1]]$scales$get_scales("colour")$get_limits(), c(-1, 2))
  expect_equal(scale$limits, c(-1, NA_real_))
  expect_null(scale$range$range)

  signed <- ggplot2::scale_color_gradient2(limits = function(x) c(-1, 1) * max(abs(x)))
  fig <- render(base + geom_region_label("atlas", ggplot2::aes(label = region, color = value - 1),
                                         color_scale = signed, min_px = 2))
  expect_equal(fig[[1]]$scales$get_scales("colour")$get_limits(), c(-2, 2))
  expect_true(is.function(signed$limits))
})

test_that("hiding a text guide leaves other layers and their colors alone", {
  base <- region_color_fixture()
  text <- function(show) geom_region_text(
    "atlas", ggplot2::aes(label = region, color = network), min_px = 2,
    color_scale = ggplot2::scale_color_brewer("Network", palette = "Dark2"), show_legend = show
  )
  numbers <- function(show) geom_region_label(
    "atlas", ggplot2::aes(label = value, color = value), min_px = 2, show_legend = show
  )
  for (plot in list(base + text(FALSE) + numbers(TRUE), base + numbers(TRUE) + text(FALSE),
                    base + text(TRUE) + numbers(FALSE), base + numbers(FALSE) + text(TRUE))) {
    fig <- render(plot)
    panel <- ggplot2::ggplot_build(fig[[1]])
    scales <- Filter(function(s) startsWith(s$aesthetics[1], "colour"), panel$plot$scales$scales)
    expect_length(scales, 2)
    expect_equal(Filter(function(s) s$is_discrete(), scales)[[1]]$get_limits(), c("Front", "Motor", "Visual"))
    expect_equal(Filter(function(s) !s$is_discrete(), scales)[[1]]$get_limits(), c(1, 3))
    montage <- patchwork::patchworkGrob(fig)
    legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
    expect_equal(sum(legend$layout$name == "guides"), 1)
  }
})

test_that("region scale validation is specific to mapped text colors", {
  map <- ggplot2::aes(color = network)
  palette <- ggplot2::scale_color_brewer()
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    expect_error(geom("atlas", color = "navy", color_scale = palette), "requires a mapping")
    expect_error(geom("atlas", map, color_scale = ggplot2::scale_fill_manual(values = "blue")), "scale_color_")
    expect_error(geom("atlas", map, color_scale = scale_color_bisided()), "gradient2")
    expect_error(geom("atlas", map, show_legend = NA), "show_legend")
    expect_error(geom("atlas", map, show_legend = TRUE, show.legend = FALSE), "show_legend")
  }
  base <- region_color_fixture()
  expect_error(render(base + geom_region_text("atlas", ggplot2::aes(label = region, color = value),
                                              color_scale = palette)), "both be discrete")
  expect_error(render(base + geom_region_text("atlas", ggplot2::aes(label = region, color = I("red")),
                                              color_scale = palette)), "literal colors")
})

test_that("a single slice can reuse an outline palette without a second guide", {
  atlas <- RNifti::asNifti(array(rep(c(1, 1, 2, 2), 8), c(4, 4, 2)))
  lut <- data.frame(value = 1:2, label = c("A", "B"), color = c("#803399", "#33AA33"))
  palette <- scale_color_lut(lut, name = "Areas")
  plot <- ggbrain() + images(list(atlas = atlas), labels = lut) + slices("k=1") +
    geom_outline("atlas", ggplot2::aes(color = label), color_scale = palette) +
    geom_region_label("atlas", ggplot2::aes(color = label), color_scale = palette, show_legend = FALSE)
  fig <- render(plot)
  panel <- ggplot2::ggplot_build(fig[[1]])
  expect_setequal(tail(panel$data, 1)[[1]]$colour, lut$color)
  expect_setequal(unique(panel$data[[1]]$fill), lut$color)
  montage <- patchwork::patchworkGrob(fig)
  legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
  expect_equal(sum(legend$layout$name == "guides"), 1)
  expect_identical(palette$aesthetics, "colour")
  expect_null(palette$range$range)
})

test_that("colour_scale parity, multi-aesthetic scales, aes-first errors and deep_clone work", {
  map <- ggplot2::aes(label = region, colour = network)
  palette <- ggplot2::scale_colour_brewer(palette = "Dark2")
  for (geom in list(geom_region_text, geom_region_label, geom_region_text_repel, geom_region_label_repel)) {
    expect_no_error(geom("atlas", map, colour_scale = palette))
    expect_error(geom("atlas", map, color_scale = palette, colour_scale = palette), "not both")
    expect_error(geom(ggplot2::aes(label = region)), "second argument")
  }

  base <- region_color_fixture()
  fig_uk <- render(base + geom_region_text("atlas", map, min_px = 2, colour_scale = palette))
  b_uk <- ggplot2::ggplot_build(fig_uk[[1]])
  expect_equal(b_uk$plot$scales$get_scales("colour")$get_limits(), c("Front", "Motor", "Visual"))

  # Multi-aesthetic scale is pinned to colour so it does not alter raster fill scales
  both <- ggplot2::scale_color_manual(
    values = c(Front = "#A50000", Motor = "#00A500", Visual = "#0000A5"),
    aesthetics = c("colour", "fill")
  )
  fig_multi <- render(base + geom_region_text("atlas", map, min_px = 2, color_scale = both))
  sc_multi <- ggplot2::ggplot_build(fig_multi[[1]])$plot$scales$get_scales("colour")
  expect_identical(sc_multi$aesthetics, "colour")
  expect_identical(tail(ggplot2::ggplot_build(fig_multi[[1]])$data, 1)[[1]]$colour, c("#A50000", "#00A500"))

  # Deep cloning ggbrain_label clones its color_scale ggproto object
  l1 <- ggbrain_label$new(image = "atlas", mapping = map, color_scale = palette)
  l2 <- l1$clone(deep = TRUE)
  l2$color_scale$name <- "Changed"
  expect_true(inherits(l1$color_scale$name, "waiver"))
})

test_that("literal I() colors, reverse transforms and interleaved default scales behave cleanly", {
  atlas <- array(0, c(12, 12, 2))
  atlas[2:4, 2:4, 1] <- 1
  atlas[7:9, 7:9, 1:2] <- 2
  atlas[2:4, 7:9, 2] <- 3
  lookup <- data.frame(
    value = 1:3, region = c("A", "B", "C"),
    network = c("Front", "Motor", "Visual"),
    hex = c("#FF0000", "#00FF00", "#0000FF"),
    mean_z = c(-2.5, 1.5, 4.0),
    stringsAsFactors = FALSE
  )
  base <- ggbrain(text_color = "white") +
    images(list(underlay = RNifti::asNifti(atlas * 0 + 1))) +
    images(list(atlas = RNifti::asNifti(atlas)), labels = lookup) +
    slices(c("k=1", "k=2")) + geom_brain("underlay")

  # Literal I(hex) after a mapped scale must not overwrite its legend title
  fig_lit <- render(
    base +
      geom_region_label("atlas", ggplot2::aes(label = value, color = mean_z),
                        color_scale = ggplot2::scale_color_gradient2()) +
      geom_region_text("atlas", ggplot2::aes(label = region, color = I(hex)))
  )
  b_lit <- ggplot2::ggplot_build(fig_lit[[1]])
  expect_identical(b_lit$plot$labels$colour, "mean_z")
  expect_identical(as.character(b_lit$data[[3]]$colour), c("#FF0000", "#00FF00"))

  # Decreasing transforms with partial or functional limits resolve in data space
  fig_rev_part <- render(
    base + geom_region_text(
      "atlas", ggplot2::aes(label = region, color = mean_z),
      color_scale = ggplot2::scale_color_gradient(transform = "reverse", limits = c(NA, 4))
    )
  )
  b_rev_part <- ggplot2::ggplot_build(fig_rev_part[[1]])
  expect_equal(b_rev_part$plot$scales$get_scales("colour")$get_limits(), c(-4, 2.5))
  expect_false(any(b_rev_part$data[[2]]$colour == "grey50"))

  fig_rev_fn <- render(
    base + geom_region_text(
      "atlas", ggplot2::aes(label = region, color = mean_z),
      color_scale = ggplot2::scale_color_gradient(transform = "reverse", limits = function(x) c(-5, max(x)))
    )
  )
  expect_equal(ggplot2::ggplot_build(fig_rev_fn[[1]])$plot$scales$get_scales("colour")$get_limits(), c(-4, 5))

  # Interleaved default + custom + default does not duplicate the default legend
  fig_inter <- render(
    base +
      geom_region_text("atlas", ggplot2::aes(label = region, color = network)) +
      geom_region_label("atlas", ggplot2::aes(label = value, color = mean_z),
                        color_scale = ggplot2::scale_color_gradient2("Mean z")) +
      geom_region_text("atlas", ggplot2::aes(label = region, color = region))
  )
  montage <- patchwork::patchworkGrob(fig_inter)
  legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
  expect_equal(sum(legend$layout$name == "guides"), 2L)

  # When the first default layer hides its legend, a later default layer still displays it
  fig_hidden_first <- render(
    base +
      geom_region_text("atlas", ggplot2::aes(label = region, color = network), show_legend = FALSE) +
      geom_region_label("atlas", ggplot2::aes(label = value, color = mean_z),
                        color_scale = ggplot2::scale_color_gradient2("Mean z")) +
      geom_region_text("atlas", ggplot2::aes(label = region, color = region), show_legend = TRUE)
  )
  montage2 <- patchwork::patchworkGrob(fig_hidden_first)
  legend2 <- montage2$grobs[[which(montage2$layout$name == "guide-box")]]
  expect_equal(sum(legend2$layout$name == "guides"), 2L)
})

test_that("boxed labels map fill and text color independently across slices", {
  base <- region_color_fixture()
  for (geom in list(geom_region_label, geom_region_label_repel)) {
    p <- base + geom("atlas", ggplot2::aes(label = region, fill = network, color = value), min_px = 2)
    built <- ggbrain_build(p)
    df <- ggbrain_layer_data(built, layer = 2, slice = 1)
    expect_identical(df$.ggbrain_fill, c("Front", "Motor"))
    expect_equal(df$.ggbrain_color, c(1, 2))
    domains <- built$scales[built$scales$layer == built$layers$name[2] & built$scales$aesthetic == "fill", ]
    expect_identical(domains$limits[[1]], c("Front", "Motor", "Visual"))
    expect_identical(domains$limits[[2]], domains$limits[[1]])

    fig <- render(built)
    panels <- lapply(1:2, function(i) ggplot2::ggplot_build(fig[[i]]))
    first <- panels[[1]]$data[[2]]
    second <- panels[[2]]$data[[2]]
    expect_equal(first$fill[2], second$fill[1])
    expect_equal(first$colour[2], second$colour[1])
    expect_length(unique(first$fill), 2L)
    expect_identical(fig[[1]]$labels$fill, "network")
    expect_length(fig[[3]]$layers, 1L)
    montage <- patchwork::patchworkGrob(fig)
    legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
    expect_equal(sum(legend$layout$name == "guides"), 2L)
  }
})

test_that("custom box palettes respect filtering, slice targets, transforms and reuse", {
  base <- region_color_fixture()
  palette <- ggplot2::scale_fill_gradient(transform = "log10", limits = c(0.1, NA))
  for (geom in list(geom_region_label, geom_region_label_repel)) {
    layer <- function(index) geom(
      "atlas", ggplot2::aes(label = ifelse(value == 4, "", region), fill = 10^value),
      color = "black", fill_scale = palette, slice_index = index, show_legend = FALSE
    )
    fig <- render(base + layer(1:2))
    expect_equal(fig[[1]]$scales$get_scales("fill")$get_limits(), c(-1, 3))
    expect_equal(fig[[2]]$scales$get_scales("fill")$get_limits(), c(-1, 3))
    expect_identical(unique(ggplot2::ggplot_build(fig[[1]])$data[[2]]$colour), "black")
    expect_false("guide-box" %in% patchwork::patchworkGrob(fig)$layout$name)
    targeted <- ggbrain_build(base + layer(1))
    expect_equal(nrow(ggbrain_layer_data(targeted, layer = 2, slice = 2)), 0L)
    expect_equal(targeted$scales$limits[[2]], c(-1, 2))
    expect_equal(palette$limits, c(-1, NA_real_))
    expect_null(palette$range$range)
  }
})

test_that("default and custom box scales remain separate across raster layers", {
  base <- region_color_fixture()
  boxes <- function(show) geom_region_label(
    "atlas", ggplot2::aes(label = region, fill = network), min_px = 2, show_legend = show
  )
  middle <- geom_region_label_repel(
    "atlas", ggplot2::aes(label = region, fill = value), min_px = 2,
    fill_scale = ggplot2::scale_fill_gradient("Number")
  )
  for (show in c(TRUE, FALSE)) {
    fig <- render(base + boxes(show) + geom_brain("underlay") + middle + boxes(TRUE))
    marks <- ggplot2::ggplot_build(fig[[1]])$data
    fill <- function(d) d[[grep("^fill", names(d), value = TRUE)]]
    expect_identical(fill(marks[[1]]), fill(marks[[3]]))
    expect_identical(fill(marks[[2]]), fill(marks[[5]]))
    expect_false(identical(fill(marks[[2]]), fill(marks[[4]])))
    montage <- patchwork::patchworkGrob(fig)
    legend <- montage$grobs[[which(montage$layout$name == "guide-box")]]
    expect_equal(sum(legend$layout$name == "guides"), 2L)
  }
})

test_that("literal label backgrounds bypass the image palette and legends", {
  for (geom in list(geom_region_label, geom_region_label_repel)) {
    built <- ggbrain_build(region_color_fixture() + geom(
      "atlas", ggplot2::aes(label = region, fill = I(ifelse(value > 1, "red", "blue"))), min_px = 2
    ))
    expect_equal(built$scales$type[2], "identity")
    fig <- render(built)
    expect_equal(as.character(ggplot2::ggplot_build(fig[[1]])$data[[2]]$fill), c("blue", "red"))
    expect_false("guide-box" %in% patchwork::patchworkGrob(fig)$layout$name)
  }
})

test_that("only boxed region labels accept fill mappings and matching fill scales", {
  mapping <- ggplot2::aes(label = region, fill = network)
  scale <- ggplot2::scale_fill_discrete()
  for (geom in list(geom_region_text, geom_region_text_repel)) {
    expect_error(geom("atlas", mapping), "Unsupported region label mapping: fill")
    expect_error(geom("atlas", fill_scale = scale), "boxed region labels")
  }
  for (geom in list(geom_region_label, geom_region_label_repel)) {
    expect_error(geom("atlas", mapping, fill = "red"), "fixed fill")
    expect_error(geom("atlas", fill_scale = scale), "fill_scale requires")
    expect_error(geom("atlas", mapping, fill_scale = ggplot2::scale_color_discrete()), "scale_fill_")
  }
  base <- region_color_fixture()
  expect_error(ggbrain_build(base + geom_region_label(
    "atlas", mapping, fill_scale = ggplot2::scale_fill_gradient()
  )), "both be discrete")
  expect_error(ggbrain_build(base + geom_region_label(
    "atlas", ggplot2::aes(label = region, fill = I("red")), fill_scale = scale
  )), "literal fills")
  expect_error(ggbrain_build(base + geom_region_label("atlas", ggplot2::aes(fill = 1:5, label = region))),
               "fill mapping")
  expect_error(ggbrain_build(base + geom_region_label("atlas", mapping) +
    geom_region_label_repel("atlas", ggplot2::aes(label = region, fill = value))), "sharing a fill scale")
})
