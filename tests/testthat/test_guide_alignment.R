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

guide_titles <- function(x) {
  vapply(drawn_guides(x), function(g) {
    idx <- which(g$layout$name == "title")
    labs <- if (length(idx)) unlist(lapply(g$grobs[idx], extract_grob_labels), use.names = FALSE) else character(0)
    paste(labs, collapse = " ")
  }, character(1))
}

test_that("multi-layer legends default to layer order regardless of titles and respect explicit order", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  underlay <- array(10, c(5, 5, 2))
  stat <- array(0, c(5, 5, 2))
  stat[2:4, 2:4, 1:2] <- c(1, 2)
  mask <- array(0, c(5, 5, 2))
  mask[2:3, 2:3, 1:2] <- 1
  labels_df <- data.frame(value = c(1, 2), region = c("Alpha", "Beta"))

  base <- ggbrain() +
    images(list(
      underlay = RNifti::asNifti(underlay),
      stat = RNifti::asNifti(stat),
      mask = RNifti::asNifti(mask)
    ), labels = list(stat = labels_df)) +
    slices("k=1") +
    geom_brain("underlay")

  fill_sc <- ggplot2::scale_fill_manual("First", values = c("1" = "#DFA126", "2" = "#007B91"))
  out_sc <- ggplot2::scale_color_manual("Second", values = c("Outline" = "#1C302A"))
  lab_sc <- ggplot2::scale_color_manual("Third", values = c("Alpha" = "#B91C1C", "Beta" = "#1D4ED8"))

  p <- base +
    geom_brain("stat", ggplot2::aes(fill = factor(value)), fill_scale = fill_sc) +
    geom_outline("mask", ggplot2::aes(color = "Outline"), color_scale = out_sc, size = 1) +
    geom_region_label("stat", ggplot2::aes(label = region, color = region), color_scale = lab_sc)

  expect_identical(guide_titles(render(p)), c("First", "Second", "Third"))
  # Original scale objects passed by caller are not mutated.
  expect_identical(fill_sc$guide, "legend")
  expect_identical(out_sc$guide, "legend")
  expect_identical(lab_sc$guide, "legend")

  # Renaming titles never flips layer order.
  p_renamed <- base +
    geom_brain("stat", ggplot2::aes(fill = factor(value)),
               fill_scale = ggplot2::scale_fill_manual("Zebra", values = c("1" = "#DFA126", "2" = "#007B91"))) +
    geom_outline("mask", ggplot2::aes(color = "Outline"),
                 color_scale = ggplot2::scale_color_manual("Aardvark", values = c("Outline" = "#1C302A")), size = 1)
  expect_identical(guide_titles(render(p_renamed)), c("Zebra", "Aardvark"))

  # Explicit user order = 1 on a later layer moves it ahead of default-ordered layers.
  p_explicit <- base +
    geom_brain("stat", ggplot2::aes(fill = factor(value)), fill_scale = fill_sc) +
    geom_outline("mask", ggplot2::aes(color = "Outline"),
                 color_scale = ggplot2::scale_color_manual(
                   "Second", values = c("Outline" = "#1C302A"),
                   guide = ggplot2::guide_legend(order = 1)
                 ), size = 1)
  expect_identical(guide_titles(render(p_explicit)), c("Second", "First"))

  # Even explicit order = 98 still precedes default-ordered layers without collision.
  p_high <- base +
    geom_brain("stat", ggplot2::aes(fill = factor(value)), fill_scale = fill_sc) +
    geom_outline("mask", ggplot2::aes(color = "Outline"),
                 color_scale = ggplot2::scale_color_manual(
                   "Second", values = c("Outline" = "#1C302A"),
                   guide = ggplot2::guide_legend(order = 98)
                 ), size = 1)
  expect_identical(guide_titles(render(p_high)), c("Second", "First"))
})

test_that("bisided scales preserve custom guide_colorbar options, standard_colourbar fast path, and layer order", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  underlay <- array(10, c(5, 5, 2))
  signed <- array(0, c(5, 5, 2))
  signed[2, 2, 1:2] <- -3
  signed[4, 4, 1:2] <- 4
  mask <- array(0, c(5, 5, 2))
  mask[2:3, 2:3, 1:2] <- 1

  bisided_sc <- scale_fill_bisided(
    name = "Signed z",
    pos_scale = ggplot2::scale_fill_gradient(
      low = "#FDE68A", high = "#B91C1C",
      guide = ggplot2::guide_colourbar(reverse = TRUE)
    ),
    neg_scale = ggplot2::scale_fill_gradient(
      low = "#1D4ED8", high = "#BFDBFE",
      guide = ggplot2::guide_colourbar(reverse = TRUE)
    )
  )

  p <- ggbrain(images = list(
    underlay = RNifti::asNifti(underlay),
    signed = RNifti::asNifti(signed),
    mask = RNifti::asNifti(mask)
  )) +
    slices(c("k=1", "k=2")) +
    geom_brain("underlay") +
    geom_brain("signed", fill_scale = bisided_sc) +
    geom_outline("mask", ggplot2::aes(color = "ROI"),
                 color_scale = ggplot2::scale_color_manual("Mask", values = c("ROI" = "#1C302A")), size = 1)

  r <- render(p)
  # Positive bar ("Signed z") sits above negative bar (""), followed by outline ("Mask").
  expect_identical(guide_titles(r), c("Signed z", "", "Mask"))

  # User guide_colourbar(reverse = TRUE) was preserved on both bisided halves, and
  # standard_colourbar() remains TRUE so collect_panel_guides() stays eligible.
  scales <- r[[1]]$scales$scales
  bisided_guides <- lapply(scales[c(2L, 3L)], function(s) s$guide)
  expect_true(all(vapply(bisided_guides, function(g) isTRUE(g$params$reverse), logical(1))))
  expect_true(all(vapply(bisided_guides, standard_colourbar, logical(1))))
})

test_that("alpha opacity keys stay paired with their layer and slice orders remain consistent across empty layers", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  underlay <- array(10, c(5, 5, 2))
  first <- array(0, c(5, 5, 2))
  first[2:3, 2:3, 2] <- 2 # empty on slice 1, non-empty on slice 2
  second <- array(0, c(5, 5, 2))
  second[3:4, 3:4, 1:2] <- c(1, 4)

  p <- ggbrain(images = list(
    underlay = RNifti::asNifti(underlay),
    first = RNifti::asNifti(first),
    second = RNifti::asNifti(second)
  )) +
    slices(c("k=1", "k=2")) +
    geom_brain("underlay") +
    geom_brain("first", fill_scale = ggplot2::scale_fill_gradient("First")) +
    geom_brain("second", fill_scale = ggplot2::scale_fill_gradient("Second"), alpha_cutoff = 4)

  r <- render(p)
  # First layer legend -> Second layer fill -> Second layer opacity key.
  expect_identical(guide_titles(r), c("First", "Second", "|second| (power 2)"))

  # Even though 'first' is empty on slice 1, 'second' gets the exact same order on both slices.
  second_order <- function(panel) {
    s <- Filter(function(sc) identical(sc$name, "Second"), panel$scales$scales)
    s[[1]]$guide$params$order
  }
  expect_identical(second_order(r[[1]]), second_order(r[[2]]))
})

test_that("high explicit guide orders preserve the relative order of all default guides", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  img <- RNifti::asNifti(array(rep(c(-3, 2, 4), 6), c(3, 3, 2)))
  last <- ggplot2::scale_color_manual("Explicit", values = "red", guide = ggplot2::guide_legend(order = 98))
  p <- ggbrain(images = list(stat = img)) + slices(c("k=1", "k=2")) +
    geom_brain("stat", fill_scale = scale_fill_bisided("A")) +
    geom_outline("stat", ggplot2::aes(color = "Boundary"), name = "border",
                 color_scale = ggplot2::scale_color_manual("Second", values = "blue")) +
    geom_outline("stat", ggplot2::aes(color = "ROI"), name = "roi", color_scale = last)
  r <- render(p)
  expect_identical(guide_titles(r), c("Explicit", "A", "", "Second"))
  expect_equal(last$guide$params$order, 98)
  expect_equal(r[[1]]$scales$get_scales("fill")$guide$params$order, 98)
})

test_that("collected outline guides follow layer and sign order regardless of the first visible slice", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  mask <- array(0, c(5, 5, 2))
  mask[2:4, 2:4, 2] <- 1
  stat <- mask
  stat[2:4, 2:4, 1] <- -1
  base <- ggbrain(images = list(mask = RNifti::asNifti(mask), stat = RNifti::asNifti(stat)))
  outline <- function(image, title, order = 0) {
    geom_outline(image, ggplot2::aes(color = "ROI"),
                 color_scale = ggplot2::scale_color_manual(title, values = "red",
                                                            guide = ggplot2::guide_legend(order = order)))
  }
  p <- base + slices(c("k=1", "k=2")) + outline("mask", "First") + outline("stat", "Second")
  expect_identical(guide_titles(render(p)), c("First", "Second"))
  expect_identical(guide_titles(render(p + theme_figure(legend.position = "bottom"))), c("First", "Second"))
  expect_identical(guide_titles(render(p | p, guides = "collect")), c("First", "Second"))
  explicit <- base + slices(c("k=1", "k=2")) + outline("stat", "Second") + outline("mask", "First", 1)
  expect_identical(guide_titles(render(explicit)), c("First", "Second"))

  for (coords in list(c("k=1", "k=2"), c("k=2", "k=1"))) {
    signed <- base + slices(coords) +
      geom_outline("stat", ggplot2::aes(group = value, color = value), color_scale = scale_color_bisided("Z"))
    expect_identical(guide_titles(render(signed)), c("Z", ""))
  }
})

test_that("region guides follow interleaved layers and respect explicit overrides", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  atlas <- RNifti::asNifti(array(1:2, c(4, 4, 2)))
  base <- ggbrain() +
    images(list(atlas = atlas), labels = data.frame(value = 1:2, region = c("A", "B"))) +
    slices(c("k=1", "k=2"))
  colors <- c("navy", "green")
  label <- geom_region_text("atlas", ggplot2::aes(label = region, color = region),
                            color_scale = ggplot2::scale_color_manual("Text", values = colors))
  border <- geom_outline("atlas", ggplot2::aes(color = region),
                         color_scale = ggplot2::scale_color_manual("Edges", values = colors))
  fill <- function(order = 0L) {
    geom_brain("atlas", ggplot2::aes(fill = region),
               fill_scale = ggplot2::scale_fill_manual("Regions", values = colors,
                                                        guide = ggplot2::guide_legend(order = order)))
  }
  p <- base + border + annotate_slice(1, x = 1, y = 1, label = "A") + label + fill()
  expect_identical(guide_titles(render(p)), c("Edges", "Text", "Regions"))
  expect_identical(guide_titles(render(ggbrain_build(p))), c("Edges", "Text", "Regions"))
  expect_identical(guide_titles(render(base + label + border + fill(1L))), c("Regions", "Text", "Edges"))
  shared <- geom_region_text("atlas", ggplot2::aes(label = region, color = region))
  expect_identical(guide_titles(render(base + shared + fill() + shared + border)),
                   c("region", "Regions", "Edges"))
})

test_that("interleaved vector contours keep independent colors and shared text guides", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  atlas <- RNifti::asNifti(array(rep(1:2, each = 8), c(4, 4, 2)))
  base <- ggbrain() +
    images(list(atlas = atlas), labels = data.frame(value = 1:2, region = c("A", "B")))
  text <- geom_region_text("atlas", ggplot2::aes(label = region, color = region))
  contour <- geom_outline("atlas", ggplot2::aes(color = "ROI"), method = "contour",
                          color_scale = ggplot2::scale_color_manual("Border", values = "navy"))
  for (coords in list("k=1", c("k=1", "k=2"))) {
    p <- base + slices(coords) + text + contour + text
    built <- ggbrain_build(p)
    expect_identical(built$layers$geom, c("region_text", "outline", "region_text"))
    for (fig in list(render(p), render(built))) {
      expect_identical(guide_titles(fig), c("region", "Border"))
      marks <- ggplot2::ggplot_build(fig[[1]])$data
      expect_length(marks, 3L)
      colors <- lapply(marks, function(d) unique(d[[grep("^colour", names(d), value = TRUE)[1L]]]))
      expect_identical(colors[[1]], colors[[3]])
      expect_identical(colors[[2]], "navy")
      expect_false(identical(colors[[1]], "navy"))
    }
  }
})

test_that("hidden or literal earlier region labels do not distort default legend order", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  stat <- RNifti::asNifti(array(1:32, c(4, 4, 2)))
  atlas <- RNifti::asNifti(array(1:2, c(4, 4, 2)))
  sparse_arr <- array(0, c(4, 4, 2))
  sparse_arr[1:2, 1:2, 2] <- 1
  sparse_arr[3:4, 3:4, 2] <- 2
  sparse <- RNifti::asNifti(sparse_arr)
  labs_df <- data.frame(value = 1:2, region = c("A", "B"), score = c(1.5, 4.5), lit = I(c("yellow", "cyan")))
  base1 <- ggbrain() +
    images(list(stat = stat, atlas = atlas), labels = list(atlas = labs_df)) +
    slices("k=1")
  border <- geom_outline("atlas", ggplot2::aes(color = region),
                         color_scale = ggplot2::scale_color_manual("Edges", values = c("navy", "green")))

  # Single-slice hidden default label before a shown default label (discrete & continuous).
  p_disc <- base1 +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region), show_legend = FALSE) +
    geom_brain("stat", name = "Stat") +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region), show_legend = TRUE) +
    border
  expect_identical(guide_titles(render(p_disc)), c("Stat", "region", "Edges"))

  p_dot <- base1 +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region), show.legend = FALSE) +
    geom_brain("stat", name = "Stat") +
    geom_region_text("atlas", ggplot2::aes(label = region, color = region), show.legend = TRUE) +
    border
  expect_identical(guide_titles(render(p_dot)), c("Stat", "region", "Edges"))

  p_cont <- base1 +
    geom_region_text("atlas", ggplot2::aes(label = region, color = score), show_legend = FALSE) +
    geom_brain("stat", name = "Stat") +
    geom_region_text("atlas", ggplot2::aes(label = region, color = score), show_legend = TRUE) +
    border
  expect_identical(guide_titles(render(p_cont)), c("Stat", "score", "Edges"))

  # Literal AsIs colors (inline I() or pre-wrapped column, including an empty first slice) do not claim a legend slot.
  for (coords in list("k=1", c("k=1", "k=2"))) {
    p_lit <- ggbrain() +
      images(list(stat = stat, atlas = atlas), labels = list(atlas = labs_df)) +
      slices(coords) +
      geom_region_text("atlas", ggplot2::aes(label = region, color = I("yellow"))) +
      geom_brain("stat", name = "Stat") +
      geom_region_text("atlas", ggplot2::aes(label = region, color = region))
    expect_identical(guide_titles(render(p_lit)), c("Stat", "region"))
  }

  p_sparse <- ggbrain() +
    images(list(stat = stat, sparse = sparse), labels = list(sparse = labs_df)) +
    slices(c("k=1", "k=2")) +
    geom_region_text("sparse", ggplot2::aes(label = region, color = lit)) +
    geom_brain("stat", name = "Stat") +
    geom_region_text("sparse", ggplot2::aes(label = region, color = region))
  expect_identical(guide_titles(render(p_sparse)), c("Stat", "region"))
})

test_that("targeted geoms keep collected guide order when the first panel skips a layer", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  img <- RNifti::asNifti(array(1:24, c(3, 4, 2)))
  p <- ggbrain(images = list(stat = img)) + slices(c("k=1", "k=2")) +
    geom_brain("stat", fill_scale = ggplot2::scale_fill_gradient("First"), slice_index = 2) +
    geom_brain("stat", fill_scale = ggplot2::scale_fill_gradient("Second")) +
    geom_outline("stat", ggplot2::aes(color = "ROI"), slice_index = 1,
                 color_scale = ggplot2::scale_color_manual("Third", values = "red"))
  expect_identical(guide_titles(render(p)), c("First", "Second", "Third"))
  expect_identical(guide_titles(render(ggbrain_build(p))), c("First", "Second", "Third"))
})

test_that("boxed labels order color and fill guides independently of raster guides", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  atlas <- RNifti::asNifti(array(rep(1:2, each = 8), c(4, 4, 2)))
  base <- ggbrain() + images(list(atlas = atlas), labels = data.frame(value = 1:2, region = c("A", "B"))) +
    slices("k=1") + geom_brain("atlas", ggplot2::aes(fill = value),
                               fill_scale = ggplot2::scale_fill_gradient("Image"), show_legend = TRUE)
  palette <- c(A = "pink", B = "cyan")
  for (geom in list(geom_region_label, geom_region_label_repel)) {
    boxes <- function(guide) geom(
      "atlas", ggplot2::aes(label = region, color = value, fill = region),
      color_scale = ggplot2::scale_color_gradient("Text"),
      fill_scale = ggplot2::scale_fill_manual("Box", values = palette, guide = guide,
                                              aesthetics = c("fill", "colour"))
    )
    fig <- render(base + boxes("legend"))
    expect_identical(guide_titles(fig), c("Image", "Text", "Box"))
    marks <- ggplot2::ggplot_build(fig[[1]])$data[[2]]
    expect_equal(marks$fill, unname(palette[marks$label]))
    expect_identical(guide_titles(render(base + boxes("none"))), c("Image", "Text"))
    first <- boxes(ggplot2::guide_legend(order = 1))
    expect_identical(guide_titles(render(base + first)), c("Box", "Image", "Text"))
  }
})
