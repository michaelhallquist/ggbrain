test_that("geom_brain preserves explicit limits and breaks with and without fill_scale", {
  arr <- array(0, dim = c(4, 4, 2))
  arr[2:3, 2:3, 1] <- c(-3, -1, 2, 5)
  arr[2:3, 2:3, 2] <- c(-2, 1, 3, 4)
  img <- ggbrain_images$new(list(stat = RNifti::asNifti(arr)))

  # 1) Explicit limits + breaks on geom_brain() with default fill_scale (NULL)
  g1 <- ggbrain(images = img) + slices(c("k=1", "k=2")) +
    geom_brain("stat", limits = c(-10, 10), breaks = range_breaks())
  p1 <- render(g1)
  lay1 <- g1$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels[[1L]]$get_layers()[[1L]]
  expect_true(lay1$bisided)
  expect_equal(lay1$fill_scale$neg_scale$limits, c(-10, 0))
  expect_equal(lay1$fill_scale$pos_scale$limits, c(0, 10))
  expect_identical(
    names(lay1$fill_scale$pos_scale$breaks(c(0, 10))),
    names(range_breaks()(c(0, 10)))
  )

  # 2) Explicit limits on geom_brain() with user fill_scale
  g2 <- ggbrain(images = img) + slices(c("k=1", "k=2")) +
    geom_brain("stat", limits = c(-12, 12), fill_scale = ggplot2::scale_fill_viridis_c())
  p2 <- render(g2)
  expect_equal(p2[[1L]]$scales$get_scales("fill")$limits, c(-12, 12))
  expect_equal(p2[[2L]]$scales$get_scales("fill")$limits, c(-12, 12))

  # 3) Explicit limits and breaks set on fill_scale are preserved under unify_scales = TRUE
  custom_scale <- ggplot2::scale_fill_viridis_c(limits = c(-15, 15), breaks = c(-10, 0, 10))
  g3 <- ggbrain(images = img) + slices(c("k=1", "k=2")) +
    geom_brain("stat", fill_scale = custom_scale, unify_scales = TRUE)
  p3 <- render(g3)
  expect_equal(p3[[1L]]$scales$get_scales("fill")$limits, c(-15, 15))
  expect_equal(p3[[1L]]$scales$get_scales("fill")$breaks, c(-10, 0, 10))
  # Original caller scale was not mutated
  expect_equal(custom_scale$limits, c(-15, 15))

  # 4) Transformed scales transform data-space limits passed to geom_brain()
  pos_arr <- array(c(1, 10, 100, 1000), dim = c(2, 2, 2))
  pos_img <- ggbrain_images$new(list(stat = RNifti::asNifti(pos_arr)))
  g4 <- ggbrain(images = pos_img) + slices("k=1") +
    geom_brain("stat", limits = c(1, 10000), fill_scale = ggplot2::scale_fill_gradient(transform = "log10"))
  p4 <- render(g4)
  expect_equal(p4[[1L]]$scales$get_scales("fill")$limits, c(0, 4))
})

test_that("custom breaks on discrete fill scales (including scale_fill_lut) are preserved", {
  atlas <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")
  labs <- read.csv(system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain"))
  labs$value <- labs$roi_num
  yeo <- read_lut(system.file("extdata", "Yeo2011_7Networks_ColorLUT.txt", package = "ggbrain"))
  yeo$network <- c("Vis", "SomMot", "DorsAttn", "SalVentAttn", "Limbic", "Cont", "Default")

  g <- ggbrain() +
    images(c(atlas = atlas), labels = labs) +
    slices("z = 30") +
    geom_brain(
      "atlas",
      mapping = ggplot2::aes(fill = network),
      fill_scale = scale_fill_lut(yeo, by = "network", breaks = c("Default", "Cont"))
    )
  p <- render(g)
  expect_identical(p[[1L]]$scales$get_scales("fill")$breaks, c("Default", "Cont"))
})

test_that("ggbrain(base_size) propagates to individual panels", {
  arr <- array(1:8, dim = c(2, 2, 2))
  img <- ggbrain_images$new(list(underlay = RNifti::asNifti(arr)))

  g8 <- ggbrain(images = img, base_size = 8) + slices("k=1") + geom_brain("underlay")
  g22 <- ggbrain(images = img, base_size = 22) + slices("k=1") + geom_brain("underlay")
  p8 <- render(g8)
  p22 <- render(g22)

  expect_equal(p8[[1L]]$theme$text$size, 8)
  expect_equal(p22[[1L]]$theme$text$size, 22)
})

test_that("geom_outline merges adjacent parcels sharing a group and supports factor(value)", {
  underlay <- array(1, dim = c(6, 6, 2))
  arr <- array(0, dim = c(6, 6, 2))
  arr[2:3, 2:5, ] <- 1
  arr[4:5, 2:5, ] <- 2
  lb <- data.frame(value = 1:2, network = c("NetA", "NetA"), parcel = c("P1", "P2"))

  # Outlining by network merges adjacent parcels 1 and 2 (no interior seam at x=3,4, y=3,4)
  g_net <- ggbrain() +
    images(list(underlay = RNifti::asNifti(underlay))) +
    images(list(atlas = RNifti::asNifti(arr)), labels = lb) +
    slices("k = 1") +
    geom_outline("atlas", mapping = ggplot2::aes(colour = network), size = 1)
  p_net <- render(g_net)
  d_net <- ggplot2::ggplot_build(p_net[[1L]])$data[[1L]]
  expect_gt(nrow(d_net), 0L)
  interior_seam <- sum(d_net$x %in% c(3, 4) & d_net$y %in% c(3, 4))
  expect_equal(interior_seam, 0L)

  # Outlining by network with group = parcel draws interior seam between parcels
  g_sub <- ggbrain() +
    images(list(underlay = RNifti::asNifti(underlay))) +
    images(list(atlas = RNifti::asNifti(arr)), labels = lb) +
    slices("k = 1") +
    geom_outline("atlas", mapping = ggplot2::aes(colour = network, group = parcel), size = 1)
  p_sub <- render(g_sub)
  d_sub <- ggplot2::ggplot_build(p_sub[[1L]])$data[[1L]]
  expect_gt(sum(d_sub$x %in% c(3, 4) & d_sub$y %in% c(3, 4)), 0L)

  base <- ggbrain() + images(list(atlas = RNifti::asNifti(arr)), labels = lb) + slices("k = 1")
  stroke <- ggplot2::scale_colour_manual(values = c(NetA = "purple"))
  coloured <- geom_outline("atlas", ggplot2::aes(group = value, colour = network), colour_scale = stroke)
  fixed <- geom_outline("atlas", ggplot2::aes(group = value), colour = "white")
  pixels <- function(layer) ggplot2::ggplot_build(render(base + layer)[[1]])$data[[1]]
  expect_equal(pixels(coloured)[c("x", "y")], pixels(fixed)[c("x", "y")])
  expect_identical(unique(pixels(coloured)$fill), "purple")
  expect_identical(stroke$aesthetics, "colour")

  # Two different parcel colours cannot describe a single network stroke.
  expect_error(render(base + geom_outline("atlas", ggplot2::aes(group = network, colour = parcel))),
               "one color per group")
  expect_error(render(base + geom_outline("atlas", ggplot2::aes(group = network, colour = value - 1.5))),
               "one color per group")
  expect_error(render(base + geom_outline("atlas", ggplot2::aes(colour = value))), "explicit aes")
  expect_error(geom_outline("atlas", ggplot2::aes(fill = network)), "Unsupported outline aesthetic")
  expect_error(geom_outline("atlas", ggplot2::aes(colour = network), colour = "white"), "fixed color")
  expect_error(geom_outline("atlas", colour_scale = ggplot2::scale_fill_discrete()), "scale_color")

  # Mapping colour = factor(value) renders cleanly with discrete scale
  arr2 <- array(0, dim = c(6, 6, 2))
  arr2[2:3, 2:3, ] <- 10
  arr2[4:5, 4:5, ] <- 20
  g_fac <- ggbrain() +
    images(list(underlay = RNifti::asNifti(underlay))) +
    images(list(atlas = RNifti::asNifti(arr2))) +
    slices("k = 1") +
    geom_outline("atlas", mapping = ggplot2::aes(colour = factor(value)), size = 1)
  p_fac <- render(g_fac)
  expect_no_error(b_fac <- ggplot2::ggplot_build(p_fac[[1L]]))
  expect_length(unique(b_fac$data[[1L]]$fill), 2L)
  expect_setequal(b_fac$plot$scales$get_scales("fill")$get_limits(), c("10", "20"))

  # blur_edge does not mutate pvt_alpha across repeated renders
  g_blur <- ggbrain() +
    images(list(underlay = RNifti::asNifti(underlay))) +
    images(list(atlas = RNifti::asNifti(arr2))) +
    slices("k = 1") +
    geom_outline("atlas", colour = "cyan", alpha = 0.5, blur_edge = 0.8)
  p_b1 <- render(g_blur)
  p_b2 <- render(g_blur)
  a1 <- max(ggplot2::ggplot_build(p_b1[[1L]])$data[[1L]]$alpha, na.rm = TRUE)
  a2 <- max(ggplot2::ggplot_build(p_b2[[1L]])$data[[1L]]$alpha, na.rm = TRUE)
  expect_equal(a1, 0.5, tolerance = 1e-6)
  expect_equal(a2, 0.5, tolerance = 1e-6)
})

test_that("geom_outline handles logical contrasts, omitted groups, colour/color aliases, and R6 resets", {
  # Logical contrasts with mapped colour render both states cleanly
  cont <- array(0, dim = c(8, 8, 2))
  cont[2:4, 2:4, 1] <- 5
  cont[5:7, 5:7, 1] <- 1
  base_log <- ggbrain() + images(list(a = RNifti::asNifti(cont))) + slices("k = 1")

  for (unify in c(TRUE, FALSE)) {
    p_val <- render(base_log + geom_outline("a > 3", ggplot2::aes(colour = value), unify_scales = unify))
    b_val <- ggplot2::ggplot_build(p_val[[1L]])
    expect_false(anyNA(b_val$data[[1L]]$fill))
    expect_length(unique(b_val$data[[1L]]$fill), 2L)

    p_grp <- render(base_log + geom_outline("a > 3", ggplot2::aes(group = value, colour = value), unify_scales = unify))
    b_grp <- ggplot2::ggplot_build(p_grp[[1L]])
    expect_false(anyNA(b_grp$data[[1L]]$fill))
    expect_length(unique(b_grp$data[[1L]]$fill), 2L)

    p_fac <- render(base_log + geom_outline("a > 3", ggplot2::aes(colour = factor(value)), unify_scales = unify))
    b_fac <- ggplot2::ggplot_build(p_fac[[1L]])
    expect_false(anyNA(b_fac$data[[1L]]$fill))
    expect_setequal(b_fac$plot$scales$get_scales("fill")$get_limits(), c("FALSE", "TRUE"))
  }

  # Omitted NA-group and NA-value pixels do not pollute unified or default scales
  arr <- array(0, dim = c(10, 10, 2))
  arr[2:4, 2:4, 1] <- 1
  arr[5:7, 2:4, 1] <- 2
  arr[2:4, 6:8, 1] <- 3
  arr[2:4, 2:4, 2] <- 2
  arr[6:8, 6:8, 2] <- 4
  lb <- data.frame(
    value = 1:4,
    network = factor(c("HiddenNet", "NetA", "NetB", "NetC"),
                     levels = c("HiddenNet", "NetA", "NetB", "NetC", "UnusedNet")),
    grp = c(NA_character_, "G1", "G2", "G3"),
    beta_hi = c(100, 2.5, 1.0, 4.0),
    beta_neg = c(-5.0, 2.0, 3.0, 4.0),
    stringsAsFactors = FALSE
  )
  base_atlas <- ggbrain() + images(list(atlas = RNifti::asNifti(arr)), labels = lb) + slices(c("k = 1", "k = 2"))

  p_hi <- render(base_atlas + geom_outline("atlas", ggplot2::aes(group = grp, colour = beta_hi)))
  expect_equal(p_hi[[1L]]$scales$get_scales("fill")$get_limits(), c(1, 4))

  for (unify in c(TRUE, FALSE)) {
    g_neg <- base_atlas + geom_outline("atlas", ggplot2::aes(group = grp, colour = beta_neg), unify_scales = unify)
    render(g_neg)
    ol <- g_neg$ggb_plot$.__enclos_env__$private$pvt_ggbrain_panels[[1L]]$get_layers()[[1L]]
    expect_false(ol$bisided)
  }

  p_disc <- render(base_atlas + geom_outline("atlas", ggplot2::aes(group = grp, colour = network)))
  expect_equal(p_disc[[1L]]$scales$get_scales("fill")$get_limits(), c("NetA", "NetB", "NetC"))

  # Explicit drop = FALSE preserves unused factor levels on discrete scales
  p_keep <- render(base_atlas + geom_outline(
    "atlas", ggplot2::aes(group = grp, colour = network),
    colour_scale = ggplot2::scale_colour_manual(
      values = c(HiddenNet = "grey", NetA = "red", NetB = "blue", NetC = "green", UnusedNet = "orange"),
      drop = FALSE
    )
  ))
  expect_true("UnusedNet" %in% p_keep[[1L]]$scales$get_scales("fill")$get_limits())

  # Expressions evaluated on NA background pixels do not leak "RNA" into discrete scale
  p_expr <- render(base_atlas + geom_outline("atlas", ggplot2::aes(colour = paste0("R", value))))
  expect_setequal(p_expr[[1L]]$scales$get_scales("fill")$get_limits(), c("R1", "R2", "R3", "R4"))

  # American spelling aliases, dual-aesthetic scales, silent cyan default, and geom_brain mapping order
  expect_silent(g_default <- base_atlas + geom_outline("atlas", ggplot2::aes(group = value)))
  expect_identical(g_default$ggb_layers[[1L]]$colour, "cyan")

  p_us <- render(base_atlas + geom_outline("atlas", ggplot2::aes(group = value), color = "magenta"))
  expect_identical(unique(ggplot2::ggplot_build(p_us[[1L]])$data[[1L]]$fill), "magenta")

  sc_us <- ggplot2::scale_color_manual(values = c(HiddenNet = "grey", NetA = "red", NetB = "blue", NetC = "green"))
  p_us_sc <- render(base_atlas + geom_outline("atlas", ggplot2::aes(color = network), color_scale = sc_us))
  expect_setequal(unique(ggplot2::ggplot_build(p_us_sc[[1L]])$data[[1L]]$fill), c("grey", "red", "blue"))

  sc_dual <- ggplot2::scale_colour_manual(
    values = c(HiddenNet = "grey", NetA = "red", NetB = "blue", NetC = "green"),
    aesthetics = c("colour", "fill")
  )
  expect_no_error(render(base_atlas + geom_outline("atlas", ggplot2::aes(colour = network), colour_scale = sc_dual)))

  expect_error(geom_outline("atlas", colour = "red", color = "blue"), "not both")
  expect_error(geom_outline("atlas", colour_scale = sc_us, color_scale = sc_us), "not both")

  # Raster mappings occupy the second position, just as they do for outlines.
  raster <- geom_brain("atlas", ggplot2::aes(fill = network), name = "parcel fill")
  expect_identical(raster$ggb_layers[[1L]]$name, "parcel fill")
  expect_no_error(render(base_atlas + raster))

  # R6 active bindings: switching to fixed colour clears mapping$colour, and colour_scale <- NULL resets
  l_r6 <- ggbrain_layer_outline$new(
    definition = "atlas",
    mapping = ggplot2::aes(group = network, colour = grp),
    colour_scale = sc_us
  )
  l_r6$colour_scale <- NULL
  expect_null(l_r6$colour_scale)
  l_r6$color <- "yellow"
  expect_identical(l_r6$colour, "yellow")
  expect_null(l_r6$mapping$colour)
  g_r6 <- base_atlas$clone(deep = TRUE)
  g_r6$add_layers(list(l_r6))
  expect_identical(unique(ggplot2::ggplot_build(render(g_r6)[[1L]])$data[[1L]]$fill), "yellow")
})

test_that("outline scales and strokes use the same slice context", {
  d <- expand.grid(dim1 = 1:6, dim2 = 1:6)
  d$value <- ifelse(d$dim1 < 3L, 1L, 2L)
  d$region <- ifelse(d$value == 2L, "visible", NA_character_)
  layer <- ggbrain_layer_outline$new(definition = "atlas", data = d,
    mapping = ggplot2::aes(group = region, color = value - mean(value)))
  visible <- (d$value - mean(d$value))[!is.na(d$region)]
  expect_equal(outline_mapped_values(layer, d), unique(visible))

  layer$color <- "red"
  pixels <- ggplot2::ggplot_build(layer$add_to_gg(ggplot2::ggplot()))$data[[1L]]
  expect_identical(unique(pixels$fill), "red")
})

test_that("chained define() contrasts and complex contrast_parser expressions work", {
  a <- RNifti::asNifti(array(1:8, dim = c(2, 2, 2)))
  b <- RNifti::asNifti(array(rep(2, 8), dim = c(2, 2, 2)))

  g <- ggbrain() +
    images(list(a = a, b = b)) +
    slices("k = 1") +
    define(d1 := a - b) +
    define(d2 := d1[d1 > 0]) +
    geom_brain("d2")
  expect_no_error(render(g))
  vals <- g$get_slice_data("d2")[[1L]]$value
  expect_equal(sort(stats::na.omit(vals)), c(1, 2))

  # Complex expressions in contrast_parser
  dat <- data.frame(dim1 = 1:4, dim2 = 1L, a.value = c(-1, 0, 2, 3))
  attr(dat, "image") <- "a"
  expect_equal(ggbrain:::contrast_parser("2 * a[a > 0]", dat)$value, c(NA, NA, 4, 6))
  expect_equal(ggbrain:::contrast_parser("abs(a[a < 0])", dat)$value, c(1, NA, NA, NA))
  expect_equal(ggbrain:::contrast_parser("(a + 1)[a > 0]", dat)$value, c(NA, NA, 3, 4))

  # String literals matching image names are not rewritten
  dat_str <- data.frame(
    dim1 = 1:2, dim2 = 1L,
    atlas.value = c(1, 2),
    atlas.label = c("atlas", "other"),
    stringsAsFactors = FALSE
  )
  attr(dat_str, "image") <- "atlas"
  expect_equal(ggbrain:::contrast_parser('atlas[atlas.label == "atlas"]', dat_str)$value, c(1, NA))

  # Dotted image names resolve to <name>.value
  dat_dot <- data.frame(dim1 = 1:2, dim2 = 1L, t.map.value = c(1, 3))
  attr(dat_dot, "image") <- "t.map"
  expect_equal(ggbrain:::contrast_parser("t.map[t.map > 1]", dat_dot)$value, c(NA, 3))

  # Duplicate contrast deduplication does not skip subsequent entries
  img <- ggbrain_images$new(list(a = a))
  sl <- img$get_slices("k = 1")
  sl$compute_contrasts(list(c1 = "a + 1", c2 = "a + 2"))
  expect_silent(sl$compute_contrasts(list(c1 = "a + 1", c2 = "a + 2")))
})

test_that("+.ggb rejects non-ggb objects and + render(...) forwards arguments", {
  arr <- array(1:8, dim = c(2, 2, 2))
  img <- ggbrain_images$new(list(stat = RNifti::asNifti(arr)))
  g <- ggbrain(images = img) + slices(c("k=1", "k=2")) + geom_brain("stat")

  expect_error(g + patchwork::plot_layout(ncol = 1), "Call render\\(\\) first")
  expect_error(g + 5, "Call render\\(\\) first")

  p_keep <- g + render(guides = "keep")
  expect_identical(p_keep$patches$layout$guides, "keep")
})

test_that("cluster_slices rounding at volume bounds and outline fixed mode work", {
  arr <- array(0, dim = c(5, 5, 5))
  arr[2:3, 2:3, 1] <- 5
  vol <- RNifti::asNifti(arr)
  aff <- diag(c(2.3, 2.3, 2.3, 1))
  aff[3, 4] <- -90.16
  RNifti::sform(vol) <- structure(aff, code = 2L)

  g <- ggbrain() +
    images(list(a = vol)) +
    define(clusters := cluster_voxels(a)) +
    slices(cluster_slices("clusters", n = 1, plane = "axial")) +
    geom_brain("a")
  expect_no_error(render(g))

  # Fixed outline with multiple clusters uses fixed outline without N-entry legend
  arr2 <- array(0, dim = c(7, 7, 3))
  arr2[2:3, 2:3, 2] <- 4
  arr2[5:6, 5:6, 2] <- 5
  g_fixed <- ggbrain() +
    images(list(a = RNifti::asNifti(arr2))) +
    define(clusters := cluster_voxels(a)) + slices(cluster_slices("clusters", n = 2)) +
    geom_brain("a") + geom_outline("clusters", mapping = ggplot2::aes(group = cluster_id),
                                  colour = "yellow", show_legend = FALSE)
  render(g_fixed)
  ol <- Filter(function(l) inherits(l, "ggbrain_layer_outline"), g_fixed$ggb_plot$layers)[[1L]]
  expect_identical(ol$colour, "yellow")
  expect_false(ol$show_legend)
  expect_null(ol$fill_scale)
})

test_that("scale break helpers, R6 bindings, label defaults, and image methods handle edge cases", {
  # range_breaks(n = 0) keeps min/max labels; constant range does not duplicate
  rb0 <- range_breaks(n = 0)(c(1, 10))
  expect_equal(names(rb0), c("1", "10"))
  expect_equal(unname(rb0), c(1, 10))
  rb_const <- range_breaks()(c(5, 5))
  expect_length(rb_const, 1L)
  expect_equal(names(rb_const), "5")

  # integer_breaks deduplicates floored breaks
  ib <- integer_breaks()(c(0.1, 0.9))
  expect_equal(ib, unique(ib))

  # Reading trim_threads, fill_holes, remove_specks works and trim_threads accepts 0
  lay <- ggbrain_layer_brain$new(definition = "a")
  expect_identical(lay$trim_threads, 0L)
  expect_identical(lay$fill_holes, 0L)
  expect_identical(lay$remove_specks, 0L)
  lay$trim_threads <- 0L
  expect_identical(lay$trim_threads, 0L)

  # ggbrain_label$new() works with defaults
  expect_no_error(lbl <- ggbrain_label$new())
  expect_identical(lbl$min_px, 1L)

  # British colour spelling on region labels does not warn
  atlas <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")
  labs <- read.csv(system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain"))
  labs$value <- labs$roi_num
  g_col <- ggbrain() +
    images(c(atlas = atlas), labels = labs) +
    slices("z = 30") +
    geom_brain("atlas") +
    geom_region_label("atlas", ggplot2::aes(label = network), colour = "yellow")
  expect_no_warning(ggplot2::ggplot_build(render(g_col)[[1L]]))

  # filter_images validates character vector names; winsorize_images handles NAs and negative tails
  arr <- array(c(-100, -5, -1, 0, 1, 5, 100, NA_real_), dim = c(2, 2, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(arr)))
  expect_error(img$filter_images(c(missing = "value > 0")), "subset")
  expect_no_error(img$winsorize_images("a", quantiles = c(0.2, 0.8)))
  wvals <- as.numeric(img$get_images("a"))
  expect_gt(min(wvals, na.rm = TRUE), -100)
  expect_lt(max(wvals, na.rm = TRUE), 100)

  # Adding to an empty ggbrain_images works with +
  empty <- ggbrain_images$new()
  expect_no_error(comb <- empty + img)
  expect_identical(comb$get_image_names(), "a")
})

test_that("C++ fill_from_edge, integer_mode, nn_impute, and df2mat handle edge cases safely", {
  # fill_from_edge does not mutate input matrix in place
  m <- matrix(c(FALSE, TRUE, TRUE, FALSE), 2, 2)
  m_copy <- m + 0L
  res <- ggbrain:::fill_from_edge(m, 4L)
  expect_identical(as.logical(m), as.logical(m_copy))

  # fill_from_edge seeds full borders so border indentations are not misclassified as holes
  border_pocket <- matrix(TRUE, 7, 7)
  border_pocket[1, 3:4] <- FALSE # open to top edge
  border_pocket[4, 4] <- FALSE   # true interior hole
  holes <- !ggbrain:::fill_from_edge(border_pocket, 4L)
  expect_equal(sum(holes), 1L)
  expect_true(holes[4, 4])
  expect_false(any(holes[1, 3:4]))

  # integer_mode handles empty input and demote_zeros with negative numbers
  expect_true(is.na(ggbrain:::integer_mode(integer(0), TRUE)))
  expect_identical(ggbrain:::integer_mode(c(-5L, 0L, 0L, 0L), TRUE), -5L)
  expect_identical(ggbrain:::integer_mode(c(0L, 0L, 0L), TRUE), 0L)
  expect_identical(ggbrain:::integer_mode(c(-5L, 0L, 0L, 0L), FALSE), 0L)

  # nn_impute respects ignore_zeros = FALSE in mode aggregation and validates args upfront
  m_zero <- matrix(c(0, 0, NA, 1), 2, 2)
  imp_keep <- nn_impute(m_zero, neighbors = 3, radius = 2, aggfun = "mode", ignore_zeros = FALSE)
  expect_equal(imp_keep[1, 2], 0)
  expect_error(nn_impute(matrix(1, 2, 2), neighbors = 0), "neighbors")
  expect_error(nn_impute(matrix(1, 2, 2), radius = -1), "radius")

  # df2mat handles empty frames, missing cells, and invalid indices safely
  empty_df <- data.frame(dim1 = integer(0), dim2 = integer(0), value = numeric(0))
  expect_equal(dim(ggbrain:::df2mat(empty_df)), c(0L, 0L))
  sparse_df <- data.frame(dim1 = c(1L, 3L), dim2 = c(1L, 3L), value = c(5, 9))
  sparse_mat <- ggbrain:::df2mat(sparse_df)
  expect_true(is.na(sparse_mat[2, 2]))
  expect_equal(sparse_mat[1, 1], 5)
  expect_equal(sparse_mat[3, 3], 9)
  bad_df <- data.frame(dim1 = c(0L, 1L), dim2 = c(1L, 1L), value = c(1, 2))
  expect_error(ggbrain:::df2mat(bad_df), "positive, non-missing")
})
