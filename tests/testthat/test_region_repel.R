test_that("both repel geoms place labels off ROIs on the displayed slice", {
  atlas <- array(0, c(60, 60, 2))
  atlas[19:32, 20:26, 1] <- 1
  atlas[19:32, 31:37, 1] <- 2
  atlas[25, 28, 1] <- 3
  imgs <- ggbrain_images$new(list(underlay = RNifti::asNifti(atlas * 0 + 1),
                                  atlas = RNifti::asNifti(atlas)))
  imgs$add_labels(atlas = data.frame(value = 1:3, name = factor(c("Upper", "Lower", "Small"))))
  base <- ggbrain(images = imgs) + slices(c("k=1", "k=2")) + geom_brain("underlay")
  for (geom in list(geom_region_text_repel, geom_region_label_repel)) {
    fig <- render(base + geom("atlas", ggplot2::aes(label = name), min_px = 2L, seed = 42))
    labels <- tail(ggplot2::ggplot_build(fig[[1]])$data, 1)[[1]]
    expect_equal(as.character(labels$label), c("Upper", "Lower"))
    expect_equal(atlas[, , 1][cbind(round(labels$x_orig), round(labels$y_orig))], 1:2)
    expect_equal(atlas[, , 1][cbind(labels$x, labels$y)], c(0, 0))
    expect_false(anyDuplicated(labels[c("x", "y")]) > 0)
    expect_false(any(vapply(ggplot2::ggplot_build(fig[[2]])$data, function(d) "label" %in% names(d), logical(1))))
    expect_no_error(grid::grid.force(ggplot2::ggplotGrob(fig[[1]])))
  }
})

test_that("ROI placement respects manual nudges, direction, and disconnected regions", {
  map <- matrix(NA_real_, 30, 30)
  map[c(8:10, 18:20), 12:18] <- 1
  centres <- data.frame(dim1 = 14, dim2 = 15, n = 42, value = 1, label = "ROI")
  build <- function(geom, ...) {
    layer <- ggbrain_label$new(centres, geom = geom, ...)
    layer$region_map <- map
    ggplot2::ggplot_build(ggplot2::ggplot() + layer)$data[[1]]
  }
  auto <- build("label_repel", direction = "y")
  expect_equal(map[cbind(auto$x_orig, auto$y_orig)], 1)
  expect_equal(auto$x, auto$x_orig)
  expect_true(is.na(map[cbind(auto$x, auto$y)]))
  manual <- build("text_repel", nudge_x = 3)
  expect_equal(c(manual$x_orig, manual$x, manual$y), c(14, 17, 15))
  plain <- build("text")
  expect_equal(c(plain$x, plain$y), c(14, 15))
})

test_that("an obscured straight leader can be cleared with a local move", {
  # The first label sits between the second label and its ROI.
  pos <- data.frame(x = c(10, 10, 20), y = c(12, 5, 12),
                    anchor_x = c(5, 10, 20), anchor_y = c(12, 20, 16))
  boxes <- repel_leader_box(pos$x, pos$y, 2, 1, pos$anchor_x, pos$anchor_y, TRUE)
  # Moving left clears the leader. Moving to the rightmost spot would cover label three.
  spots <- list(data.frame(x = c(10, 7, 20), y = 12), NULL, NULL)
  result <- adjust_repel_leaders(pos, boxes, spots, 1:3)
  expect_equal(result$x, c(7, 10, 20))
  expect_equal(result$y, pos$y)
  expect_equal(result[c("anchor_x", "anchor_y")], pos[c("anchor_x", "anchor_y")])

  spots[[1]] <- data.frame(x = c(10, 20), y = 12)
  expect_identical(adjust_repel_leaders(pos, boxes, spots, 1:3), pos)
  boxes <- repel_leader_box(pos$x, pos$y, 2, 1, pos$anchor_x, pos$anchor_y, c(TRUE, FALSE, TRUE))
  expect_identical(adjust_repel_leaders(pos, boxes, spots, 1:3), pos)
})

test_that("the Schaefer intraparietal leader adjustment is opt-in for both repel helpers", {
  path <- system.file("extdata", package = "ggbrain")
  lookup <- read.csv(file.path(path, "Schaefer_200_7networks_labels.csv"))
  lookup <- subset(lookup, network == "DorsAttn")
  lookup$value <- lookup$roi_num
  lookup$label <- gsub("_", " ", sub("^(L|R)_", "", lookup$MNI_Glasser_HCP_v1.0))
  base <- ggbrain() +
    images(c(underlay = file.path(path, "mni_template_2009c_2mm.nii.gz"))) +
    images(c(atlas = file.path(path, "Schaefer_200_7networks_2009c_2mm.nii.gz")), labels = lookup) +
    slices("x=-30") + geom_brain("underlay")

  for (geom in list(geom_region_text_repel, geom_region_label_repel)) {
    positions <- function(...) {
      figure <- render(base + geom("atlas", min_px = 10, size = 3, seed = 42, ...))
      layer <- tail(ggplot2::ggplot_build(figure[[1]])$data, 1)[[1]]
      layer[!is.na(layer$label), c("label", "x_orig", "y_orig", "x", "y")]
    }
    original <- positions()
    improved <- positions(avoid_leader_lines = TRUE)
    expect_identical(positions(avoid_leader_lines = FALSE), original)
    expect_identical(positions(avoid_leader_lines = TRUE, segment.colour = NA), original)
    expect_identical(improved[c("label", "x_orig", "y_orig")], original[c("label", "x_orig", "y_orig")])

    # The near-vertical leader to Area IntraParietal 1 is to the left of
    # the ventral label after repair. Its own text and ROI anchor stay put.
    ip1 <- which(original$label == "Area IntraParietal 1")
    ventral <- which(original$label == "Area Lateral IntraParietal ventral")
    expect_identical(improved[ip1, ], original[ip1, ])
    expect_gt(improved$x[ventral] - improved$x[ip1], original$x[ventral] - original$x[ip1])
  }
})
