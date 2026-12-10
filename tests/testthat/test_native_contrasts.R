test_that("named and inline expressions are computed before display interpolation", {
  a <- array(rep(c(1, 4, 2, 5), 6), c(4, 3, 2))
  inputs <- list(a = RNifti::asNifti(a), expected = RNifti::asNifti(a^2),
                 thresholded = RNifti::asNifti(a * (a > 3)))
  p <- ggbrain() + images(inputs) + slices("k=1") +
    define(active := a[a > 3]) + define(squared := a^2) + define(copy := squared) +
    geom_brain("copy") + geom_outline("inline := a^2", outline = "red")

  for (resolution in c(0.5, 1.5)) {
    view <- p + target_resolution(resolution, "linear")
    data <- view$get_slice_data()[[1]]
    expect_equal(data$active$value, data$thresholded$value)
    expect_false(isTRUE(all.equal(data$expected$value, data$a$value^2)))
    for (name in c("squared", "copy", "inline")) {
      expect_equal(data[[name]]$value, data$expected$value)
    }
    expect_equal(view$ggb_plot$slices$slice_matrix[[1]]$inline,
                 view$ggb_plot$slices$slice_matrix[[1]]$expected)
  }
  expect_identical(p$ggb_images$get_image_names(), names(inputs))
})

test_that("thresholds and cluster statistics use the same complete volume", {
  a <- array(1, c(4, 3, 2))
  a[3:4, , 1] <- 4
  a[, , 2] <- 10
  expected <- a
  expected[a <= mean(a)] <- 0
  p <- ggbrain() + images(list(a = RNifti::asNifti(a), expected = RNifti::asNifti(expected))) +
    define(active := a[a > mean(a)]) + geom_brain("a") + geom_brain("active")
  first <- (p + slices("k=1"))$get_slice_data("active")[[1]]
  expect_true(all(is.na(first$value)))
  p <- p + define(clusters := cluster_voxels(active))
  report <- cluster_table(p)
  expect_equal(report$voxels, 12)
  expect_equal(report$mean_value, 10)

  view <- p + slices(cluster_slices("clusters", n = 1, at = "peak")) +
    target_resolution(0.5, "linear")
  selected <- view$get_slice_data()[[1]]
  expect_equal(selected$active$value, selected$expected$value)
  expect_equal(view$ggb_plot$slices$slice_number, report$peak_k)
  expect_equal(cluster_table(view), report)
})

test_that("logical and categorical volumes follow the discrete display grid", {
  a <- array(rep(c(1, 4, 1, 4), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  img$add_contrasts(c(flag = "a > 3.8",
                      cls = "case_when(flag ~ 'high', TRUE ~ 'low')",
                      high = "cls[cls.label == 'high']"))
  sl <- img$get_slices("k=1", target_resolution = 0.5, resample_interpolation = 3L)
  data <- sl$slice_data[[1]]
  expected <- a[round(sl$slice_grid[[1]]$dim1_vox), round(sl$slice_grid[[1]]$dim2_vox), 1] > 3.8
  expect_identical(data$flag$value, as.vector(expected))
  expect_false(identical(data$flag$value, data$a$value > 3.8))
  expect_identical(as.character(data$cls$label), ifelse(as.vector(expected), "high", "low"))
  expect_identical(levels(data$high$label), c("high", "low"))
  expect_identical(!is.na(data$high$value), data$flag$value)
  expect_identical(names(which(attr(sl$as_tibble(), "is_contrast"))), c("flag", "cls", "high"))
})

test_that("atlas subsets retain measurements and distinguish zero from missing", {
  a <- array(rep(1:4, 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(atlas = RNifti::asNifti(a)))
  img$add_labels(atlas = data.frame(value = 1:4, beta = c(0, NA, 2, 5)))
  sl <- img$get_slices("k=1", contrasts = c(beta = "kept.beta", kept = "atlas[atlas < 4]"),
                       target_resolution = 0.5, resample_interpolation = 1L)
  data <- sl$slice_data[[1]]
  expect_equal(data$beta$value, data$kept$beta)
  expect_true(any(data$beta$value == 0, na.rm = TRUE))
  expect_true(all(is.na(data$beta$value[data$atlas$value %in% c(2, 4)])))
  expect_true(isTRUE(attr(data$beta, "measured_statistic")))
})

test_that("cached definitions and unnamed inline expressions have distinct sources", {
  a <- array(rep(c(1, 2, 4, 5), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  img$add_contrasts(c(con = "a[a > 3]"))
  p <- ggbrain(images = img) + slices("k=1") +
    geom_brain("con") + geom_brain("a + 1") + geom_outline("a > 2", outline = "red")
  panel <- p$get_slice_data()[[1]]
  expect_equal(panel$con$value, rep(c(NA, NA, 4, 5), 3))
  expect_equal(cluster_table(p + define(clusters := cluster_voxels(con)))$voxels, 12)
  expect_equal(panel$con.1$value, panel$a$value + 1)
  expect_equal(panel$con.2$value, panel$a$value > 2)
})

test_that("remove_null_space crops to pre-contrast input images even when contrasts fill background", {
  brain <- array(0, c(10, 10, 2))
  brain[4:7, 4:7, ] <- 5
  img <- ggbrain_images$new(list(a = RNifti::asNifti(brain)))

  base <- ggbrain(images = img) + slices("k=1") + geom_brain("a")
  with_cls <- base + define(cls := case_when(a > 3 ~ "hi", TRUE ~ "lo"))
  with_flag <- base + define(low := a <= 3)
  with_shift <- base + define(shifted := a + 1)
  with_overwrite <- base + define(a := a + 1)

  expect_identical(dim(base$get_slice_data("a", as_matrix = TRUE)[[1L]]), c(4L, 4L))
  expect_identical(dim(with_cls$get_slice_data("a", as_matrix = TRUE)[[1L]]), c(4L, 4L))
  expect_identical(dim(with_flag$get_slice_data("a", as_matrix = TRUE)[[1L]]), c(4L, 4L))
  expect_identical(dim(with_shift$get_slice_data("a", as_matrix = TRUE)[[1L]]), c(4L, 4L))
  expect_warning(
    ow_mat <- with_overwrite$get_slice_data("a", as_matrix = TRUE)[[1L]],
    "overwrite input images"
  )
  expect_identical(dim(ow_mat), c(4L, 4L))

  expect_identical(
    dim((base + target_resolution(0.7, "linear"))$get_slice_data("a", as_matrix = TRUE)[[1L]]),
    dim((with_cls + target_resolution(0.7, "linear"))$get_slice_data("a", as_matrix = TRUE)[[1L]])
  )
})

test_that("volume evaluator resolves stats summaries and preserves dims on common helpers", {
  a <- array(seq_len(24), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  sl <- img$get_slices("k=1", contrasts = c(
    above_med = "a[a > median(a)]",
    above_q75 = "a[a > quantile(a, 0.75)]",
    zscore = "(a - mean(a)) / sd(a)",
    pvals = "2 * pnorm(-abs(a / 10))",
    as_num = "as.numeric(a > 10)",
    as_int = "as.integer(a > 10)",
    capped = "pmin(10, a)",
    cond = "if_else(a > 10, a, 0)"
  ))
  d <- sl$slice_data[[1L]]
  a1 <- as.vector(a[, , 1])
  expect_true(all(is.na(d$above_med$value)))
  expect_true(all(is.na(d$above_q75$value)))
  expect_equal(d$zscore$value, (a1 - mean(a)) / stats::sd(a))
  expect_equal(d$pvals$value, 2 * stats::pnorm(-abs(a1 / 10)))
  expect_equal(d$as_num$value, ifelse(a1 > 10, 1, NA_real_))
  expect_equal(d$as_int$value, ifelse(a1 > 10, 1L, NA_real_))
  expect_equal(d$capped$value, pmin(10, a1))
  expect_equal(d$cond$value, ifelse(a1 > 10, a1, NA_real_))
})

test_that("voxelwise opacity mapped to a define() contrast preserves zeros and resampling behavior", {
  dims <- c(4, 4, 2)
  effect <- array(2, dims)
  weights <- array(rep(c(0, 0.25, 0.75, 1), 8), dims)
  row1_alpha <- function(p) {
    built <- ggplot2::ggplot_build(render(p)[[1L]])$data[[1L]]
    built$alpha[built$y == 1L][order(built$x[built$y == 1L])]
  }

  p_img <- ggbrain() +
    images(list(effect = RNifti::asNifti(effect), weight = RNifti::asNifti(weights))) +
    slices("k=1") +
    geom_brain("effect", mapping = ggplot2::aes(alpha = 1 - weight))
  p_con <- ggbrain() +
    images(list(effect = RNifti::asNifti(effect), weight = RNifti::asNifti(weights))) +
    slices("k=1") +
    define(w_con := weight * 1) +
    geom_brain("effect", mapping = ggplot2::aes(alpha = 1 - w_con))
  expect_equal(row1_alpha(p_con), row1_alpha(p_img))
  expect_equal(row1_alpha(p_con), c(1, 0.75, 0.25, 0))

  z <- array(rep(c(0, 1, 2, 4), 8), dims)
  p_z_img <- ggbrain() +
    images(list(effect = RNifti::asNifti(effect), z = RNifti::asNifti(z))) +
    slices("k=1") +
    geom_brain("effect", mapping = ggplot2::aes(alpha = z), alpha_cutoff = 4) +
    target_resolution(0.5, "linear")
  p_z_con <- ggbrain() +
    images(list(effect = RNifti::asNifti(effect), z = RNifti::asNifti(z))) +
    slices("k=1") +
    define(z_copy := z * 1) +
    geom_brain("effect", mapping = ggplot2::aes(alpha = z_copy), alpha_cutoff = 4) +
    target_resolution(0.5, "linear")
  expect_equal(row1_alpha(p_z_con), row1_alpha(p_z_img))
})

test_that("overwriting a labeled atlas invalidates dropped columns cleanly", {
  a <- array(rep(1:4, 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(atlas = RNifti::asNifti(a)))
  img$add_labels(atlas = data.frame(value = 1:4, beta = c(0, NA, 2, 5)))

  expect_error(
    suppressWarnings(img$get_slices("k=1", contrasts = c(atlas = "atlas + 1", b = "atlas.beta"))),
    "not found.*atlas\\.beta"
  )
  expect_error(
    suppressWarnings(img$get_slices("k=1", contrasts = c(b = "atlas.beta", atlas = "atlas + 1"))),
    "not found.*atlas\\.beta"
  )
  expect_error(
    suppressWarnings(img$get_slices("k=1", contrasts = c(
      atlas = "case_when(atlas > 1 ~ 'hi', TRUE ~ 'lo')",
      b = "atlas.beta"
    ))),
    "not found.*atlas\\.beta"
  )
})

test_that("parcel-table numeric contrasts stay discrete while voxelwise hybrids interpolate", {
  a <- array(rep(1:4, 6), c(4, 3, 2))
  pe <- array(rep(c(1, 5, 2, 6), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(atlas = RNifti::asNifti(a), pe = RNifti::asNifti(pe)))
  img$add_labels(atlas = data.frame(value = 1:4, beta = c(0, 1, 2, 5)))

  sl <- img$get_slices("k=1", contrasts = c(
    kept = "atlas[atlas < 4]",
    beta = "kept.beta",
    sig_beta = "beta[beta >= 1]",
    hybrid = "atlas.beta + pe"
  ), target_resolution = 0.5, resample_interpolation = 3L)
  d <- sl$slice_data[[1L]]

  expect_equal(d$beta$value, d$kept$beta)
  expect_equal(sort(unique(d$beta$value)), c(0, 1, 2))
  expect_equal(sort(unique(d$sig_beta$value)), c(1, 2))
  expect_gt(length(unique(d$hybrid$value)), 4L)
})

test_that("inline contrast collisions warn, slice_matrix stays in sync, and discrete types are preserved", {
  a <- array(seq_len(60), c(5, 4, 3))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))

  p_col <- ggbrain(images = img) + slices("k=1") +
    define(pos := a[a > 10]) +
    geom_brain("pos") +
    geom_outline("pos := a[a > 2]", outline = "red")
  expect_warning(render(p_col), "Inline contrast\\(s\\) overwrite existing contrast definitions: pos")

  # Multi-plane logical contrast keeps logical storage mode in slice_matrix when make_square = TRUE
  sl_sq <- img$get_slices(c("k=1", "i=1"), contrasts = c(flag = "a > 30"), make_square = TRUE)
  expect_identical(typeof(sl_sq$slice_matrix[[1L]]$flag), "logical")
  expect_identical(typeof(sl_sq$slice_matrix[[2L]]$flag), "logical")

  # compute_contrasts() keeps slice_matrix aligned with slice_data
  sl_upd <- img$get_slices("k=1", contrasts = c(c1 = "a + 1", c2 = "c1 * 2"))
  expect_warning(sl_upd$compute_contrasts(c(c1 = "a + 100")), "replaced")
  expect_equal(sl_upd$slice_matrix[[1L]]$c1[1L], sl_upd$slice_data[[1L]]$c1$value[1L])
  expect_equal(sl_upd$slice_matrix[[1L]]$c2[1L], sl_upd$slice_data[[1L]]$c2$value[1L])

  # fill_labels = TRUE retains conjunction factor levels
  sl_fl <- img$get_slices("k=1", fill_labels = TRUE,
                          contrasts = c(cls = "case_when(a > 10 ~ 'hi', TRUE ~ 'lo')"))
  expect_s3_class(sl_fl$slice_data[[1L]]$cls$label, "factor")
  expect_identical(levels(sl_fl$slice_data[[1L]]$cls$label), c("hi", "lo"))

  # General contrast errors do not use cluster-specific wording
  expect_error(
    img$get_slices("k=1", contrasts = c(x = "a[case_when(a > 1 ~ 'hi') == 'hi']")),
    "top-level expression"
  )
  expect_error(
    img$get_slices("k=1", contrasts = c(c1 = "c2 + 1", c2 = "c1 + 1")),
    "Circular contrast dependency"
  )
})

test_that("self-referential replacements read the preceding native contrast", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  base <- ggbrain(images = img) + slices("k=1")
  expected <- rep(c(NA, NA, 6, 8), 3)
  p <- base + define(a := a * 2) + geom_brain("a := a[a > 4]")
  expect_equal(suppressWarnings(p$get_slice_data("a")[[1]]$value), expected)
  p <- base + define(pos := a * 2) + geom_brain("pos := pos[pos > 4]")
  expect_warning(d <- p$get_slice_data("pos"), "overwrite existing contrast")
  expect_equal(d[[1]]$value, expected)

  img$add_contrasts(c(pos = "a * 2"))
  p <- ggbrain(images = img) + slices("k=1") + define(pos := pos + 1) +
    geom_brain("pos := pos[pos.value > 5]")
  expect_warning(d <- p$get_slice_data("pos"), "overwrite existing contrast")
  expect_equal(d[[1]]$value, rep(c(NA, NA, 7, 9), 3))
  expect_equal(as.vector(evaluate_definition_3d(img, "pos", p$ggb_contrasts)$values),
               rep(c(3, 5, 7, 9), 6))
})

test_that("string predicates preserve the native grid in atlas masks and conjunctions", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  img$add_labels(a = data.frame(value = 1:4, roi = c("Left A", "Left B", "Right A", "Right B")))
  d <- img$get_slices("k=1", contrasts = c(
    left = "a[grepl('^left', a.roi, ignore.case = TRUE)]",
    prefix = "a[startsWith(a.roi, 'Left')]",
    side = "case_when(startsWith(a.roi, 'Left') ~ 'L', TRUE ~ 'R')"
  ))$slice_data[[1]]
  expect_equal(d$left$value, rep(c(1, 2, NA, NA), 3))
  expect_equal(d$prefix$value, d$left$value)
  expect_equal(as.character(d$side$label), rep(c("L", "L", "R", "R"), 3))
  expect_equal(sum(evaluate_definition_3d(img, "grepl('Left', a.roi)")$mask), 12)
})

test_that("qualified and bare if_else share voxelwise semantics", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  d <- img$get_slices("k=1", contrasts = c(
    qualified = "dplyr::if_else(a > 2, a, 0L)", bare = "if_else(a > 2, a, 0L)"
  ))$slice_data[[1]]
  expect_equal(d$qualified$value, rep(c(NA, NA, 3, 4), 3))
  expect_equal(d$qualified$value, d$bare$value)
  expect_equal(sum(evaluate_definition_3d(img, "a[dplyr::if_else(a > 2, TRUE, FALSE)]")$mask), 12)
})

test_that("a shorter contrast prefix does not hide a dotted atlas name", {
  img <- ggbrain_images$new(list(a.foo = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  img$add_labels(a.foo = data.frame(value = 1:4, beta = c(0, 1, 3, 5)))
  d <- img$get_slices("k=1", contrasts = c(
    a = "a.foo * 2", b = "a.foo.beta", copy = "a.foo.value", a.kept = "a.foo[a.foo < 4]",
    sub = "a.kept.beta"
  ))$slice_data[[1]]
  expect_equal(d$b$value, rep(c(0, 1, 3, 5), 3))
  expect_equal(d$copy$value, d$a.foo$value)
  expect_equal(d$sub$value, rep(c(0, 1, 3, NA), 3))
})

test_that("explicit pixel evaluation invalidates a matching native definition only once", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  sl <- img$get_slices("k=1", contrasts = c(sq = "a^2", dep = "sq + 1"),
                       target_resolution = 0.5, resample_interpolation = 3L)
  before <- sl$slice_data[[1]]
  expect_false(isTRUE(all.equal(before$sq$value, before$a$value^2)))
  expect_warning(sl$compute_contrasts(c(sq = "a^2")), "replaced")
  d <- sl$slice_data[[1]]
  expect_equal(d$sq$value, d$a$value^2)
  expect_equal(d$dep$value, d$a$value^2 + 1)
  expect_equal(as.vector(sl$slice_matrix[[1]]$sq), d$sq$value)
  expect_silent(sl$compute_contrasts(c(sq = "a^2", dep = "sq + 1")))
})

test_that("chained define(), repeated add_contrasts(), and images() preserve prior contrast history", {
  arr <- array(rep(1:4, 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(arr)))
  expected <- rep(c(NA, NA, 6, 8), 3)

  p_con <- ggbrain(images = img) + slices("k=1") +
    define(pos := a * 2) + define(pos := pos[pos > 4]) + geom_brain("pos")
  expect_equal(p_con$get_slice_data("pos")[[1L]]$value, expected)
  expect_equal(cluster_table(p_con + define(regions := cluster_voxels(pos)))$voxels, 12)

  p_img <- ggbrain(images = img) + slices("k=1") +
    define(a := a * 2) + define(a := a[a > 4]) + geom_brain("a")
  expect_equal(suppressWarnings(p_img$get_slice_data("a")[[1L]]$value), expected)

  # Repeated add_contrasts(), + images(img), get_slices(contrasts = ...), and 4-stage chains
  img_chain <- ggbrain_images$new(list(a = RNifti::asNifti(arr)))
  img_chain$add_contrasts(c(pos = "a * 2"))
  expect_equal(
    img_chain$get_slices("k=1", contrasts = c(derived = "pos + 1"))$slice_data[[1L]]$derived$value,
    rep(c(3, 5, 7, 9), 3)
  )

  p_four <- ggbrain() + images(img_chain) + slices("k=1") +
    define(pos := pos + 1) + define(pos := pos * 10) +
    geom_brain("pos := pos[pos > 50]")
  expect_warning(d_four <- p_four$get_slice_data("pos"), "overwrite existing contrast")
  expect_equal(d_four[[1L]]$value, rep(c(NA, NA, 70, 90), 3))

  img_chain$add_contrasts(c(pos = "pos[pos > 4]"))
  expect_equal(img_chain$get_slices("k=1")$slice_data[[1L]]$pos$value, expected)

  p_plus_img <- ggbrain() + images(img_chain) + slices("k=1") + geom_brain("pos")
  expect_equal(p_plus_img$get_slice_data("pos")[[1L]]$value, expected)

  # Self-referential subsetting of a categorical conjunction preserves factor levels
  p_cls <- ggbrain(images = img) + slices("k=1") +
    define(cls := case_when(a > 3 ~ "high", a > 1 ~ "mid", TRUE ~ "low")) +
    define(cls := cls[cls.label != "low"]) +
    geom_brain("cls")
  d_cls <- p_cls$get_slice_data("cls")[[1L]]
  expect_identical(levels(d_cls$label), c("high", "mid", "low"))
  expect_equal(as.character(d_cls$label), rep(c(NA, "mid", "mid", "high"), 3))
})

test_that("dotted lookup columns survive longer contrast prefixes and qualified vector helpers work", {
  arr <- array(rep(1:4, 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(arr)))
  img$add_labels(a = data.frame(
    value = 1:4,
    p.fdr = c(0.001, 0.01, 0.5, NA_real_),
    roi = c("Left A", "Left B", "Right A", "Right B")
  ))

  d <- img$get_slices("k=1", contrasts = c(
    a.p = "a * 2",
    sig = "a[a.p.fdr < 0.05]",
    fdr_adj = "a[stats::p.adjust(a.p.fdr, 'fdr') < 0.05]",
    mid_bare = "a[between(a, 2, 3)]",
    mid_qual = "a[dplyr::between(a, 2, 3)]",
    coal_raw = "dplyr::coalesce(a, 0)",
    coal_col = "coalesce(a.p.fdr, 1)",
    near_two = "a[near(a, 2)]",
    qual_str = "a[base::startsWith(a.roi, 'Left') & base::grepl('A$', a.roi)]",
    qual_num = "base::pmin(3, base::as.numeric(a))"
  ))$slice_data[[1L]]

  expect_equal(d$sig$value, rep(c(1, 2, NA, NA), 3))
  expect_equal(d$fdr_adj$value, rep(c(1, 2, NA, NA), 3))
  expect_equal(d$mid_bare$value, rep(c(NA, 2, 3, NA), 3))
  expect_equal(d$mid_qual$value, d$mid_bare$value)
  expect_equal(d$coal_raw$value, rep(1:4, 3))
  expect_equal(d$coal_col$value, rep(c(0.001, 0.01, 0.5, 1), 3))
  expect_equal(d$near_two$value, rep(c(NA, 2, NA, NA), 3))
  expect_equal(d$qual_str$value, rep(c(1, NA, NA, NA), 3))
  expect_equal(d$qual_num$value, rep(c(1, 2, 3, 3), 3))
})

test_that("rendering applies cached input transformations exactly once", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  img$add_contrasts(c(a = "a * 2"))
  img$add_contrasts(c(a = "a + 1"))
  original <- img$contrasts
  p <- ggbrain(images = img) + slices("k=1") + geom_brain("a")
  expect_warning(direct <- img$get_slices("k=1"), "overwrite input images")
  expect_warning(rendered <- p$get_slice_data("a"), "overwrite input images")
  expect_equal(rendered[[1]]$value, rep(c(3, 5, 7, 9), 3))
  expect_equal(rendered[[1]]$value, direct$slice_data[[1]]$a$value)
  expect_equal(suppressWarnings(img$get_slices("k=1", contrasts = img$contrasts)$slice_data[[1]]$a$value),
               rep(c(3, 5, 7, 9), 3))
  expect_equal(as.vector(evaluate_definition_3d(img, "a", contrasts = img$contrasts)$values),
               rep(c(3, 5, 7, 9), 6))
  expect_equal(max(rendered[[1]]$value), cluster_table(p + define(regions := cluster_voxels(a)))$peak_value)
  expect_identical(img$contrasts, original)
})

test_that("a contrast name can be a prefix of the atlas column it reads", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  img$add_labels(a = data.frame(value = 1:4, p.fdr = c(.01, .02, .04, .1)))
  d <- img$get_slices("k=1", contrasts = c(a.p = "a[a.p.fdr < .05]"))
  expect_equal(d$slice_data[[1]]$a.p$value, rep(c(1, 2, 3, NA), 3))
  d_ind <- img$get_slices("k=1", contrasts = c(a.p = "b * 2", b = "a[a.p.fdr < .05]"))
  expect_equal(d_ind$slice_data[[1]]$a.p$value, rep(c(2, 4, 6, NA), 3))
  expect_error(img$get_slices("k=1", contrasts = c(x = "x.value")), "Circular")
  expect_error(img$get_slices("k=1", contrasts = c(x = "y + 1", y = "x.value")), "Circular")
})

test_that("p.adjust accepts a named p argument on the full grid", {
  a <- array(rep(c(.01, .02, .04, .1), 6), c(4, 3, 2))
  img <- ggbrain_images$new(list(a = RNifti::asNifti(a)))
  d <- img$get_slices("k=1", contrasts = c(adj = "stats::p.adjust(p = a, method = 'BH')"))
  expect_equal(d$slice_data[[1]]$adj$value, stats::p.adjust(as.vector(a), "BH")[1:12])
})

test_that("between accepts voxelwise lower and upper bounds", {
  img <- ggbrain_images$new(list(a = RNifti::asNifti(array(rep(1:4, 6), c(4, 3, 2)))))
  d <- img$get_slices("k=1", contrasts = c(mid = "dplyr::between(a, a - 1, 5 - a)"))
  expect_identical(d$slice_data[[1]]$mid$value, rep(c(TRUE, TRUE, FALSE, FALSE), 3))
})
