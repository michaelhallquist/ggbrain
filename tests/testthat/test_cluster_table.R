make_mni_synthetic_nifti <- function(arr, pixdim = c(2, 2, 2), origin = c(-20, -20, -10),
                                     las = FALSE, code = 4L) {
  vol <- RNifti::asNifti(arr)
  aff <- diag(c(if (las) -pixdim[1L] else pixdim[1L], pixdim[2L], pixdim[3L], 1))
  aff[1:3, 4L] <- origin
  RNifti::sform(vol) <- structure(aff, code = as.integer(code))
  vol
}

test_that("cluster_table() extracts clusters cleanly from a no-plot ggb specification", {
  arr <- array(0, dim = c(21, 15, 7))
  # Positive cluster in right hemisphere (x > 0): voxels i=15:18 (x = 8..14), j=7:9, k=3:4
  arr[15:18, 7:9, 3:4] <- 3.5
  arr[16, 8, 3] <- 5.2
  # Negative cluster in left hemisphere (x < 0): voxels i=3:5 (x = -16..-12), j=7:9, k=3:4
  arr[3:5, 7:9, 3:4] <- -3.0
  arr[4, 8, 4] <- -6.1

  stat <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-20, -20, -10))

  # No-plot ggb specification using the same + grammar
  spec <- ggbrain() +
    images(list(stat = stat)) +
    define(active := stat[abs(stat) > 2.5])

  tbl <- cluster_table(spec, definition = "active", min_clust_size = 5, nn = 1)
  tbl_pipe <- (ggbrain() + images(list(stat = stat)) + define(active := stat[abs(stat) > 2.5])) |>
    cluster_table(definition = "active", min_clust_size = 5, nn = 1)

  expect_s3_class(tbl, "ggbrain_cluster_table")
  expect_s3_class(tbl, "tbl_df")
  expect_identical(tbl, tbl_pipe)
  expect_true(inherits(spec, "ggb"))
  expect_equal(nrow(tbl), 2L)

  # Cluster 1 is larger (4*3*2 = 24 voxels) -> positive, right hemisphere
  expect_identical(tbl$voxels, c(24L, 18L))
  expect_equal(tbl$volume_mm3, c(24 * 8, 18 * 8))
  expect_identical(tbl$side, c("positive", "negative"))
  expect_identical(tbl$hemisphere, c("R", "L"))
  expect_equal(tbl$peak_value, c(5.2, -6.1))
  expect_equal(tbl$peak_i, c(16L, 4L))
  expect_equal(tbl$peak_j, c(8L, 8L))
  expect_equal(tbl$peak_k, c(3L, 4L))
  expect_equal(tbl$peak_x, c(-20 + 15 * 2, -20 + 3 * 2))
  expect_equal(tbl$mean_value[1L], (23 * 3.5 + 5.2) / 24)
  expect_equal(tbl$mean_value[2L], (17 * -3.0 + -6.1) / 18)
})

test_that("cluster_table() inherits cluster_slices() / geom_brain_clusterized() and matches figure data", {
  t1 <- system.file("extdata", "mni_template_2009c_pe_grid.nii.gz", package = "ggbrain")
  pe <- system.file("extdata", "signed_pe_ptfce_fwe_p05.nii.gz", package = "ggbrain")

  brain <- ggbrain() +
    images(c(underlay = t1, pe = pe)) +
    slices(cluster_slices(
      definition = "pe[abs(pe) > 3]",
      nclusters = 4,
      min_clust_size = 40,
      plane = "axial",
      slice_at = "peak"
    )) +
    geom_brain("underlay", show_legend = FALSE) +
    geom_brain("pe[abs(pe) > 3]", name = "PE")

  tbl_inherited <- cluster_table(brain)

  # cluster_table() is a pure extractor: brain remains an intact, renderable ggb object
  expect_true(inherits(brain, "ggb"))
  rendered <- render(brain)
  expect_s3_class(rendered, "ggbrain_patchwork")
  fig_clusters <- brain$get_cluster_data()

  expect_equal(nrow(tbl_inherited), nrow(fig_clusters))
  expect_identical(tbl_inherited$voxels, as.integer(fig_clusters$size))
  expect_identical(tbl_inherited$side, fig_clusters$side)
  expect_equal(tbl_inherited$peak_i, as.integer(fig_clusters$slice_i))
  expect_equal(tbl_inherited$peak_j, as.integer(fig_clusters$slice_j))
  expect_equal(tbl_inherited$peak_k, as.integer(fig_clusters$slice_k))
  expect_equal(tbl_inherited$peak_value, fig_clusters$slice_value)
  expect_equal(tbl_inherited$com_x, fig_clusters$com_x)
  expect_equal(tbl_inherited$com_y, fig_clusters$com_y)
  expect_equal(tbl_inherited$com_z, fig_clusters$com_z)

  # Layer lookup and explicit nclusters override work
  tbl_layer <- cluster_table(brain, layer = "PE", min_clust_size = 40, nclusters = 2)
  expect_equal(nrow(tbl_layer), 2L)
  expect_equal(tbl_layer$voxels, tbl_inherited$voxels[1:2])

  # Multiple cluster specs add cluster_source column
  brain_multi <- brain + geom_brain_clusterized("pe[pe > 3.5]", name = "PosPE", nclusters = 2, min_clust_size = 30)
  tbl_multi <- cluster_table(brain_multi)
  expect_true("cluster_source" %in% names(tbl_multi))
  expect_equal(nrow(tbl_multi), 6L)
})

test_that("cluster_table(subpeaks = TRUE) detects distance-separated local maxima for positive and negative clusters", {
  # 2mm isotropic voxels: distance between i=2 and i=10 is 16mm (>= 12mm);
  # distance between i=2 and i=5 is 6mm (< 12mm, should be suppressed);
  # distance between i=10 and i=18 is 16mm (>= 12mm)
  arr <- array(0, dim = c(21, 9, 5))
  arr[2:19, 3:5, 2:4] <- 2.0
  arr[2, 4, 3] <- 8.0   # primary peak (x = -18)
  arr[5, 4, 3] <- 7.0   # 6mm away from primary -> suppressed at min_peak_dist = 12
  arr[10, 4, 3] <- 6.5  # 16mm away -> sub-peak 1 (x = -2, Midline)
  arr[18, 4, 3] <- 5.5  # 16mm from sub-peak 1 -> sub-peak 2 (x = +14, R)

  # Negative cluster with two separated local minima
  arr[2:14, 7:8, 2:3] <- -2.0
  arr[3, 7, 2] <- -7.5   # primary negative peak
  arr[13, 7, 2] <- -5.0  # 20mm away -> negative sub-peak

  stat <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-20, -10, -6))

  spec <- ggbrain() + images(list(stat = stat))
  tbl <- cluster_table(spec, definition = "stat", subpeaks = TRUE, min_peak_dist = 12, max_subpeaks = 3, nn = 1)

  expect_true("is_subpeak" %in% names(tbl))

  pos_rows <- tbl[tbl$cluster_index == 1L, ]
  expect_equal(nrow(pos_rows), 3L) # primary + 2 sub-peaks (i=5 suppressed)
  expect_identical(pos_rows$is_subpeak, c(FALSE, TRUE, TRUE))
  expect_equal(pos_rows$peak_value, c(8.0, 6.5, 5.5))
  expect_equal(pos_rows$peak_i, c(2L, 10L, 18L))
  # Primary cluster spans x=-18..+16 -> Bilateral; sub-peaks report own hemisphere
  expect_identical(pos_rows$hemisphere, c("Bilateral", "Midline", "R"))
  # Sub-peaks do not duplicate cluster size / volume / CoM
  expect_true(!is.na(pos_rows$voxels[1L]) && all(is.na(pos_rows$voxels[-1L])))
  expect_true(!is.na(pos_rows$volume_mm3[1L]) && all(is.na(pos_rows$volume_mm3[-1L])))
  expect_true(!is.na(pos_rows$com_x[1L]) && all(is.na(pos_rows$com_x[-1L])))

  neg_rows <- tbl[tbl$cluster_index == 2L, ]
  expect_equal(nrow(neg_rows), 2L)
  expect_equal(neg_rows$peak_value, c(-7.5, -5.0))
  expect_equal(neg_rows$peak_i, c(3L, 13L))

  # Respect max_subpeaks cap
  tbl_cap <- cluster_table(spec, definition = "stat", subpeaks = TRUE, min_peak_dist = 12, max_subpeaks = 1, nn = 1)
  expect_equal(sum(tbl_cap$cluster_index == 1L), 2L)

  # Flat/binary clusters should not emit spurious plateau sub-peaks
  flat_arr <- array(0, dim = c(21, 5, 5))
  flat_arr[2:18, 2:4, 2:4] <- 1.0
  flat_nii <- make_mni_synthetic_nifti(flat_arr, pixdim = c(2, 2, 2), origin = c(-20, -4, -4))
  flat_spec <- ggbrain() + images(list(mask = flat_nii))
  tbl_flat <- cluster_table(flat_spec, definition = "mask", subpeaks = TRUE, min_peak_dist = 8)
  expect_equal(nrow(tbl_flat), 1L)
  expect_false(tbl_flat$is_subpeak)
})

test_that("hemisphere inference handles LAS orientation and uncalibrated images cleanly", {
  # LAS affine: x = origin_x - 2*(i-1). With origin_x = 20, i=1 -> x=+20 (R), i=21 -> x=-20 (L)
  arr <- array(0, dim = c(21, 5, 5))
  arr[2:3, 2:3, 2:3] <- 5.0    # x = +18..+16 -> R
  arr[19:20, 2:3, 2:3] <- 4.0  # x = -16..-18 -> L
  arr[11, 2:3, 2:3] <- 3.0     # x = 0 -> Midline

  las_vol <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(20, -4, -4), las = TRUE, code = 4L)
  las_spec <- ggbrain() + images(list(stat = las_vol))
  tbl_las <- cluster_table(las_spec, definition = "stat", nn = 1)
  expect_setequal(tbl_las$hemisphere, c("R", "L", "Midline"))
  expect_identical(tbl_las$hemisphere[tbl_las$peak_value == 5.0], "R")
  expect_identical(tbl_las$hemisphere[tbl_las$peak_value == 4.0], "L")
  expect_identical(tbl_las$hemisphere[tbl_las$peak_value == 3.0], "Midline")

  # Uncalibrated synthetic image (xform code = 0) returns NA hemisphere
  raw_vol <- RNifti::asNifti(arr)
  raw_spec <- ggbrain() + images(list(stat = raw_vol))
  tbl_raw <- cluster_table(raw_spec, definition = "stat", nn = 1)
  expect_true(all(is.na(tbl_raw$hemisphere)))
})

test_that("cluster_table() annotates peak labels and atlas overlap percentages", {
  arr <- array(0, dim = c(10, 6, 4))
  # 10-voxel cluster: 6 voxels in parcel 1 (Insula), 3 voxels in parcel 2 (IFG), 1 voxel unlabeled (0)
  arr[2:6, 2:3, 2] <- 4.0
  arr[2, 2, 2] <- 6.0 # peak in parcel 1

  atlas <- array(0L, dim = c(10, 6, 4))
  atlas[2:4, 2:3, 2] <- 1L # 6 voxels inside cluster
  atlas[2:4, 4, 2] <- 1L   # 3 extra voxels of parcel 1 outside cluster (total = 9)
  atlas[5, 2:3, 2] <- 2L   # 2 voxels
  atlas[6, 2, 2] <- 2L     # 1 voxel -> 3 voxels of parcel 2 inside cluster (total = 3)
  # atlas[6, 3, 2] stays 0 (unlabeled)

  labs <- data.frame(
    value = c(1L, 2L),
    region = c("Insula", "IFG"),
    network = c("Salience", "Salience"),
    stringsAsFactors = FALSE
  )

  stat_nii <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-10, -6, -4))
  atlas_nii <- make_mni_synthetic_nifti(atlas, pixdim = c(2, 2, 2), origin = c(-10, -6, -4))

  spec_labeled <- ggbrain() +
    images(list(stat = stat_nii, atlas = atlas_nii), labels = list(atlas = labs))
  res <- cluster_table(
    spec_labeled,
    definition = "stat",
    atlas = "atlas",
    label_column = "region",
    return_overlap = TRUE
  )

  expect_named(res, c("clusters", "overlap"))
  expect_identical(res$clusters$peak_label, "Insula")
  expect_identical(res$clusters$atlas_overlap, "Insula (60.0%), IFG (30.0%)")

  expect_equal(nrow(res$overlap), 2L)
  expect_identical(res$overlap$label, c("Insula", "IFG"))
  expect_identical(res$overlap$voxels, c(6L, 3L))
  expect_equal(res$overlap$pct_cluster, c(60, 30))
  expect_equal(res$overlap$pct_parcel, c(100 * 6 / 9, 100))

  # Grouping by coarser label_column (network) sums parcel voxels cleanly
  tbl_net <- cluster_table(spec_labeled, definition = "stat", atlas = "atlas", label_column = "network")
  expect_identical(tbl_net$peak_label, "Salience")
  expect_identical(tbl_net$atlas_overlap, "Salience (90.0%)")

  # Auto-detected label_column picks first categorical column when label_column = NULL
  tbl_auto <- cluster_table(spec_labeled, definition = "stat", atlas = "atlas")
  expect_identical(tbl_auto$peak_label, "Insula")

  # Works with unlabeled integer atlas (falls back to integer ID strings)
  spec_unlab <- ggbrain() + images(list(stat = stat_nii, atlas = atlas_nii))
  tbl_unlab <- cluster_table(spec_unlab, definition = "stat", atlas = "atlas")
  expect_identical(tbl_unlab$peak_label, "1")
  expect_identical(tbl_unlab$atlas_overlap, "1 (60.0%), 2 (30.0%)")
})

test_that("format_cluster_table() produces clean journal-ready output including subpeaks and empty tables", {
  arr <- array(0, dim = c(21, 9, 5))
  arr[2:18, 3:5, 2:3] <- 2.5
  arr[3, 4, 2] <- 6.25
  arr[16, 4, 2] <- 4.80
  arr[3:5, 7:8, 2:3] <- -3.50
  arr[4, 7, 2] <- -5.12

  atlas <- array(0L, dim = c(21, 9, 5))
  atlas[2:9, 3:5, 2:3] <- 1L
  atlas[10:18, 3:5, 2:3] <- 2L
  atlas[3:5, 7:8, 2:3] <- 3L
  labs <- data.frame(value = 1:3, label = c("Left_PFC", "Right_PFC", "Left_Insula"), stringsAsFactors = FALSE)

  stat_nii <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-20, -10, -4))
  atlas_nii <- make_mni_synthetic_nifti(atlas, pixdim = c(2, 2, 2), origin = c(-20, -10, -4))

  spec <- ggbrain() +
    images(list(stat = stat_nii, atlas = atlas_nii), labels = list(atlas = labs))
  res <- cluster_table(
    spec,
    definition = "stat",
    atlas = "atlas",
    subpeaks = TRUE,
    min_peak_dist = 12,
    nn = 1,
    return_overlap = TRUE
  )

  fmt <- format_cluster_table(res, stat_name = "t", digits = 2L, coord_digits = 0L, include_mean = TRUE)
  expect_s3_class(fmt, "tbl_df")
  expect_true(all(c("Cluster", "Region", "Hemi", "Side", "k", "Volume (mm^3)", "x", "y", "z", "t", "Mean", "Atlas Overlap") %in% names(fmt)))
  # Row 2 is sub-peak of Cluster 1: blank Cluster, k, Volume, Side, Mean, Atlas Overlap; indented Region
  expect_identical(fmt$Cluster[2L], "")
  expect_identical(fmt$k[2L], "")
  expect_identical(fmt[["Volume (mm^3)"]][2L], "")
  expect_identical(fmt$Region[2L], "  Right_PFC")
  expect_identical(fmt$t[1:3], c("6.25", "4.80", "-5.12"))

  # coords = "both" includes both Peak and CoM coordinates
  fmt_both <- format_cluster_table(res$clusters, coords = "both")
  expect_true(all(c("Peak x", "Peak y", "Peak z", "CoM x", "CoM y", "CoM z") %in% names(fmt_both)))
  expect_identical(fmt_both[["CoM x"]][2L], "")

  # Empty cluster table (no surviving voxels) returns 0-row table and formats cleanly
  tbl_empty <- cluster_table(spec, definition = "stat[abs(stat) > 100]")
  expect_s3_class(tbl_empty, "ggbrain_cluster_table")
  expect_equal(nrow(tbl_empty), 0L)
  fmt_empty <- format_cluster_table(tbl_empty)
  expect_equal(nrow(fmt_empty), 0L)
  expect_true(all(vapply(fmt_empty, is.character, logical(1L))))
})

test_that("cluster_table() validates arguments clearly", {
  vol <- RNifti::asNifti(array(1, c(4, 4, 4)))
  g <- ggbrain() + images(list(stat = vol))

  expect_error(cluster_table(), "must be a ggbrain")
  expect_error(cluster_table("not_a_ggb"), "must be a ggbrain")
  expect_error(cluster_table(g), "No cluster specification found")
  expect_error(cluster_table(g, definition = "stat", layer = "L"), "not both")
  expect_error(cluster_table(g, definition = "stat", return_overlap = TRUE), "requires specifying an 'atlas'")
  expect_error(cluster_table(g, definition = "stat", atlas = "missing"), "not found")
  expect_error(cluster_table(g, definition = "stat", nclusters = 0), "positive integer or Inf")
  expect_error(cluster_table(ggbrain(), definition = "stat"), "No images found")
})

test_that("cluster_table() generates table_note and format_cluster_table(output = 'flextable') builds APA tables", {
  skip_if_not_installed("flextable")

  arr <- array(0, dim = c(21, 9, 5))
  arr[2:18, 3:5, 2:3] <- 2.5
  arr[3, 4, 2] <- 6.25
  arr[16, 4, 2] <- 4.80
  atlas <- array(0L, dim = c(21, 9, 5))
  atlas[2:9, 3:5, 2:3] <- 1L
  atlas[10:18, 3:5, 2:3] <- 2L
  labs <- data.frame(value = 1:2, label = c("Left_PFC", "Right_PFC"), stringsAsFactors = FALSE)

  stat_nii <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-20, -10, -4))
  atlas_nii <- make_mni_synthetic_nifti(atlas, pixdim = c(2, 2, 2), origin = c(-20, -10, -4))

  spec <- ggbrain() +
    images(list(stat = stat_nii, atlas = atlas_nii), labels = list(atlas = labs))
  tbl <- cluster_table(
    spec,
    definition = "stat",
    min_clust_size = 5,
    nn = 1,
    atlas = "atlas",
    subpeaks = TRUE,
    min_peak_dist = 12
  )

  note <- attr(tbl, "table_note")
  expect_true(is.character(note) && nzchar(note))
  expect_match(note, "6-connected")
  expect_match(note, "MNI152")
  expect_match(note, "12 mm")
  expect_match(note, "atlas")

  # Default peak coordinates flextable has Peak (mm) spanner and Note. footer
  ft_peak <- format_cluster_table(tbl, stat_name = "z", coord_digits = 0, output = "flextable")
  expect_s3_class(ft_peak, "flextable")
  expect_equal(flextable::nrow_part(ft_peak, "header"), 2L)
  expect_equal(flextable::nrow_part(ft_peak, "footer"), 1L)
  expect_true("Peak (mm)" %in% unlist(ft_peak$header$dataset[1L, ]))
  expect_equal(as.numeric(ft_peak$body$dataset[["Peak z"]]), round(tbl$peak_z))
  expect_equal(as.numeric(ft_peak$body$dataset[["z"]]), round(tbl$peak_value, 2))
  expect_true(grepl("^Note\\. ", ft_peak$footer$dataset[1L, 1L]))

  # coords = "both" has both Peak (mm) and CoM (mm) spanners
  ft_both <- format_cluster_table(tbl, coords = "both", stat_name = "z", output = "flextable")
  expect_s3_class(ft_both, "flextable")
  expect_true(all(c("Peak (mm)", "CoM (mm)") %in% unlist(ft_both$header$dataset[1L, ])))

  # Passing an already-formatted tibble into format_cluster_table(output = "flextable") works
  fmt_tbl <- format_cluster_table(tbl, stat_name = "z", note = "Custom note.")
  expect_s3_class(fmt_tbl, "ggbrain_formatted_cluster_table")
  expect_identical(attr(fmt_tbl, "table_note"), "Custom note.")
  ft_from_fmt <- format_cluster_table(fmt_tbl, output = "flextable")
  expect_s3_class(ft_from_fmt, "flextable")
  expect_true(grepl("Custom note\\.", ft_from_fmt$footer$dataset[1L, 1L]))

  # note = "" suppresses footer line
  ft_nonote <- format_cluster_table(tbl, output = "flextable", note = "")
  expect_equal(flextable::nrow_part(ft_nonote, "footer"), 0L)
})

test_that("save_cluster_table() exports to CSV, DOCX, and HTML cleanly", {
  arr <- array(0, dim = c(10, 6, 4))
  arr[2:5, 2:3, 2] <- 4.2
  arr[3, 2, 2] <- 6.1
  stat_nii <- make_mni_synthetic_nifti(arr, pixdim = c(2, 2, 2), origin = c(-10, -6, -4))

  spec <- ggbrain() + images(list(stat = stat_nii))
  tbl <- cluster_table(spec, definition = "stat", nn = 1)

  # CSV export works without optional dependencies
  csv_path <- tempfile(fileext = ".csv")
  on.exit(unlink(csv_path), add = TRUE)
  res_csv <- save_cluster_table(tbl, csv_path, stat_name = "z", coord_digits = 0)
  expect_true(file.exists(res_csv))
  csv_back <- utils::read.csv(res_csv, check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(nrow(csv_back), 1L)
  expect_equal(csv_back$z, 6.1)

  expect_error(save_cluster_table(tbl, tempfile(fileext = ".xlsx")), "csv, docx, or html")

  skip_if_not_installed("flextable")
  html_path <- tempfile(fileext = ".html")
  on.exit(unlink(html_path), add = TRUE)
  res_html <- save_cluster_table(tbl, html_path, stat_name = "z")
  expect_true(file.exists(res_html))
  expect_gt(file.info(res_html)$size, 0)

  ft <- format_cluster_table(tbl, stat_name = "z", output = "flextable")
  expect_error(save_cluster_table(ft, tempfile(fileext = ".csv")), "data.frame for CSV")

  skip_if_not_installed("officer")
  docx_path <- tempfile(fileext = ".docx")
  on.exit(unlink(docx_path), add = TRUE)
  res_docx <- save_cluster_table(
    tbl,
    docx_path,
    title = "Table 1. Synthetic Clusters",
    stat_name = "z",
    coord_digits = 0
  )
  expect_true(file.exists(res_docx))
  expect_gt(file.info(res_docx)$size, 0)

  doc_summary <- officer::docx_summary(officer::read_docx(res_docx))
  expect_true(any(grepl("Table 1\\. Synthetic Clusters", doc_summary$text)))
  expect_true(any(doc_summary$content_type == "table cell" & doc_summary$text == "6.10"))

  # Also accepts a pre-built flextable directly
  docx_ft <- tempfile(fileext = ".docx")
  on.exit(unlink(docx_ft), add = TRUE)
  expect_true(file.exists(save_cluster_table(ft, docx_ft)))
})

test_that("peak statistics and anatomical coordinates survive CSV export", {
  a <- array(0, c(5, 5, 3))
  a[3, 3, 2] <- 7.25
  spec <- ggbrain() + images(list(a = RNifti::asNifti(a)))
  tbl <- cluster_table(spec, definition = "a")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  for (coords in c("peak", "com", "both")) {
    save_cluster_table(tbl, path, coords = coords, stat_name = "z")
    csv <- utils::read.csv(path, check.names = FALSE)
    expect_equal(csv$z, 7.25)
    if (coords != "com") expect_equal(csv[["Peak z"]], 1)
    if (coords != "peak") expect_equal(csv[["CoM z"]], 1)
  }
})

test_that("cluster measurements use millimetres for all NIfTI spatial units", {
  a <- array(0, c(7, 3, 3))
  a[2:6, 2, 2] <- c(8, 1, 1, 1, 6)
  measure <- function(unit, scale) {
    v <- make_mni_synthetic_nifti(a, pixdim = c(2, 3, 4) * scale,
                                  origin = c(2, -5, 2) * scale)
    RNifti::pixunits(v) <- unit
    spec <- ggbrain() + images(list(a = v))
    cluster_table(spec, definition = "a", subpeaks = TRUE, min_peak_dist = 8)
  }
  mm <- measure("mm", 1)
  expect_equal(mm$peak_x, c(4, 12))
  expect_equal(mm$volume_mm3[1], 120)
  expect_equal(mm$hemisphere, c("Midline", "R"))
  for (other in list(measure("m", .001), measure("um", 1000))) {
    expect_equal(other, mm, tolerance = 1e-6)
  }
})

test_that("translated affines classify both midline boundaries consistently", {
  a <- array(0, c(60, 3, 3))
  a[c(48, 49, 53, 54), 2, 2] <- c(-8, 5, -6, 7)
  measure <- function(unit, scale) {
    v <- make_mni_synthetic_nifti(a, pixdim = rep(2 * scale, 3),
                                  origin = c(-100, 0, 0) * scale)
    RNifti::pixunits(v) <- unit
    tab <- cluster_table(ggbrain() + images(list(a = v)), definition = "a")
    tab$hemisphere[order(tab$peak_i)]
  }
  for (unit in c("mm", "m", "um")) {
    scale <- switch(unit, mm = 1, m = .001, um = 1000)
    expect_identical(measure(unit, scale), c("L", "Midline", "Midline", "R"))
  }
})
