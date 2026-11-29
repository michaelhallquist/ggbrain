# Internal helper: find primary peak and optional distance-separated local sub-peaks within a cluster
find_cluster_peaks <- function(vox_idx, dims, values, header, subpeaks = FALSE,
                               min_peak_dist = 12, max_subpeaks = 3L) {
  ijk <- arrayInd(vox_idx, dims)
  xyz <- RNifti::voxelToWorld(ijk, header)
  if (is.null(dim(xyz))) {
    xyz <- matrix(xyz, ncol = 3L, byrow = TRUE)
  }

  vals <- as.numeric(values[vox_idx])
  mags <- abs(vals)

  # Primary peak: largest absolute value, breaking ties by array order
  # (matches select_cluster_voxels(..., slice_at = "peak"))
  primary_pos <- which.max(mags)
  selected <- primary_pos

  if (isTRUE(subpeaks) && max_subpeaks > 0L && length(vox_idx) > 1L) {
    # Build a tight 3D bounding box padded by 1 voxel with -Inf outside the cluster
    i_min <- min(ijk[, 1L]); i_max <- max(ijk[, 1L])
    j_min <- min(ijk[, 2L]); j_max <- max(ijk[, 2L])
    k_min <- min(ijk[, 3L]); k_max <- max(ijk[, 3L])

    box_dims <- c(i_max - i_min + 3L, j_max - j_min + 3L, k_max - k_min + 3L)
    sub_mag <- array(-Inf, dim = box_dims)
    ri <- ijk[, 1L] - i_min + 2L
    ci <- ijk[, 2L] - j_min + 2L
    si <- ijk[, 3L] - k_min + 2L
    sub_mag[cbind(ri, ci, si)] <- mags

    # A voxel is a 26-neighborhood local maximum if >= all 26 neighbors AND strictly
    # greater than at least one in-cluster neighbor (suppressing flat background plateaus).
    is_local_max <- rep(TRUE, length(vox_idx))
    has_lower_neighbor <- rep(FALSE, length(vox_idx))
    for (di in -1L:1L) {
      for (dj in -1L:1L) {
        for (dk in -1L:1L) {
          if (di == 0L && dj == 0L && dk == 0L) next
          nbr <- sub_mag[cbind(ri + di, ci + dj, si + dk)]
          is_local_max <- is_local_max & (mags >= nbr)
          has_lower_neighbor <- has_lower_neighbor | (is.finite(nbr) & mags > nbr)
        }
      }
    }
    is_local_max <- is_local_max & has_lower_neighbor

    cand_pos <- setdiff(which(is_local_max), primary_pos)
    if (length(cand_pos) > 0L) {
      cand_pos <- cand_pos[order(-mags[cand_pos], vox_idx[cand_pos])]
      for (p in cand_pos) {
        if (length(selected) >= 1L + max_subpeaks) break
        sel_xyz <- xyz[selected, , drop = FALSE]
        diffs <- sweep(sel_xyz, 2L, xyz[p, ], "-")
        dists <- sqrt(rowSums(diffs^2))
        if (all(dists >= min_peak_dist)) {
          selected <- c(selected, p)
        }
      }
    }
  }

  data.frame(
    vox_idx = vox_idx[selected],
    peak_i = as.integer(ijk[selected, 1L]),
    peak_j = as.integer(ijk[selected, 2L]),
    peak_k = as.integer(ijk[selected, 3L]),
    peak_x = as.numeric(xyz[selected, 1L]),
    peak_y = as.numeric(xyz[selected, 2L]),
    peak_z = as.numeric(xyz[selected, 3L]),
    peak_value = as.numeric(vals[selected]),
    is_subpeak = c(FALSE, rep(TRUE, length(selected) - 1L)),
    stringsAsFactors = FALSE
  )
}

# Internal helper: infer hemisphere from NIfTI RAS+ world x coordinates
infer_hemisphere <- function(peak_x, cluster_x = NULL, xform_code = 0L,
                             midline_tol = 4, is_subpeak = FALSE) {
  if (is.null(xform_code) || length(xform_code) == 0L || is.na(xform_code) || xform_code == 0L) {
    return(NA_character_)
  }
  if (!isTRUE(is_subpeak) && !is.null(cluster_x) && length(cluster_x) > 0L) {
    frac_l <- mean(cluster_x < -midline_tol)
    frac_r <- mean(cluster_x > midline_tol)
    if (frac_l >= 0.25 && frac_r >= 0.25) return("Bilateral")
  }
  if (abs(peak_x) <= midline_tol) {
    "Midline"
  } else if (peak_x < -midline_tol) {
    "L"
  } else {
    "R"
  }
}

# Internal helper: prepare atlas array, code->label lookup, and total voxels per label
prepare_atlas_lookup <- function(img_obj, atlas, label_column = NULL) {
  img_names <- img_obj$get_image_names()
  if (!atlas %in% img_names) {
    stop(glue::glue(
      "Atlas image '{atlas}' not found in ggbrain object. Available images: {paste(img_names, collapse = ', ')}"
    ))
  }

  atlas_arr <- as.array(img_obj$get_images(atlas, drop = TRUE))
  zero_tol <- img_obj$zero_tol
  labels_list <- img_obj$get_labels()
  lb <- labels_list[[atlas]]

  if (!is.null(lb)) {
    if (is.null(label_column)) {
      cat_cols <- attr(lb, "label_columns")
      if (is.null(cat_cols) || length(cat_cols) == 0L) {
        cat_cols <- names(lb)[vapply(lb, function(v) inherits(v, c("character", "factor", "ordered")), logical(1L))]
      }
      if ("label" %in% cat_cols) {
        label_column <- "label"
      } else if (length(cat_cols) > 0L) {
        label_column <- cat_cols[[1L]]
      } else {
        stop(glue::glue(
          "Atlas '{atlas}' has no categorical label columns. Specify 'label_column' explicitly."
        ))
      }
    } else {
      checkmate::assert_string(label_column)
      if (!label_column %in% names(lb)) {
        stop(glue::glue(
          "Column '{label_column}' not found in labels for atlas '{atlas}'. ",
          "Available columns: {paste(names(lb), collapse = ', ')}"
        ))
      }
    }
    codes <- lb$value
    lab_vals <- as.character(lb[[label_column]])
  } else {
    if (!is.null(label_column)) {
      stop(glue::glue(
        "Atlas '{atlas}' has no attached label table, so label_column = '{label_column}' cannot be used."
      ))
    }
    uvals <- sort(unique(as.vector(atlas_arr)))
    uvals <- uvals[is.finite(uvals) & abs(uvals) >= zero_tol]
    codes <- uvals
    lab_vals <- as.character(uvals)
  }

  # Map entire 3D atlas volume to labels once so per-cluster overlap and parcel totals are fast
  flat_atlas <- as.vector(atlas_arr)
  idx <- match(flat_atlas, codes)
  idx[!is.finite(flat_atlas) | abs(flat_atlas) < zero_tol] <- NA_integer_
  mapped_labels <- lab_vals[idx]

  non_na <- mapped_labels[!is.na(mapped_labels)]
  parcel_totals <- if (length(non_na) > 0L) {
    tab <- table(non_na)
    out <- as.integer(tab)
    names(out) <- names(tab)
    out
  } else {
    integer(0)
  }

  list(
    mapped_labels = mapped_labels,
    parcel_totals = parcel_totals,
    label_column = label_column
  )
}

# Internal helper: build an empty ggbrain_cluster_table with the expected schema
empty_cluster_table <- function(has_atlas = FALSE, subpeaks = FALSE, include_source = FALSE) {
  cols <- list(
    cluster_index = integer(0)
  )
  if (isTRUE(subpeaks)) cols$is_subpeak <- logical(0)
  cols <- c(cols, list(
    side = character(0),
    hemisphere = character(0),
    voxels = integer(0),
    volume_mm3 = numeric(0),
    peak_value = numeric(0),
    mean_value = numeric(0),
    peak_x = numeric(0),
    peak_y = numeric(0),
    peak_z = numeric(0),
    com_x = numeric(0),
    com_y = numeric(0),
    com_z = numeric(0),
    peak_i = integer(0),
    peak_j = integer(0),
    peak_k = integer(0)
  ))
  if (isTRUE(has_atlas)) {
    cols$peak_label <- character(0)
    cols$atlas_overlap <- character(0)
  }
  if (isTRUE(include_source)) {
    cols$cluster_source <- character(0)
  }
  tbl <- tibble::as_tibble(cols)
  class(tbl) <- c("ggbrain_cluster_table", class(tbl))
  tbl
}

empty_overlap_table <- function(include_source = FALSE) {
  cols <- list(
    cluster_index = integer(0),
    side = character(0),
    label = character(0),
    voxels = integer(0),
    pct_cluster = numeric(0),
    pct_parcel = numeric(0)
  )
  if (isTRUE(include_source)) {
    cols$cluster_source <- character(0)
  }
  tibble::as_tibble(cols)
}

# Internal helper: compute cluster table for a single definition/spec
compute_cluster_table_for_spec <- function(
  img_obj,
  definition,
  contrasts = NULL,
  nclusters = Inf,
  min_clust_size = 1L,
  nn = 3L,
  sided = "bisided",
  atlas_info = NULL,
  subpeaks = FALSE,
  min_peak_dist = 12,
  max_subpeaks = 3L,
  midline_tol = 4,
  overlap_top_n = 3L,
  min_overlap_pct = 5,
  source_label = NULL
) {
  has_atlas <- !is.null(atlas_info)
  include_source <- !is.null(source_label)

  evaluated <- evaluate_definition_3d(img_obj, definition, contrasts = contrasts)
  contrast_values <- evaluated$values
  masked_vol <- evaluated$mask
  reference_image <- evaluated$reference_image

  if (identical(sided, "bisided")) {
    cluster_info <- find_bisided_3d_clusters(
      masked_vol, contrast_values, min_size = min_clust_size, nn = nn,
      return_labels = TRUE, zero_tol = img_obj$zero_tol
    )
  } else {
    cluster_info <- find_3d_clusters(
      masked_vol, min_size = min_clust_size, nn = nn, return_labels = TRUE
    )
    cluster_info$side <- rep("two_sided", nrow(cluster_info))
  }

  labeled_volume <- attr(cluster_info, "labeled_volume")
  if (nrow(cluster_info) == 0L || is.null(labeled_volume)) {
    return(list(
      clusters = empty_cluster_table(has_atlas = has_atlas, subpeaks = subpeaks, include_source = include_source),
      overlap = empty_overlap_table(include_source = include_source)
    ))
  }

  # Sort clusters by descending size (breaking ties deterministically by cluster_id)
  cluster_info <- cluster_info[order(-cluster_info$size, cluster_info$cluster_id), , drop = FALSE]
  if (is.finite(nclusters) && nrow(cluster_info) > nclusters) {
    cluster_info <- cluster_info[seq_len(as.integer(nclusters)), , drop = FALSE]
  }
  cluster_info$cluster_index <- seq_len(nrow(cluster_info))

  nii_head <- img_obj$get_headers(img_names = reference_image, drop = TRUE)
  xform_mat <- RNifti::xform(nii_head)
  xform_code <- attr(xform_mat, "code") %||% 0L
  voxel_vol_mm3 <- abs(det(xform_mat[1:3, 1:3, drop = FALSE]))

  com_voxels <- as.matrix(cluster_info[, c("com_i", "com_j", "com_k"), drop = FALSE])
  com_world <- RNifti::voxelToWorld(com_voxels, nii_head)
  if (is.null(dim(com_world))) {
    com_world <- matrix(com_world, ncol = 3L, byrow = TRUE)
  }

  vol_dims <- dim(labeled_volume)
  keep_ids <- cluster_info$cluster_id
  in_selected <- which(labeled_volume %in% keep_ids)
  voxels_by_id <- split(in_selected, factor(labeled_volume[in_selected], levels = keep_ids))

  row_list <- vector("list", nrow(cluster_info))
  overlap_list <- vector("list", nrow(cluster_info))

  for (ii in seq_len(nrow(cluster_info))) {
    vox_idx <- voxels_by_id[[ii]]
    cl_size <- as.integer(cluster_info$size[ii])
    cl_side <- as.character(cluster_info$side[ii])
    cl_idx <- as.integer(cluster_info$cluster_index[ii])

    peaks_df <- find_cluster_peaks(
      vox_idx = vox_idx,
      dims = vol_dims,
      values = contrast_values,
      header = nii_head,
      subpeaks = subpeaks,
      min_peak_dist = min_peak_dist,
      max_subpeaks = max_subpeaks
    )

    cl_ijk <- arrayInd(vox_idx, vol_dims)
    cl_xyz <- RNifti::voxelToWorld(cl_ijk, nii_head)
    if (is.null(dim(cl_xyz))) {
      cl_xyz <- matrix(cl_xyz, ncol = 3L, byrow = TRUE)
    }
    cl_x <- as.numeric(cl_xyz[, 1L])

    hemis <- vapply(seq_len(nrow(peaks_df)), function(r) {
      infer_hemisphere(
        peak_x = peaks_df$peak_x[r],
        cluster_x = if (isTRUE(peaks_df$is_subpeak[r])) NULL else cl_x,
        xform_code = xform_code,
        midline_tol = midline_tol,
        is_subpeak = peaks_df$is_subpeak[r]
      )
    }, character(1L))

    n_rows <- nrow(peaks_df)
    is_main <- !peaks_df$is_subpeak

    cols <- list(
      cluster_index = rep(cl_idx, n_rows)
    )
    if (isTRUE(subpeaks)) {
      cols$is_subpeak <- peaks_df$is_subpeak
    }
    cols <- c(cols, list(
      side = rep(cl_side, n_rows),
      hemisphere = hemis,
      voxels = ifelse(is_main, cl_size, NA_integer_),
      volume_mm3 = ifelse(is_main, cl_size * voxel_vol_mm3, NA_real_),
      peak_value = peaks_df$peak_value,
      mean_value = ifelse(is_main, mean(as.numeric(contrast_values[vox_idx])), NA_real_),
      peak_x = peaks_df$peak_x,
      peak_y = peaks_df$peak_y,
      peak_z = peaks_df$peak_z,
      com_x = ifelse(is_main, as.numeric(com_world[ii, 1L]), NA_real_),
      com_y = ifelse(is_main, as.numeric(com_world[ii, 2L]), NA_real_),
      com_z = ifelse(is_main, as.numeric(com_world[ii, 3L]), NA_real_),
      peak_i = peaks_df$peak_i,
      peak_j = peaks_df$peak_j,
      peak_k = peaks_df$peak_k
    ))

    if (has_atlas) {
      peak_labs <- atlas_info$mapped_labels[peaks_df$vox_idx]
      cl_labs <- atlas_info$mapped_labels[vox_idx]
      non_na_labs <- cl_labs[!is.na(cl_labs)]

      if (length(non_na_labs) > 0L) {
        tab <- table(non_na_labs)
        lab_names <- names(tab)
        lab_counts <- as.integer(tab)
        ord <- order(-lab_counts, lab_names)
        lab_names <- lab_names[ord]
        lab_counts <- lab_counts[ord]
        pct_cluster <- 100 * lab_counts / cl_size
        pct_parcel <- 100 * lab_counts / atlas_info$parcel_totals[lab_names]

        ov_df <- tibble::tibble(
          cluster_index = rep(cl_idx, length(lab_names)),
          side = rep(cl_side, length(lab_names)),
          label = lab_names,
          voxels = lab_counts,
          pct_cluster = as.numeric(pct_cluster),
          pct_parcel = as.numeric(pct_parcel)
        )
        if (include_source) ov_df$cluster_source <- rep(source_label, nrow(ov_df))
        overlap_list[[ii]] <- ov_df

        keep_ov <- which(pct_cluster >= min_overlap_pct)
        if (length(keep_ov) > 0L) {
          keep_ov <- keep_ov[seq_len(min(length(keep_ov), overlap_top_n))]
          ov_str <- paste(sprintf("%s (%.1f%%)", lab_names[keep_ov], pct_cluster[keep_ov]), collapse = ", ")
        } else {
          ov_str <- NA_character_
        }
      } else {
        ov_str <- NA_character_
        overlap_list[[ii]] <- NULL
      }

      cols$peak_label <- as.character(peak_labs)
      cols$atlas_overlap <- ifelse(is_main, ov_str, NA_character_)
    }

    if (include_source) {
      cols$cluster_source <- rep(source_label, n_rows)
    }

    row_list[[ii]] <- tibble::as_tibble(cols)
  }

  clusters_tbl <- dplyr::bind_rows(row_list)
  class(clusters_tbl) <- c("ggbrain_cluster_table", class(clusters_tbl))

  non_null_ov <- Filter(Negate(is.null), overlap_list)
  overlap_tbl <- if (length(non_null_ov) > 0L) {
    dplyr::bind_rows(non_null_ov)
  } else {
    empty_overlap_table(include_source = include_source)
  }

  list(clusters = clusters_tbl, overlap = overlap_tbl, xform_code = xform_code)
}

# Internal helper: build a concise APA-style footnote summarizing clustering rules
build_cluster_table_note <- function(specs, xform_codes, atlas = NULL, subpeaks = FALSE, min_peak_dist = 12) {
  nn_vals <- unique(vapply(specs, function(s) as.integer(s$nn), integer(1L)))
  sided_vals <- unique(vapply(specs, function(s) as.character(s$sided), character(1L)))
  min_k_vals <- unique(vapply(specs, function(s) as.integer(s$min_clust_size), integer(1L)))

  nn_desc <- function(n) {
    switch(as.character(n),
      "1" = "6-connected (faces)",
      "2" = "18-connected (faces and edges)",
      "3" = "26-connected (faces, edges, and corners)",
      paste0("nn = ", n)
    )
  }
  sided_desc <- function(s) {
    if (identical(s, "bisided")) "bisided (positive and negative voxels clustered separately)" else "two-sided"
  }

  parts <- character(0)
  if (length(nn_vals) == 1L && length(sided_vals) == 1L && length(min_k_vals) == 1L) {
    parts <- c(parts, sprintf(
      "Clusters were defined with %s connectivity, %s clustering, and minimum extent k >= %d voxels.",
      nn_desc(nn_vals), sided_desc(sided_vals), min_k_vals
    ))
  } else {
    parts <- c(parts, "Clusters were defined via 3D connected-component labeling.")
  }

  valid_codes <- unique(xform_codes[!is.na(xform_codes) & xform_codes > 0L])
  coord_label <- if (length(valid_codes) == 1L && valid_codes == 4L) {
    "MNI152 world space (mm; RAS+)"
  } else if (length(valid_codes) == 1L && valid_codes == 3L) {
    "Talairach world space (mm; RAS+)"
  } else if (length(valid_codes) > 0L) {
    "NIfTI world space (mm; RAS+)"
  } else {
    "voxel-aligned world space (mm)"
  }
  parts <- c(parts, sprintf("Coordinates are reported in %s.", coord_label))

  if (isTRUE(subpeaks)) {
    parts <- c(parts, sprintf(
      "Indented rows show local 26-neighborhood sub-peaks separated by at least %g mm.",
      min_peak_dist
    ))
  }
  if (!is.null(atlas)) {
    parts <- c(parts, sprintf(
      "Anatomical labels and percent cluster overlap are derived from the '%s' atlas.",
      atlas
    ))
  }

  paste(parts, collapse = " ")
}

#' Extract a publication-ready table of 3D clusters and peaks from a ggbrain object
#'
#' @description Computes a tidy table of 3D connected clusters—including voxel counts, physical
#'   volumes (\code{mm^3}), peak and mean statistics, peak and center-of-mass world coordinates,
#'   hemisphere labels, optional distance-separated local sub-peaks, and optional anatomical atlas
#'   labeling/overlap—using the same `+` grammar as [ggbrain()] and [render()].
#'
#' @param x Optional. A `ggb` object (created with [ggbrain()]). If omitted, `cluster_table()` can
#'   be added at the end of a `ggbrain()` `+` pipeline (just like [render()]), including a no-plot
#'   pipeline that omits `slices()` and `geom_brain()`.
#' @param definition Optional character string giving an image or contrast definition to cluster
#'   (e.g., `"stat[abs(stat) > 3]"` or a name created with [define()]). Mutually exclusive with
#'   `layer`. If both `definition` and `layer` are `NULL`, `cluster_table()` inherits any cluster
#'   specifications already attached to `x` via [cluster_slices()] or [geom_brain_clusterized()].
#' @param layer Optional name of a layer in `x` whose definition should be clustered. Mutually
#'   exclusive with `definition`.
#' @param nclusters Optional maximum number of clusters to retain (ranked by descending voxel count).
#'   When inheriting from `cluster_slices()` / `geom_brain_clusterized()`, defaults to the spec's
#'   `nclusters`; otherwise defaults to `Inf` (all surviving clusters).
#' @param min_clust_size Optional minimum cluster size in voxels. Defaults to the inherited spec's
#'   `min_clust_size` when available, or `1L`.
#' @param nn Optional 3D neighborhood connectivity: `1` (6-connected faces), `2` (18-connected
#'   faces/edges), or `3` (26-connected faces/edges/corners). Defaults to the inherited spec's `nn`
#'   when available, or `3L`.
#' @param sided Optional sidedness: `"bisided"` (positive and negative surviving voxels clustered
#'   separately) or `"two_sided"`. Defaults to the inherited spec's `sided` when available, or
#'   `"bisided"`.
#' @param atlas Optional name of an atlas image in `x` (added via [images()]) to annotate peak
#'   regions and cluster percent overlap.
#' @param label_column Optional column name in the label table attached to `atlas` (e.g.,
#'   `"schaefer_region"` or `"network"`). If `NULL` and `atlas` has a label table, uses `"label"`
#'   if present or the first categorical column.
#' @param subpeaks Logical. If `TRUE`, report distance-separated local maxima (sub-peaks) within
#'   each cluster in addition to the primary peak. Default: `FALSE`.
#' @param min_peak_dist Minimum Euclidean distance (in mm) separating local sub-peaks within the
#'   same cluster (following SPM/FSL conventions). Default: `12`.
#' @param max_subpeaks Maximum number of sub-peaks to report per cluster when `subpeaks = TRUE`.
#'   Default: `3L`.
#' @param midline_tol Distance from `x = 0` (in mm) treated as `"Midline"` when inferring
#'   hemisphere from NIfTI RAS+ world coordinates. Default: `4`.
#' @param overlap_top_n Maximum number of overlapping atlas regions to summarize in the
#'   `atlas_overlap` column. Default: `3L`.
#' @param min_overlap_pct Minimum percentage of a cluster's voxels required for an atlas region to
#'   appear in the `atlas_overlap` summary string. Default: `5`.
#' @param return_overlap Logical. If `TRUE` (and `atlas` is supplied), return a list with elements
#'   `clusters` (the `ggbrain_cluster_table`) and `overlap` (the full cluster-by-region overlap
#'   tibble including `pct_cluster` and `pct_parcel`). Default: `FALSE`.
#'
#' @details
#' `cluster_table()` supports the same two calling styles as [render()]:
#' \enumerate{
#'   \item **In a `+` chain** (plot or no-plot): omit `x` and append `+ cluster_table(...)` to a
#'     [ggbrain()] specification. Because no `slices()` or `geom_brain()` layers are required,
#'     you can compute tables directly from `ggbrain() + images(...) + define(...) + cluster_table(...)`.
#'   \item **On an existing `ggb` object**: pass `brain` as `cluster_table(brain, ...)` to extract a
#'     table guaranteed to match the clustering parameters of a rendered figure.
#' }
#'
#' Hemisphere labels (`"L"`, `"R"`, `"Midline"`, and `"Bilateral"` for primary clusters with at
#' least 25% of voxels in each hemisphere outside `midline_tol`) are inferred from NIfTI RAS+ world
#' `x` coordinates whenever the image has a valid spatial transform (`sform` or `qform` code > 0);
#' otherwise `hemisphere` is `NA`.
#'
#' Pipe the result into [format_cluster_table()] to produce a publication-formatted `tibble` or
#' APA-style `flextable` (via `output = "flextable"`), or export directly to `.docx`, `.html`,
#' or `.csv` with [save_cluster_table()]. An automatically generated footnote describing the
#' clustering parameters is stored in `attr(tbl, "table_note")`.
#'
#' @return A `tibble` of class `ggbrain_cluster_table` (or, when `return_overlap = TRUE`, a named
#'   list with `clusters` and `overlap` tibbles).
#'
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#' pe <- system.file("extdata", "pe_ptfce_fwep_0.05_2mm.nii.gz", package = "ggbrain")
#' atlas_file <- system.file("extdata", "Schaefer_200_7networks_2009c_2mm.nii.gz", package = "ggbrain")
#' atlas_csv <- system.file("extdata", "Schaefer_200_7networks_labels.csv", package = "ggbrain")
#' atlas_labs <- read.csv(atlas_csv)
#' atlas_labs$value <- atlas_labs$roi_num
#'
#' # 1. No-plot workflow using the same ggbrain + grammar (with atlas overlap and sub-peaks)
#' tbl <- ggbrain() +
#'   images(c(underlay = t1, pe = pe, atlas = atlas_file), labels = list(atlas = atlas_labs)) +
#'   define(active := pe[abs(pe) > 3]) +
#'   cluster_table(
#'     definition = "active",
#'     min_clust_size = 40,
#'     atlas = "atlas",
#'     label_column = "schaefer_region",
#'     subpeaks = TRUE,
#'     min_peak_dist = 16
#'   )
#'
#' # 2. Format cleanly for publication (tibble ready for knitr::kable, gt, or flextable)
#' format_cluster_table(tbl, stat_name = "z", coord_digits = 0)
#'
#' # 3. Build an APA-style booktabs flextable and export to Word (.docx)
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   ft <- format_cluster_table(tbl, stat_name = "z", coord_digits = 0, output = "flextable")
#'   if (requireNamespace("officer", quietly = TRUE)) {
#'     out_docx <- tempfile(fileext = ".docx")
#'     save_cluster_table(
#'       tbl,
#'       path = out_docx,
#'       title = "Table 1. Reward Prediction Error Activation Clusters",
#'       stat_name = "z",
#'       coord_digits = 0
#'     )
#'     unlink(out_docx)
#'   }
#' }
#'
#' @export
cluster_table <- function(
  x,
  definition = NULL,
  layer = NULL,
  nclusters = NULL,
  min_clust_size = NULL,
  nn = NULL,
  sided = NULL,
  atlas = NULL,
  label_column = NULL,
  subpeaks = FALSE,
  min_peak_dist = 12,
  max_subpeaks = 3L,
  midline_tol = 4,
  overlap_top_n = 3L,
  min_overlap_pct = 5,
  return_overlap = FALSE
) {
  if (missing(x)) {
    ret <- ggb$new(action = "cluster_table")
    ret$ggb_cluster_table_args <- list(
      definition = definition,
      layer = layer,
      nclusters = nclusters,
      min_clust_size = min_clust_size,
      nn = nn,
      sided = sided,
      atlas = atlas,
      label_column = label_column,
      subpeaks = subpeaks,
      min_peak_dist = min_peak_dist,
      max_subpeaks = max_subpeaks,
      midline_tol = midline_tol,
      overlap_top_n = overlap_top_n,
      min_overlap_pct = min_overlap_pct,
      return_overlap = return_overlap
    )
    return(ret)
  }

  if (!inherits(x, "ggb")) {
    stop("x must be a ggbrain ('ggb') object. Build one with ggbrain() + images(...) + cluster_table(...).")
  }

  if (!is.null(layer) && !is.null(definition)) {
    stop("Specify either 'layer' or 'definition', not both.")
  }
  checkmate::assert_string(definition, null.ok = TRUE)
  checkmate::assert_string(layer, null.ok = TRUE)
  if (!is.null(nclusters)) {
    if (!is.numeric(nclusters) || length(nclusters) != 1L || is.na(nclusters) || nclusters < 1) {
      stop("nclusters must be a positive integer or Inf.")
    }
    if (is.finite(nclusters)) checkmate::assert_count(nclusters, positive = TRUE)
  }
  checkmate::assert_count(min_clust_size, positive = TRUE, null.ok = TRUE)
  if (!is.null(nn)) checkmate::assert_choice(nn, c(1L, 2L, 3L))
  if (!is.null(sided)) sided <- normalize_cluster_sided(sided)
  checkmate::assert_string(atlas, null.ok = TRUE)
  checkmate::assert_string(label_column, null.ok = TRUE)
  checkmate::assert_flag(subpeaks)
  checkmate::assert_number(min_peak_dist, lower = 0, finite = TRUE)
  checkmate::assert_count(max_subpeaks)
  checkmate::assert_number(midline_tol, lower = 0, finite = TRUE)
  checkmate::assert_count(overlap_top_n, positive = TRUE)
  checkmate::assert_number(min_overlap_pct, lower = 0, upper = 100)
  checkmate::assert_flag(return_overlap)
  if (isTRUE(return_overlap) && is.null(atlas)) {
    stop("return_overlap = TRUE requires specifying an 'atlas' image name.")
  }

  if (is.null(x$ggb_images) || length(x$ggb_images$get_image_names()) == 0L) {
    stop("No images found in the ggbrain object. Add images with + images(...).")
  }

  img <- x$ggb_images$clone(deep = TRUE)
  if (!is.null(x$ggb_image_labels)) {
    do.call(img$add_labels, x$ggb_image_labels)
  }

  atlas_info <- if (!is.null(atlas)) {
    prepare_atlas_lookup(img, atlas = atlas, label_column = label_column)
  } else {
    NULL
  }

  resolve_layer_def <- function(layer_name) {
    layers <- x$ggb_layers
    if (is.null(layers) || length(layers) == 0L) {
      stop(glue::glue("Layer '{layer_name}' requested, but no layers have been added to the ggbrain object."))
    }
    layer_names <- vapply(layers, function(l) l$name, character(1L))
    match_idx <- which(layer_names == layer_name)
    if (length(match_idx) == 0L) {
      stop(glue::glue(
        "Layer '{layer_name}' not found. Available layers: {paste(layer_names, collapse = ', ')}"
      ))
    }
    layers[[match_idx[1L]]]$definition
  }

  # Build list of specs to evaluate: explicit definition/layer OR inherited from ggb_cluster_slices
  specs_to_run <- list()
  if (!is.null(definition) || !is.null(layer)) {
    def_str <- if (!is.null(layer)) resolve_layer_def(layer) else definition
    specs_to_run[[1L]] <- list(
      definition = def_str,
      nclusters = nclusters %||% Inf,
      min_clust_size = min_clust_size %||% 1L,
      nn = nn %||% 3L,
      sided = sided %||% "bisided",
      source_label = NULL
    )
  } else if (!is.null(x$ggb_cluster_slices) && length(x$ggb_cluster_slices) > 0L) {
    multi_specs <- length(x$ggb_cluster_slices) > 1L
    specs_to_run <- lapply(x$ggb_cluster_slices, function(sp) {
      def_str <- if (!is.null(sp$layer)) resolve_layer_def(sp$layer) else sp$definition
      src_lbl <- if (multi_specs) (sp$cluster_layer_name %||% sp$layer %||% sp$definition) else NULL
      list(
        definition = def_str,
        nclusters = nclusters %||% sp$nclusters %||% Inf,
        min_clust_size = min_clust_size %||% sp$min_clust_size %||% 1L,
        nn = nn %||% sp$nn %||% 3L,
        sided = sided %||% sp$sided %||% "bisided",
        source_label = src_lbl
      )
    })
  } else {
    stop(
      "No cluster specification found in the ggbrain object. ",
      "Supply 'definition' or 'layer', or add cluster_slices() / geom_brain_clusterized() first."
    )
  }

  results <- lapply(specs_to_run, function(sp) {
    compute_cluster_table_for_spec(
      img_obj = img,
      definition = sp$definition,
      contrasts = x$ggb_contrasts,
      nclusters = sp$nclusters,
      min_clust_size = sp$min_clust_size,
      nn = sp$nn,
      sided = sp$sided,
      atlas_info = atlas_info,
      subpeaks = subpeaks,
      min_peak_dist = min_peak_dist,
      max_subpeaks = max_subpeaks,
      midline_tol = midline_tol,
      overlap_top_n = overlap_top_n,
      min_overlap_pct = min_overlap_pct,
      source_label = sp$source_label
    )
  })

  clusters_tbl <- dplyr::bind_rows(lapply(results, `[[`, "clusters"))
  class(clusters_tbl) <- c("ggbrain_cluster_table", setdiff(class(clusters_tbl), "ggbrain_cluster_table"))
  xform_codes <- vapply(results, function(r) as.integer(r$xform_code %||% 0L), integer(1L))
  attr(clusters_tbl, "table_note") <- build_cluster_table_note(
    specs = specs_to_run,
    xform_codes = xform_codes,
    atlas = atlas,
    subpeaks = subpeaks,
    min_peak_dist = min_peak_dist
  )
  overlap_tbl <- dplyr::bind_rows(lapply(results, `[[`, "overlap"))

  if (isTRUE(return_overlap)) {
    list(clusters = clusters_tbl, overlap = overlap_tbl)
  } else {
    clusters_tbl
  }
}

# Internal helper: construct an APA/booktabs flextable from a formatted cluster table
build_cluster_flextable <- function(out, coords = "peak", stat_name = "Peak",
                                    note = NULL, font_size = 9, footer_size = 8) {
  if (!requireNamespace("flextable", quietly = TRUE)) {
    stop("Install 'flextable', or use output = 'tibble' for a plain tibble.", call. = FALSE)
  }

  col_names <- names(out)
  ft <- flextable::flextable(out)

  header_labels <- list()
  if ("Volume (mm^3)" %in% col_names) {
    header_labels[["Volume (mm^3)"]] <- "Volume (mm\u00b3)"
  }

  # Add coordinate spanner header row (Peak (mm) / CoM (mm)) when coordinate triples exist
  has_spanner <- FALSE
  if (coords == "both" &&
      all(c("Peak x", "Peak y", "Peak z", "CoM x", "CoM y", "CoM z") %in% col_names)) {
    header_labels[["Peak x"]] <- "x"
    header_labels[["Peak y"]] <- "y"
    header_labels[["Peak z"]] <- "z"
    header_labels[["CoM x"]] <- "x"
    header_labels[["CoM y"]] <- "y"
    header_labels[["CoM z"]] <- "z"
    span_vals <- character(0)
    span_widths <- integer(0)
    ii <- 1L
    while (ii <= length(col_names)) {
      if (ii + 2L <= length(col_names) && identical(col_names[ii:(ii + 2L)], c("Peak x", "Peak y", "Peak z"))) {
        span_vals <- c(span_vals, "Peak (mm)")
        span_widths <- c(span_widths, 3L)
        ii <- ii + 3L
      } else if (ii + 2L <= length(col_names) && identical(col_names[ii:(ii + 2L)], c("CoM x", "CoM y", "CoM z"))) {
        span_vals <- c(span_vals, "CoM (mm)")
        span_widths <- c(span_widths, 3L)
        ii <- ii + 3L
      } else {
        span_vals <- c(span_vals, "")
        span_widths <- c(span_widths, 1L)
        ii <- ii + 1L
      }
    }
    has_spanner <- TRUE
  } else if (coords %in% c("peak", "com") && all(c("x", "y", "z") %in% col_names)) {
    span_label <- if (coords == "peak") "Peak (mm)" else "CoM (mm)"
    span_vals <- character(0)
    span_widths <- integer(0)
    ii <- 1L
    while (ii <= length(col_names)) {
      if (ii + 2L <= length(col_names) && identical(col_names[ii:(ii + 2L)], c("x", "y", "z"))) {
        span_vals <- c(span_vals, span_label)
        span_widths <- c(span_widths, 3L)
        ii <- ii + 3L
      } else {
        span_vals <- c(span_vals, "")
        span_widths <- c(span_widths, 1L)
        ii <- ii + 1L
      }
    }
    has_spanner <- TRUE
  }

  if (length(header_labels) > 0L) {
    ft <- do.call(flextable::set_header_labels, c(list(x = ft), header_labels))
  }
  if (isTRUE(has_spanner)) {
    ft <- flextable::add_header_row(ft, values = span_vals, colwidths = span_widths, top = TRUE)
  }

  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::bold(ft, part = "header")

  numeric_cols <- intersect(
    c("k", "Volume (mm^3)", "x", "y", "z", "Peak x", "Peak y", "Peak z", "CoM x", "CoM y", "CoM z", stat_name, "Mean"),
    col_names
  )
  if (length(numeric_cols) > 0L) {
    ft <- flextable::align(ft, j = numeric_cols, align = "right", part = "all")
  }
  center_cols <- intersect(c("Cluster", "Hemi"), col_names)
  if (length(center_cols) > 0L) {
    ft <- flextable::align(ft, j = center_cols, align = "center", part = "all")
  }
  if (isTRUE(has_spanner)) {
    ft <- flextable::align(ft, i = 1L, align = "center", part = "header")
  }

  ft <- flextable::fontsize(ft, size = font_size, part = "all")
  ft <- flextable::autofit(ft)

  if (!is.null(note) && nzchar(note)) {
    ft <- flextable::add_footer_lines(ft, values = paste0("Note. ", note))
    ft <- flextable::fontsize(ft, size = footer_size, part = "footer")
  }

  ft
}

#' Format a cluster table for publication
#'
#' @description Converts the tidy output of [cluster_table()] into either a clean,
#'   publication-ready `tibble` (default, ready to pipe into `knitr::kable()` or `gt::gt()`) or an
#'   APA/booktabs `flextable` (`output = "flextable"`, with coordinate spanner headers,
#'   right-aligned numeric columns, and a `Note.` footer) suitable for Word `.docx` or HTML export
#'   via [save_cluster_table()].
#'
#' @param x A `ggbrain_cluster_table` returned by [cluster_table()], the list returned by
#'   `cluster_table(..., return_overlap = TRUE)`, or an already-formatted
#'   `ggbrain_formatted_cluster_table` tibble.
#' @param coords Which coordinates to include: `"peak"` (default), `"com"` (center of mass), or
#'   `"both"`.
#' @param digits Number of decimal places for statistic columns (`peak_value`, `mean_value`).
#'   Default: `2L`.
#' @param coord_digits Number of decimal places for world coordinate columns (`x`, `y`, `z`).
#'   Default: `1L`.
#' @param stat_name Display label for the peak statistic column (e.g., `"t"`, `"z"`, or `"Peak"`).
#'   Default: `"Peak"`.
#' @param include_volume Logical; whether to include physical volume (`Volume (mm^3)`). Default: `TRUE`.
#' @param include_mean Logical; whether to include cluster mean statistic (`Mean`). Default: `FALSE`.
#' @param include_side Logical or `NULL`. If `NULL` (default), includes a `Side` column when both
#'   positive and negative clusters are present.
#' @param subpeak_indent Character string prepended to `Region` labels on sub-peak rows.
#'   Default: `"  "`.
#' @param output Output object format: `"tibble"` (default) or `"flextable"` (requires the
#'   optional `flextable` package).
#' @param note Optional footnote text stored in `attr(out, "table_note")` (for `"tibble"`) and
#'   rendered as a `"Note. ..."` footer line (for `"flextable"`). If `NULL` (default), inherits
#'   the auto-generated `table_note` attribute from [cluster_table()]. Pass `""` to omit the note.
#' @param font_size Font size (in points) for table header and body when `output = "flextable"`.
#'   Default: `9`.
#' @param footer_size Font size (in points) for the footer note when `output = "flextable"`.
#'   Default: `8`.
#'
#' @return A `tibble` (class `ggbrain_formatted_cluster_table`) when `output = "tibble"`, or a
#'   `flextable` object when `output = "flextable"`.
#'
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#' pe <- system.file("extdata", "pe_ptfce_fwep_0.05_2mm.nii.gz", package = "ggbrain")
#'
#' tbl <- ggbrain() +
#'   images(c(underlay = t1, pe = pe)) +
#'   cluster_table(definition = "pe[abs(pe) > 3]", min_clust_size = 40, subpeaks = TRUE)
#'
#' # Plain formatted tibble (e.g., for knitr::kable or gt)
#' format_cluster_table(tbl, stat_name = "z", coord_digits = 0)
#'
#' # APA-style booktabs flextable (optional flextable package)
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   ft <- format_cluster_table(tbl, stat_name = "z", coord_digits = 0, output = "flextable")
#' }
#'
#' @export
format_cluster_table <- function(
  x,
  coords = c("peak", "com", "both"),
  digits = 2L,
  coord_digits = 1L,
  stat_name = "Peak",
  include_volume = TRUE,
  include_mean = FALSE,
  include_side = NULL,
  subpeak_indent = "  ",
  output = c("tibble", "flextable"),
  note = NULL,
  font_size = 9,
  footer_size = 8
) {
  output <- match.arg(output)
  checkmate::assert_string(note, null.ok = TRUE)
  checkmate::assert_number(font_size, lower = 1, finite = TRUE)
  checkmate::assert_number(footer_size, lower = 1, finite = TRUE)

  # Allow converting an already-formatted cluster table directly into a flextable
  if (inherits(x, "ggbrain_formatted_cluster_table")) {
    final_note <- if (!is.null(note)) note else attr(x, "table_note")
    if (identical(output, "tibble")) {
      attr(x, "table_note") <- final_note
      return(x)
    }
    return(build_cluster_flextable(
      out = x,
      coords = attr(x, "coord_mode") %||% "peak",
      stat_name = attr(x, "stat_name") %||% stat_name,
      note = final_note,
      font_size = font_size,
      footer_size = footer_size
    ))
  }

  if (is.list(x) && !is.data.frame(x) && "clusters" %in% names(x)) {
    x <- x$clusters
  }
  checkmate::assert_data_frame(x)
  required <- c("cluster_index", "voxels", "peak_value", "peak_x", "peak_y", "peak_z")
  checkmate::assert_subset(required, names(x))
  coords <- match.arg(coords)
  checkmate::assert_count(digits)
  checkmate::assert_count(coord_digits)
  checkmate::assert_string(stat_name, min.chars = 1L)
  checkmate::assert_flag(include_volume)
  checkmate::assert_flag(include_mean)
  checkmate::assert_flag(include_side, null.ok = TRUE)
  checkmate::assert_string(subpeak_indent)

  final_note <- if (!is.null(note)) note else attr(x, "table_note")

  fmt_num <- function(v, d) {
    res <- rep("", length(v))
    ok <- !is.na(v)
    if (any(ok)) res[ok] <- formatC(round(v[ok], d), format = "f", digits = d)
    res
  }
  fmt_int <- function(v) {
    res <- rep("", length(v))
    ok <- !is.na(v)
    if (any(ok)) res[ok] <- as.character(as.integer(v[ok]))
    res
  }
  blank_if <- function(vals, mask) {
    res <- as.character(vals)
    res[is.na(res) | mask] <- ""
    res
  }

  n <- nrow(x)
  is_sub <- if ("is_subpeak" %in% names(x)) !is.na(x$is_subpeak) & x$is_subpeak else rep(FALSE, n)

  out <- list()
  if ("cluster_source" %in% names(x)) {
    out[["Source"]] <- blank_if(x$cluster_source, is_sub)
  }
  out[["Cluster"]] <- blank_if(x$cluster_index, is_sub)

  if ("peak_label" %in% names(x)) {
    reg <- blank_if(x$peak_label, rep(FALSE, n))
    indent_rows <- is_sub & nzchar(reg)
    if (any(indent_rows)) reg[indent_rows] <- paste0(subpeak_indent, reg[indent_rows])
    out[["Region"]] <- reg
  }

  if ("hemisphere" %in% names(x) && !all(is.na(x$hemisphere))) {
    out[["Hemi"]] <- blank_if(x$hemisphere, rep(FALSE, n))
  }

  show_side <- if (!is.null(include_side)) {
    include_side
  } else {
    "side" %in% names(x) && length(unique(x$side[!is.na(x$side)])) > 1L
  }
  if (isTRUE(show_side) && "side" %in% names(x)) {
    out[["Side"]] <- blank_if(x$side, is_sub)
  }

  out[["k"]] <- blank_if(fmt_int(x$voxels), is_sub)
  if (isTRUE(include_volume) && "volume_mm3" %in% names(x)) {
    out[["Volume (mm^3)"]] <- blank_if(fmt_num(x$volume_mm3, 0L), is_sub)
  }

  if (coords %in% c("peak", "both")) {
    prefix <- if (coords == "both") "Peak " else ""
    out[[paste0(prefix, "x")]] <- fmt_num(x$peak_x, coord_digits)
    out[[paste0(prefix, "y")]] <- fmt_num(x$peak_y, coord_digits)
    out[[paste0(prefix, "z")]] <- fmt_num(x$peak_z, coord_digits)
  }
  if (coords %in% c("com", "both") && all(c("com_x", "com_y", "com_z") %in% names(x))) {
    prefix <- if (coords == "both") "CoM " else ""
    out[[paste0(prefix, "x")]] <- blank_if(fmt_num(x$com_x, coord_digits), is_sub)
    out[[paste0(prefix, "y")]] <- blank_if(fmt_num(x$com_y, coord_digits), is_sub)
    out[[paste0(prefix, "z")]] <- blank_if(fmt_num(x$com_z, coord_digits), is_sub)
  }

  out[[stat_name]] <- fmt_num(x$peak_value, digits)
  if (isTRUE(include_mean) && "mean_value" %in% names(x)) {
    out[["Mean"]] <- blank_if(fmt_num(x$mean_value, digits), is_sub)
  }

  if ("atlas_overlap" %in% names(x)) {
    out[["Atlas Overlap"]] <- blank_if(x$atlas_overlap, is_sub)
  }

  res <- tibble::as_tibble(out)
  class(res) <- c("ggbrain_formatted_cluster_table", class(res))
  attr(res, "table_note") <- final_note
  attr(res, "coord_mode") <- coords
  attr(res, "stat_name") <- stat_name

  if (identical(output, "flextable")) {
    return(build_cluster_flextable(
      out = res,
      coords = coords,
      stat_name = stat_name,
      note = final_note,
      font_size = font_size,
      footer_size = footer_size
    ))
  }

  res
}

#' Save a publication cluster table to Word (.docx), HTML, or CSV
#'
#' @description Exports a cluster table (from [cluster_table()] or [format_cluster_table()]) to
#'   a `.docx` Word document (using `officer` and `flextable`), `.html` file (using `flextable`),
#'   or `.csv` spreadsheet.
#'
#' @param x A `ggbrain_cluster_table` (from [cluster_table()]), a `list(clusters = ..., overlap = ...)`
#'   (from `cluster_table(..., return_overlap = TRUE)`), a formatted `data.frame`/`tibble` (from
#'   [format_cluster_table()]), or a `flextable` object.
#' @param path Output file path with extension `.docx`, `.html`/`.htm`, or `.csv`. Parent
#'   directories are created automatically if needed.
#' @param title Optional heading added above the table in Word (`.docx`) files.
#' @param ... Additional formatting arguments passed to [format_cluster_table()] (e.g.,
#'   `stat_name = "z"`, `digits = 2`, `coord_digits = 0`, `coords = "peak"`, `note = "..."`).
#'   Ignored when `x` is already a `flextable`.
#'
#' @details
#' Word (`.docx`) export requires the optional `officer` and `flextable` packages; HTML export
#' requires `flextable`; CSV export uses base R `utils::write.csv()` with no additional packages.
#'
#' @return Invisibly returns the normalized path to the written file.
#'
#' @examples
#' t1 <- system.file("extdata", "mni_template_2009c_2mm.nii.gz", package = "ggbrain")
#' pe <- system.file("extdata", "pe_ptfce_fwep_0.05_2mm.nii.gz", package = "ggbrain")
#'
#' tbl <- ggbrain() +
#'   images(c(underlay = t1, pe = pe)) +
#'   cluster_table(definition = "pe[abs(pe) > 3]", min_clust_size = 40)
#'
#' # Always available: CSV export
#' out_csv <- tempfile(fileext = ".csv")
#' save_cluster_table(tbl, out_csv, stat_name = "z", coord_digits = 0)
#' unlink(out_csv)
#'
#' # Word DOCX export (requires optional officer and flextable packages)
#' if (requireNamespace("flextable", quietly = TRUE) &&
#'     requireNamespace("officer", quietly = TRUE)) {
#'   out_docx <- tempfile(fileext = ".docx")
#'   save_cluster_table(
#'     tbl,
#'     path = out_docx,
#'     title = "Table 1. Significant Activation Clusters",
#'     stat_name = "z",
#'     coord_digits = 0
#'   )
#'   unlink(out_docx)
#' }
#'
#' @export
save_cluster_table <- function(x, path, title = NULL, ...) {
  checkmate::assert_string(path, min.chars = 1L)
  checkmate::assert_string(title, null.ok = TRUE)

  bn <- basename(path)
  extension <- if (grepl("\\.", bn)) tolower(sub("^.*\\.", "", bn)) else ""
  if (!extension %in% c("csv", "docx", "html", "htm")) {
    stop("Table extension must be csv, docx, or html.", call. = FALSE)
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  if (extension == "csv") {
    if (inherits(x, "flextable")) {
      stop("Pass a cluster_table() or format_cluster_table() data.frame for CSV export.", call. = FALSE)
    }
    data <- if (inherits(x, "ggbrain_formatted_cluster_table")) {
      x
    } else if (inherits(x, "ggbrain_cluster_table") ||
               (is.list(x) && !is.data.frame(x) && "clusters" %in% names(x))) {
      format_cluster_table(x, ..., output = "tibble")
    } else {
      checkmate::assert_data_frame(x)
      x
    }
    utils::write.csv(data, path, row.names = FALSE, na = "")
  } else if (extension == "docx") {
    if (!requireNamespace("officer", quietly = TRUE)) {
      stop("The 'officer' package is required for DOCX output.", call. = FALSE)
    }
    if (!requireNamespace("flextable", quietly = TRUE)) {
      stop("The 'flextable' package is required for DOCX output.", call. = FALSE)
    }
    ft <- if (inherits(x, "flextable")) x else format_cluster_table(x, ..., output = "flextable")
    doc <- officer::read_docx()
    if (!is.null(title)) {
      doc <- officer::body_add_par(doc, title, style = "heading 1")
    }
    doc <- flextable::body_add_flextable(doc, value = ft)
    print(doc, target = path)
  } else if (extension %in% c("html", "htm")) {
    if (!requireNamespace("flextable", quietly = TRUE)) {
      stop("The 'flextable' package is required for HTML output.", call. = FALSE)
    }
    ft <- if (inherits(x, "flextable")) x else format_cluster_table(x, ..., output = "flextable")
    flextable::save_as_html(ft, path = path)
  }

  invisible(normalizePath(path, mustWork = TRUE))
}
