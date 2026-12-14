# Select changed contrasts and their cached dependents, in dependency order.
contrast_updates <- function(cached, requested, image_names, native = character(), stats = character()) {
  changed <- names(requested)[vapply(names(requested), function(nm) {
    nm %in% native || !identical(trimws(requested[[nm]]), trimws(cached[[nm]]))
  }, logical(1))]
  if (!length(changed)) return(list())
  definitions <- as.list(cached)
  definitions[names(requested)] <- requested
  # A symbol can name a contrast directly or one of its joined columns. Prefer
  # the longest matching name so a dotted image name stays intact.
  sources <- union(image_names, names(definitions))
  sources <- sources[order(nchar(sources), decreasing = TRUE)]
  dependencies <- lapply(definitions, function(expr) {
    parsed_raw <- tryCatch(parse(text = expr, keep.source = FALSE), error = function(e) NULL)
    is_single_non_assign <- !is.null(parsed_raw) &&
      length(parsed_raw) == 1L &&
      !(is.call(parsed_raw[[1L]]) && identical(parsed_raw[[1L]][[1L]], as.name("=")))
    # Legacy conjunctions label each clause on the left of an equals sign.
    if (grepl(";", expr, fixed = TRUE) && !is_single_non_assign && !grepl("^\\s*(dplyr::)?case_when\\s*\\(", expr)) {
      expr <- sub("^\\s*[\\w.]+\\s*=(?!=)", "", strsplit(expr, ";", fixed = TRUE)[[1L]], perl = TRUE)
      parsed_raw <- tryCatch(parse(text = expr, keep.source = FALSE), error = function(e) NULL)
    }
    if (is.null(parsed_raw)) {
      stop("Could not parse contrast expression: ", paste(expr, collapse = "; "))
    }
    vars <- all.vars(parsed_raw)
    unique(unlist(lapply(vars, function(v) {
      head(sources[v == sources | startsWith(v, paste0(sources, "."))], 1L)
    }), use.names = FALSE))
  })
  # Overwriting an image with a transformation of itself reads its existing values.
  for (nm in setdiff(names(dependencies), stats)) dependencies[[nm]] <- as.character(setdiff(dependencies[[nm]], nm))
  repeat {
    affected <- names(Filter(function(inputs) any(inputs %in% changed), dependencies))
    expanded <- union(changed, affected)
    if (length(expanded) == length(changed)) break
    changed <- expanded
  }

  ordered <- character()
  while (length(changed)) {
    ready <- changed[vapply(dependencies[changed], function(inputs) !any(inputs %in% changed), logical(1))]
    if (!length(ready)) stop("Circular contrast definitions: ", paste(changed, collapse = ", "))
    ordered <- c(ordered, ready)
    changed <- setdiff(changed, ready)
  }
  definitions[ordered]
}

#' R6 class for managing slice data for ggbrain plots
#' @importFrom dplyr bind_rows full_join group_by across mutate summarize filter reframe
#' @importFrom tidyr pivot_wider pivot_longer unnest
#' @importFrom tibble tibble
#' @importFrom tidyselect matches
#' @importFrom data.table melt rbindlist setDF :=
#' @importFrom checkmate assert_data_frame assert_list assert_integerish assert_subset test_class test_character
#' @importFrom R6 R6Class
#' @importFrom dplyr %>%
#' @author Michael Hallquist
#' @return A \code{ggbrain_slices} R6 class object containing extracted slice data and metadata.
#' @keywords internal
ggbrain_slices <- R6::R6Class(
  classname="ggbrain_slices",
  private = list(
    pvt_slice_index = NULL,
    pvt_coord_input = NULL,
    pvt_coord_label = NULL,
    pvt_plane = NULL,
    pvt_slice_number = NULL,
    pvt_slice_data = list(),
    pvt_slice_matrix = list(),
    pvt_slice_labels = list(),
    pvt_is_contrast = NULL, # denotes whether each layer in slice_data is a contrast or an image
    pvt_layer_names = NULL, # names of layers/images within each slice
    pvt_contrast_definitions = NULL,
    pvt_native_contrasts = character(),
    pvt_orientation_labels = NULL,
    pvt_slice_grid = NULL,

    # helper function to combine slice image and contrast data
    # TODO: sort out how to avoid calculating this twice for labels and numeric values
    get_combined_data = function(slice_indices = NULL, only_labeled=FALSE) {
      if (is.null(slice_indices)) {
        slice_indices <- private$pvt_slice_index
      } else {
        slice_indices <- checkmate::assert_integerish(
          slice_indices, lower = 1, upper = max(private$pvt_slice_index), unique = TRUE, coerce = TRUE
        )
      }

      # calculate overall ranges across slices for unified scales
      img_slice <- private$pvt_slice_data[slice_indices]
      if (isTRUE(only_labeled)) {
        # which layers are labeled
        has_labels <- sapply(private$pvt_slice_data[[1]], function(x) length(attr(x, "label_columns")) > 0L)
        stopifnot(sum(has_labels) > 0L) # would be a problem

        # subset img_slice to only labeled layers
        img_slice <- lapply(img_slice, function(ll) ll[has_labels])
      }

      # ensure that we still have data to return
      if (any(sapply(img_slice, length) == 0L)) return(NULL)

      nslices <- length(img_slice)
      nlayers <- length(img_slice[[1L]]) # assumes, rightly, that all slices have the same layers
      layer_names <- names(img_slice[[1L]])

      img_data <- lapply(seq_len(nlayers), function(ll) {
        label_columns <- attr(img_slice[[1L]][[ll]], "label_columns")
        ll_df <- lapply(img_slice, "[[", ll) %>%
          data.table::rbindlist(idcol="slice_index")

        # if label columns are present, gather them into a single key-value pair
        if (length(label_columns) > 0L) {
          ll_df <- data.table::melt(ll_df, measure.vars=label_columns, variable.name=".label_col", value.name=".label_val")
        }

        ll_df[, layer := layer_names[ll]]
        return(ll_df)
      }) %>%
      data.table::rbindlist(fill=TRUE) %>%
      data.table::setDF()

      return(img_data)
    }
  ),

  # these active bindings create read-only access to class properties
  active = list(
    #' @field slice_index read-only access to the slice_index containing the slice numbers
    slice_index = function(value) {
      if (missing(value)) private$pvt_slice_index
      else stop("Cannot assign slice_index")
    },
    #' @field coord_input the input string used to lookup the slices
    coord_input = function(value) {
      if (missing(value)) private$pvt_coord_input
      else stop("Cannot assign coord_input")
    },
    #' @field coord_label the calculated x, y, or z coordinate of the relevant slice
    coord_label = function(value) {
      if (missing(value)) private$pvt_coord_label
      else stop("Cannot assign coord_label")
    },
    #' @field slice_number the slice number along the relevant axis of the 3D image matrix
    slice_number = function(value) {
      if (missing(value)) private$pvt_slice_number
      else stop("Cannot assign slice_number")
    },
    #' @field slice_data a nested list of data.frames where each element contains all data relevant to
    #'   that slice and the list elements within are each a given image
    slice_data = function(value) {
      if (missing(value)) private$pvt_slice_data
      else stop("Cannot assign slice_data")
    },

    #' @field slice_matrix the slice data in matrix form
    slice_matrix = function(value) {
      if (missing(value)) private$pvt_slice_matrix
      else stop("Cannot assign slice_matrix")
    },

    #' @field slice_labels a data.frame for each slice containing the coordinates of labels available to be drawn
    slice_labels = function(value) {
      if (missing(value)) private$pvt_slice_labels
      else stop("Cannot assign slice_labels")
    },

    #' @field layer_names a character vector of layer names within each slice
    layer_names = function(value) {
      if (missing(value)) private$pvt_layer_names
      else stop("Cannot assign layer_names")
    },
    #' @field orientation_labels axis labels inherited from the source images
    orientation_labels = function(value) {
      if (missing(value)) private$pvt_orientation_labels
      else stop("Cannot assign orientation_labels")
    },
    #' @field slice_grid list mapping display coords back to voxel/world space for each slice
    slice_grid = function(value) {
      if (missing(value)) private$pvt_slice_grid
      else stop("Cannot assign slice_grid")
    }
  ),
  public = list(
    #' @description create a ggbrain_slices object based
    #' @param slice_df a data.frame generated by ggbrain_images$get_slices()
    #' @details If this becomes a user-facing/exported class, we may want a more friendly constructor
    initialize = function(slice_df = NULL) {
      checkmate::assert_data_frame(slice_df)

      # ensure that layers within each slice match
      nm <- lapply(slice_df$slice_data, function(el) names(el))
      all_match <- all(sapply(nm, function(x) identical(x, nm[[1]])))
      if (!all_match) stop("Names of layers in $slice_data are not identical")

      private$pvt_contrast_definitions <- attr(slice_df, "contrast_definitions")
      private$pvt_native_contrasts <- names(private$pvt_contrast_definitions)
      private$pvt_layer_names <- nm[[1]]
      private$pvt_is_contrast <- setNames(nm[[1]] %in% names(private$pvt_contrast_definitions), nm[[1]])

      # empty lists for populating unused fields -- match length of slice_df for consistency
      empty_list <- lapply(seq_len(nrow(slice_df)), function(i) list())

      df_names <- names(slice_df)
      if ("orientation_labels" %in% df_names) {
        orientation_list <- slice_df$orientation_labels
        if (length(orientation_list) > 0) {
          non_null <- which(!vapply(orientation_list, is.null, logical(1)))
          if (length(non_null) > 0) {
            private$pvt_orientation_labels <- orientation_list[[non_null[1]]]
          }
        }
        slice_df$orientation_labels <- NULL
        df_names <- names(slice_df)
      }
      private$pvt_slice_grid <- if ("slice_grid" %in% df_names) slice_df$slice_grid else empty_list
      if ("slice_grid" %in% df_names) {
        slice_df$slice_grid <- NULL
        df_names <- names(slice_df)
      }
      private$pvt_coord_input <- if ("coord_input" %in% df_names) slice_df$coord_input else empty_list
      private$pvt_coord_label <- if ("coord_label" %in% df_names) slice_df$coord_label else empty_list
      private$pvt_plane <- if ("plane" %in% df_names) slice_df$plane else empty_list
      private$pvt_slice_index <- if ("slice_index" %in% df_names) slice_df$slice_index else seq_len(nrow(slice_df))
      private$pvt_slice_number <- if ("slice_number" %in% df_names) slice_df$slice_number else empty_list
      private$pvt_slice_data <- if ("slice_data" %in% df_names) slice_df$slice_data else empty_list
      private$pvt_slice_labels <- if ("slice_labels" %in% df_names) slice_df$slice_labels else empty_list
      private$pvt_slice_matrix <- if ("slice_matrix" %in% df_names) slice_df$slice_matrix else empty_list
    },

    #' @description return the orientation labels inherited from the source ggbrain_images object
    get_orientation_labels = function() {
      private$pvt_orientation_labels
    },

    #' @description Ensure requested label columns exist on slice data (used for inline factor labels)
    #' @param add_labels named list of label columns to add per layer
    ensure_label_columns = function(add_labels = NULL) {
      if (is.null(add_labels)) return(invisible(NULL))
      checkmate::assert_list(add_labels, names = "unique")
      checkmate::assert_subset(names(add_labels), private$pvt_layer_names)
      for (ii in seq_along(private$pvt_slice_data)) {
        for (jj in seq_along(add_labels)) {
          lname <- names(add_labels)[jj]
          missing_cols <- setdiff(add_labels[[jj]], names(private$pvt_slice_data[[ii]][[lname]]))
          if (length(missing_cols) > 0L && "value" %in% names(private$pvt_slice_data[[ii]][[lname]])) {
            for (mc in missing_cols) {
              private$pvt_slice_data[[ii]][[lname]][[mc]] <- private$pvt_slice_data[[ii]][[lname]]$value
            }
          }
        }
      }
      return(invisible(NULL))
    },

    #' @description Computes contrasts on already extracted display pixels. Use
    #'   \code{define()} or \code{ggbrain_images$get_slices(contrasts = ...)} for
    #'   native-volume evaluation before slicing and resampling.
    #' @param contrast_list a named list or character vector containing contrasts to be computed.
    #'   The names of the list form the contrast names, while the values should be character strings
    #'   that use standard R syntax for logical tests, subsetting, and arithmetic
    compute_contrasts = function(contrast_list=NULL) {
      if (is.null(contrast_list)) return(self) # skip out if no contrasts to compute

      if (checkmate::test_class(contrast_list, "character")) {
        contrast_list <- as.list(contrast_list) # tolerate named character vector input
      }

      # force unique names of input contrasts
      checkmate::assert_list(contrast_list, names = "unique")
      if (length(private$pvt_slice_data) == 0L) {
        stop("Cannot use $compute_contrasts() if there are no slice_data in the object")
      }

      # An identical native expression has not yet been evaluated on display pixels.
      contrast_list <- contrast_updates(private$pvt_contrast_definitions, contrast_list,
                                        private$pvt_layer_names, private$pvt_native_contrasts)
      if (length(contrast_list) == 0L) return(self) # skip out if no contrasts to compute

      # check overlap with non-contrast data
      img_overlap <- intersect(names(contrast_list), private$pvt_layer_names[!private$pvt_is_contrast])
      if (length(img_overlap) > 0L) {
        warning(
          "The following contrast(s) overlap with the primary $slice_data (from images): ", paste(img_overlap, collapse = ", "), ".",
          " This will overwrite the original data with the contrast."
        )
      }

      # check overlap with contrast data
      con_overlap <- intersect(names(contrast_list), private$pvt_layer_names[private$pvt_is_contrast])
      if (length(con_overlap) > 0L) {
        warning("Existing contrast data will be replaced for the following contrasts: ", paste(con_overlap, collapse = ", "))
      }

      # convert slice data to wide format to allow contrasts to be parsed
      wide <- lapply(private$pvt_slice_data, function(slc_xx) {
        # add image name as prefix to value and joined table/label columns to allow for cbind
        measured <- vapply(slc_xx, function(df) isTRUE(attr(df, "measured_statistic")), logical(1))
        slc_xx <- lapply(slc_xx, function(img_ii) {
          img_name <- img_ii$image[1L]
          attr_cols <- unique(c("value", attr(img_ii, "label_columns"), attr(img_ii, "table_columns")))
          attr_cols <- intersect(attr_cols, names(img_ii))
          nmr <- match(attr_cols, names(img_ii))
          new_names <- paste(img_name, names(img_ii)[nmr], sep=".")
          names(img_ii)[nmr] <- new_names
          img_ii <- img_ii[, c("dim1", "dim2", new_names)] # subset to only key columns
          attr(img_ii, "image") <- img_name
          return(img_ii)
        })

        # recursively column bind result, omitting redundant dim columnns from second data.frame
        cbind_attr <- function(x1, x2) {
          # x1 %>% dplyr::bind_cols(subset(x2, select=c(-dim1, -dim2))) # pretty, but slower
          # x1 %>% dplyr::bind_cols(x2[, c(-1,-2)]) # faster, but riskier
          y <- x1 %>% dplyr::bind_cols(x2[, -match(c("dim1", "dim2"), names(x2)), drop=FALSE])
          attr(y, "image") <- c(attr(x1, "image"), attr(x2, "image")) # pass through image names for disambiguating columns
          return(y)
        }

        ss <- Reduce(cbind_attr, slc_xx)
        # A named contrast derived from table statistics keeps zero as data
        # when it becomes the input to another contrast.
        attr(ss, "measured_images") <- names(measured)[measured]

        # safer to inner join instead of cbind, but this is unnecessary compute given that they all pass through mat2df
        # about 8x slower than bind_cols
        # c_df <- Reduce(function(x, y) inner_join(x, y, by = c("dim1", "dim2")), ff)

        return(ss)
      })

      # loop over slices in the wide structure, exposing each computed contrast to
      # subsequent contrasts in the same call (supporting chained define() expressions)
      slice_data <- private$pvt_slice_data
      slice_matrix <- private$pvt_slice_matrix
      for (ww in seq_along(wide)) {
        wide_ww <- wide[[ww]]

        for (con_name in names(contrast_list)) {
          df <- contrast_parser(contrast_list[[con_name]], data = wide_ww) %>%
            mutate(image = con_name) # tag contrasts with a label column

          # if user passes a simple subset operation, keep all other columns from original image in contrast
          # this helps preserve labels when we use a subsetting operation
          # merge on value as well so that we only add labels for subset values retained in the contrast
          if (!is.null(attr(df, "img_source"))) {
            src_df <- slice_data[[ww]][[attr(df, "img_source")]] %>% dplyr::select(-image)
            df <- df %>%
              dplyr::left_join(src_df, by = c("dim1", "dim2", "value"))
            for (attribute in c("label_columns", "table_columns", "categorical_fill_column", "categorical_fill_levels")) {
              attr(df, attribute) <- attr(src_df, attribute)
            }
          }

          # Remove columns that belonged to the old definition before publishing its replacement.
          previous <- slice_data[[ww]][[con_name]]
          old_columns <- c(attr(previous, "label_columns"), attr(previous, "table_columns"))
          if (length(old_columns)) wide_ww[paste(con_name, old_columns, sep = ".")] <- NULL
          slice_data[[ww]][[con_name]] <- df
          if (length(slice_matrix) >= ww && length(slice_matrix[[ww]]) > 0L) {
            ref_mat <- slice_matrix[[ww]][[1L]]
            if (is.matrix(ref_mat) && nrow(df) > 0L &&
                max(df$dim1) <= nrow(ref_mat) && max(df$dim2) <= ncol(ref_mat)) {
              mat <- matrix(if (is.logical(df$value)) NA else NA_real_,
                            nrow = nrow(ref_mat), ncol = ncol(ref_mat))
              storage.mode(mat) <- storage.mode(df$value)
              mat[cbind(df$dim1, df$dim2)] <- df$value
              slice_matrix[[ww]][[con_name]] <- mat
            }
          }

          # Make the newly computed contrast and any carried-through columns available to downstream contrasts.
          attr_cols <- unique(c("value", attr(df, "label_columns"), attr(df, "table_columns")))
          attr_cols <- intersect(attr_cols, names(df))
          for (ac in attr_cols) {
            wide_ww[[paste(con_name, ac, sep = ".")]] <- df[[ac]]
          }
          attr(wide_ww, "image") <- unique(c(attr(wide_ww, "image"), con_name))
          if (isTRUE(attr(df, "measured_statistic"))) {
            attr(wide_ww, "measured_images") <- unique(c(attr(wide_ww, "measured_images"), con_name))
          } else {
            attr(wide_ww, "measured_images") <- setdiff(attr(wide_ww, "measured_images"), con_name)
          }
        }
      }

      private$pvt_slice_data <- slice_data
      private$pvt_slice_matrix <- slice_matrix
      private$pvt_layer_names <- names(slice_data[[1L]])
      private$pvt_is_contrast[names(contrast_list)] <- TRUE
      private$pvt_native_contrasts <- setdiff(private$pvt_native_contrasts, names(contrast_list))
      private$pvt_contrast_definitions[names(contrast_list)] <- contrast_list # keep track of definitions
      return(self)
    },

    #' @description convert the slices object into a data.frame with list-columns for slice data elements
    as_tibble = function() {
      nslices <- length(private$pvt_slice_index)
      tb <- tibble::tibble(
        coord_input=private$pvt_coord_input,
        coord_label=private$pvt_coord_label,
        plane=private$pvt_plane,
        slice_index=private$pvt_slice_index,
        slice_number=private$pvt_slice_number,
        slice_data=private$pvt_slice_data,
        slice_labels=private$pvt_slice_labels,
        slice_matrix=private$pvt_slice_matrix,
        orientation_labels=rep(list(private$pvt_orientation_labels), nslices),
        slice_grid = private$pvt_slice_grid
      )

      attr(tb, "layer_names") <- private$pvt_layer_names
      attr(tb, "is_contrast") <- private$pvt_is_contrast
      return(tb)
    },

    #' @description calculates the numeric ranges of each image/contrast in this object, across all
    #'   constituent slices. This is useful for setting scale limits that are shared across panels
    #' @param slice_indices an optional integer vector of slice indices to be used as a subset in the calculation
    #' @return a tibble keyed by 'layer' with overall low and high values, as well as split by pos/neg
    get_ranges = function(slice_indices = NULL) {
      img_data <- private$get_combined_data(slice_indices)

      img_ranges <- img_data %>%
        dplyr::group_by(layer) %>%
        dplyr::summarize(
          low = if (all(is.na(value))) NA_real_ else min(value, na.rm = TRUE),
          high = if (all(is.na(value))) NA_real_ else max(value, na.rm = TRUE),
          .groups = "drop"
        )

      # for bisided layers, we need pos and neg ranges -- N.B. this does not support arbitrary cutpoints!
      img_ranges_posneg <- img_data %>%
        dplyr::filter(value > 2 * .Machine$double.eps | value < -2 * .Machine$double.eps) %>% # filter exact zeros so that we get true > and <
        dplyr::mutate(above_zero = factor(value > 0, levels = c(TRUE, FALSE), labels = c("pos", "neg"))) %>%
        dplyr::group_by(layer, above_zero, .drop=FALSE) %>%
        dplyr::summarize(
          low = suppressWarnings(min(value, na.rm = TRUE)),
          high = suppressWarnings(max(value, na.rm = TRUE)), .groups = "drop") %>%
        tidyr::pivot_wider(id_cols="layer", names_from="above_zero", values_from=c(low, high))

      # join the overall ranges with the pos/neg split
      img_ranges <- img_ranges %>%
        dplyr::full_join(img_ranges_posneg, by = "layer") %>%
        dplyr::mutate(across(matches("low|high"), ~ if_else(is.infinite(.x), NA_real_, .x))) # set Inf to NA

      return(img_ranges)

    },

    #' @description calculates the numeric range of a specific column for one layer across slices
    #' @param layer a character string naming the image or contrast layer
    #' @param column a character string naming the numeric column to summarize. Default: `"value"`
    #' @param slice_indices an optional integer vector of slice indices to include
    #' @return a one-row tibble with overall and positive/negative ranges for the requested column
    get_column_range = function(layer, column = "value", slice_indices = NULL) {
      checkmate::assert_string(layer)
      checkmate::assert_string(column)
      if (is.null(slice_indices)) {
        slice_indices <- private$pvt_slice_index
      } else {
        slice_indices <- checkmate::assert_integerish(
          slice_indices, lower = 1, upper = max(private$pvt_slice_index), unique = TRUE, coerce = TRUE
        )
      }

      vals <- unlist(lapply(private$pvt_slice_data[slice_indices], function(slc) {
        df <- slc[[layer]]
        if (!is.null(df) && column %in% names(df)) df[[column]] else NULL
      }), use.names = FALSE)

      if (is.null(vals) || !is.numeric(vals)) {
        return(tibble::tibble(
          layer = layer,
          column = column,
          low = NA_real_,
          high = NA_real_,
          low_pos = NA_real_,
          low_neg = NA_real_,
          high_pos = NA_real_,
          high_neg = NA_real_
        ))
      }

      finite_vals <- vals[is.finite(vals)]
      pos_vals <- finite_vals[finite_vals > 2 * .Machine$double.eps]
      neg_vals <- finite_vals[finite_vals < -2 * .Machine$double.eps]

      tibble::tibble(
        layer = layer,
        column = column,
        low = if (length(finite_vals) == 0L) NA_real_ else min(finite_vals),
        high = if (length(finite_vals) == 0L) NA_real_ else max(finite_vals),
        low_pos = if (length(pos_vals) == 0L) NA_real_ else min(pos_vals),
        low_neg = if (length(neg_vals) == 0L) NA_real_ else min(neg_vals),
        high_pos = if (length(pos_vals) == 0L) NA_real_ else max(pos_vals),
        high_neg = if (length(neg_vals) == 0L) NA_real_ else max(neg_vals)
      )
    },

    #' @description returns a data.frame with the unique values for each label layer, across all
    #'   constituent slices
    #' @param slice_indices an optional integer vector of slice indices to be used as a subset in the calculation
    #' @param add_labels an optional named list indicating the label columns to add to a given layer. The names
    #'   of the list specify the layer to which labels are added and the values should be character vectors
    #'   specifying the names of columns that serve as labels for the layer. These are always *added* to any
    #'   existing label columns for the layer.
    #' @details
    #'   \code{add_labels} is provided here for any categorical columns that were specified inline in the
    #'   layer definition using factor or as.factor, such as aes(fill=factor(value)). Otherwise, it's best
    #'   to input data with labels in the first place so that labels are described in the data structure itself.
    get_uvals = function(slice_indices = NULL, add_labels = NULL) {
      # handle late-breaking labels (coming through geom_ layer aes specification)
      if (!is.null(add_labels)) {
        checkmate::assert_list(add_labels, names = "unique")
        checkmate::assert_subset(names(add_labels), private$pvt_layer_names)
        for (ii in seq_along(private$pvt_slice_data)) {
          for (jj in seq_along(add_labels)) {
            lname <- names(add_labels)[jj]
            # verify that label columns exist
            stopifnot(all(add_labels[[jj]] %in% names(private$pvt_slice_data[[ii]][[lname]])))

            attr(private$pvt_slice_data[[ii]][[lname]], "label_columns") <-
              union(attr(private$pvt_slice_data[[ii]][[lname]], "label_columns"), add_labels[[jj]])
          }
        }
      }

      # examine first slice to see if any layers have labels (reasonably assumes all slices have same layers)
      has_labels <- sapply(private$pvt_slice_data[[1]], function(x) length(attr(x, "label_columns")) > 0L)
      if (!any(has_labels)) {
        return(data.frame()) # return empty data.frame
      } else {
        img_data <- private$get_combined_data(slice_indices, only_labeled = TRUE)
        img_uvals <- img_data %>%
          dplyr::group_by(layer, .label_col) %>%
          dplyr::reframe(uvals = sort(unique(.label_val))) %>%
          na.omit()
      }

      return(img_uvals)
    }
  )
)
