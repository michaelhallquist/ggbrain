# Transform bracket subsetting into elementwise masking so array dimensions are
# retained rather than using base R's vector-subset semantics.
replace_array_subset_value <- function(expr, replacement) {
  if (is.symbol(expr) && identical(expr, as.name("value"))) {
    return(replacement)
  }
  if (!is.call(expr)) return(expr)
  args <- as.list(expr)
  if (length(args) > 1L) {
    for (i in 2L:length(args)) {
      if (!identical(args[[i]], quote(expr = ))) {
        args[i] <- list(replace_array_subset_value(args[[i]], replacement))
      }
    }
  }
  as.call(args)
}

contains_unsupported_cluster_call <- function(expr) {
  if (!is.call(expr)) return(FALSE)

  call_head <- expr[[1L]]
  if (identical(call_head, as.name("case_when"))) return(TRUE)
  if (is.call(call_head) &&
      identical(call_head[[1L]], as.name("::")) &&
      length(call_head) == 3L &&
      identical(call_head[[3L]], as.name("case_when"))) {
    return(TRUE)
  }

  args <- as.list(expr)[-1L]
  any(vapply(args, function(arg) {
    if (identical(arg, quote(expr = ))) FALSE else contains_unsupported_cluster_call(arg)
  }, logical(1L)))
}

# A replacement may read its own earlier binding. Keep the preceding batch
# for those names only, so resolving it also uses its original dependencies.
merge_contrast_definitions <- function(existing, updates, as_list = FALSE) {
  format_out <- function(x, prev, list_out = as_list) {
    if (is.null(x)) return(NULL)
    vals <- unlist(x)
    out <- if (list_out) as.list(vals) else vals
    if (length(prev)) attr(out, "previous") <- prev
    out
  }
  if (!length(updates)) return(format_out(existing, attr(existing, "previous")))
  if (identical(unlist(existing), unlist(updates)) &&
      identical(attr(existing, "previous"), attr(updates, "previous"))) {
    return(format_out(existing, attr(existing, "previous")))
  }
  upd_names <- names(updates)
  if (is.null(upd_names) || any(upd_names == "") || anyDuplicated(upd_names)) {
    raw <- c(unlist(existing), unlist(updates))
    return(if (as_list) as.list(raw) else raw)
  }
  if (!length(existing)) return(format_out(updates, attr(updates, "previous")))

  prev_existing <- attr(existing, "previous")
  prev_updates <- attr(updates, "previous")
  previous <- if (is.null(prev_existing)) list() else prev_existing
  existing_snap <- format_out(existing, prev_existing, list_out = FALSE)

  for (nm in names(prev_updates)) {
    previous[[nm]] <- merge_contrast_definitions(existing_snap, prev_updates[[nm]], as_list = FALSE)
  }
  for (nm in setdiff(intersect(names(existing_snap), upd_names), names(prev_updates))) {
    if (!identical(trimws(existing_snap[[nm]]), trimws(updates[[nm]]))) {
      previous[[nm]] <- existing_snap
    }
  }

  merged <- existing_snap
  attr(merged, "previous") <- NULL
  merged[upd_names] <- unlist(updates)
  format_out(merged, previous, list_out = as_list)
}

# Resolve dependencies lazily and share volume and lookup caches across a batch.
# The cluster interface below accepts numeric/logical results only.
volume_evaluator <- function(img_obj, contrasts, allow_categories = FALSE, na_to_zero = TRUE) {
  previous <- attr(contrasts, "previous")
  if (is.null(contrasts)) {
    contrasts <- list()
  } else if (is.character(contrasts)) {
    contrasts <- as.list(contrasts)
  }
  checkmate::assert_list(contrasts, types = "character")
  prefix <- if (allow_categories) "Contrast" else "Cluster contrast"
  if (length(contrasts) > 0L &&
      (is.null(names(contrasts)) || any(names(contrasts) == ""))) {
    stop(paste(prefix, "definitions must be named."))
  }
  if (anyDuplicated(names(contrasts))) {
    stop(paste(prefix, "definition names must be unique."))
  }

  image_names <- img_obj$get_image_names()
  sources <- union(image_names, names(contrasts))
  sources <- sources[order(nchar(sources), decreasing = TRUE)]
  img_labels <- img_obj$get_labels()
  input_labels <- img_labels
  expected_dims <- img_obj$dim()
  zero_tol <- img_obj$zero_tol
  image_cache <- new.env(parent = emptyenv())
  contrast_cache <- new.env(parent = emptyenv())
  prior_cache <- new.env(parent = emptyenv())
  measured_contrasts <- character(0)
  parcel_contrasts <- character(0)
  categories <- list()
  resolving <- character(0)
  reference_images <- character(0)

  get_prior <- function(name) {
    if (!name %in% names(previous)) return(NULL)
    if (!exists(name, envir = prior_cache, inherits = FALSE)) {
      p <- volume_evaluator(img_obj, previous[[name]], allow_categories, na_to_zero = na_to_zero)(name)
      reference_images <<- union(reference_images, p$reference_image)
      assign(name, p, envir = prior_cache)
    }
    get(name, envir = prior_cache, inherits = FALSE)
  }

  # Expose package imports and search path functions (e.g., stats::quantile/median/sd)
  # without leaking local evaluator bindings, and preserve 3D array dims on common helpers.
  helper_env <- new.env(parent = parent.env(topenv(environment())))
  preserve_dims <- function(fn) {
    function(x, ...) {
      d <- dim(x)
      res <- fn(x, ...)
      if (!is.null(d) && length(res) == prod(d)) dim(res) <- d
      res
    }
  }
  preserve_parallel_dims <- function(fn) {
    function(..., na.rm = FALSE) {
      args <- list(...)
      res <- do.call(fn, c(args, list(na.rm = na.rm)))
      if (is.null(dim(res)) && length(res) == prod(expected_dims) &&
          any(vapply(args, function(a) identical(dim(a), expected_dims), logical(1L)))) {
        dim(res) <- expected_dims
      }
      res
    }
  }
  helper_env$`%in%` <- function(x, table) {
    res <- match(x, table, nomatch = 0L) > 0L
    if (!is.null(dim(x))) dim(res) <- dim(x)
    res
  }
  helper_env$grepl <- function(pattern, x, ...) {
    result <- base::grepl(pattern, x, ...)
    if (!is.null(dim(x))) dim(result) <- dim(x)
    result
  }
  helper_env$startsWith <- preserve_dims(base::startsWith)
  helper_env$endsWith <- preserve_dims(base::endsWith)
  helper_env$as.numeric <- preserve_dims(base::as.numeric)
  helper_env$as.double <- preserve_dims(base::as.double)
  helper_env$as.integer <- preserve_dims(base::as.integer)
  helper_env$as.logical <- preserve_dims(base::as.logical)
  helper_env$pmin <- preserve_parallel_dims(base::pmin)
  helper_env$pmax <- preserve_parallel_dims(base::pmax)
  adjust_volume <- preserve_dims(stats::p.adjust)
  helper_env$p.adjust <- function(p, ...) adjust_volume(p, ...)
  helper_env$if_else <- function(condition, true, false, missing = NULL, ...) {
    d <- dim(condition)
    res <- dplyr::if_else(
      if (!is.null(d)) as.vector(condition) else condition,
      if (!is.null(dim(true))) as.vector(true) else true,
      if (!is.null(dim(false))) as.vector(false) else false,
      missing = if (!is.null(missing) && !is.null(dim(missing))) as.vector(missing) else missing,
      ...
    )
    if (!is.null(d) && length(res) == prod(d)) dim(res) <- d
    res
  }
  helper_env$between <- function(x, left, right) {
    d <- dim(x)
    res <- dplyr::between(
      if (!is.null(d)) as.vector(x) else x,
      if (!is.null(dim(left))) as.vector(left) else left,
      if (!is.null(dim(right))) as.vector(right) else right
    )
    if (!is.null(d) && length(res) == prod(d)) dim(res) <- d
    res
  }
  helper_env$coalesce <- function(...) {
    raw_args <- list(...)
    flat_args <- lapply(raw_args, function(a) if (!is.null(dim(a))) as.vector(a) else a)
    res <- do.call(dplyr::coalesce, flat_args)
    if (is.null(dim(res)) && length(res) == prod(expected_dims) &&
        any(vapply(raw_args, function(a) identical(dim(a), expected_dims), logical(1L)))) {
      dim(res) <- expected_dims
    }
    res
  }
  helper_env$near <- function(x, y, tol = .Machine$double.eps^0.5) {
    res <- dplyr::near(
      if (!is.null(dim(x))) as.vector(x) else x,
      if (!is.null(dim(y))) as.vector(y) else y,
      tol = tol
    )
    if (is.null(dim(res)) && length(res) == prod(expected_dims) &&
        (identical(dim(x), expected_dims) || identical(dim(y), expected_dims))) {
      dim(res) <- expected_dims
    }
    res
  }

  # Map <image>.value and any joined atlas/ROI lookup table columns (<image>.<col>)
  column_map <- list()
  for (nm in image_names) {
    column_map[[paste0(nm, ".value")]] <- list(image = nm, column = "value")
    lb <- img_labels[[nm]]
    if (!is.null(lb)) {
      table_cols <- attr(lb, "table_columns")
      if (is.null(table_cols)) {
        table_cols <- setdiff(names(lb), c("value", "dim1", "dim2", "image"))
      }
      table_cols <- intersect(table_cols, names(lb))
      for (col in table_cols) {
        column_map[[paste0(nm, ".", col)]] <- list(image = nm, column = col)
      }
    }
  }

  get_image <- function(name) {
    if (!exists(name, envir = image_cache, inherits = FALSE)) {
      value <- as.array(img_obj$get_images(name, drop = TRUE))
      if (isTRUE(na_to_zero)) value[is.na(value)] <- 0
      assign(name, value, envir = image_cache)
    }
    if (!name %in% reference_images) reference_images <<- c(reference_images, name)
    get(name, envir = image_cache, inherits = FALSE)
  }

  get_image_column <- function(img_name, col_name, prior = NULL) {
    derived <- img_name %in% names(contrasts) && !identical(img_name, resolving[length(resolving)])
    if (derived) {
      base_arr <- resolve_contrast(img_name)
      if (col_name == "value") return(base_arr)
    }
    key <- paste0(if (derived) "derived:" else if (!is.null(prior)) "prior:" else "input:",
                  img_name, ".", col_name)
    if (!exists(key, envir = image_cache, inherits = FALSE)) {
      if (!derived) base_arr <- if (is.null(prior)) get_image(img_name) else prior$values
      if (identical(col_name, "value")) {
        assign(key, base_arr, envir = image_cache)
      } else {
        lb <- if (derived) img_labels[[img_name]] else if (!is.null(prior)) prior$labels else input_labels[[img_name]]
        col_vals <- lb[[col_name]]
        if (is.factor(col_vals)) col_vals <- as.character(col_vals)
        base_vec <- as.vector(base_arr)
        idx <- match(base_vec, lb$value)
        # Background (0) never joins a lookup row, matching 2D slice_data behavior
        idx[!is.na(base_vec) & abs(base_vec) < zero_tol] <- NA_integer_
        mapped <- col_vals[idx]
        dim(mapped) <- expected_dims
        assign(key, mapped, envir = image_cache)
      }
    }
    get(key, envir = image_cache, inherits = FALSE)
  }

  mask_array <- function(value, keep, output_vars, background_values) {
    if (length(keep) == 1L && is.logical(keep)) {
      keep <- array(rep(isTRUE(keep), prod(expected_dims)), dim = expected_dims)
    }
    if (!is.logical(keep) || !identical(dim(keep), expected_dims)) {
      stop("Contrast bracket conditions must evaluate to a logical volume matching the input images.")
    }
    if (length(value) == 1L) {
      value <- array(rep(value, prod(expected_dims)), dim = expected_dims)
    }
    if (!identical(dim(value), expected_dims)) {
      stop("The expression before a contrast bracket must evaluate to a volume matching the input images.")
    }
    mask_contrast_values(value, keep, output_vars, background_values)
  }

  evaluate_expression <- function(expression, label, condition = FALSE) {
    parsed <- tryCatch(parse(text = expression), error = function(e) NULL)
    if (allow_categories && !condition) {
      clauses <- conjunction_clauses(expression, parsed)
      if (length(clauses)) {
        levels <- vapply(clauses, `[[`, character(1L), "val")
        if (anyDuplicated(levels)) stop("Conjunction labels must be unique")
        codes <- array(0L, expected_dims)
        for (i in seq_along(clauses)) {
          keep <- evaluate_expression(clauses[[i]]$condition, label, condition = TRUE)
          if (!is.logical(keep)) stop("Each conjunction condition must evaluate to TRUE or FALSE")
          codes[codes == 0L & !is.na(keep) & keep] <- i
        }
        categories[[label]] <<- levels
        img_labels[[label]] <<- data.frame(value = seq_along(levels), label = factor(levels, levels))
        attr(img_labels[[label]], "label_columns") <<- "label"
        return(codes)
      }
    }
    if (is.null(parsed)) stop("Could not parse contrast expression: ", expression)
    if (length(parsed) != 1L) {
      if (allow_categories) stop("Expected a single contrast expression: ", expression)
      stop("Cluster definitions must contain one numeric or logical expression; categorical/semicolon conjunctions are not supported.")
    }
    expr <- parsed[[1L]]
    if (contains_unsupported_cluster_call(expr)) {
      if (allow_categories) {
        stop("case_when() must be the top-level expression in a categorical contrast definition.")
      }
      stop("Categorical case_when() contrasts are not supported for cluster definitions.")
    }

    transformed <- transform_contrast_subset_calls(expr, volume = TRUE)
    variables <- all.vars(transformed)
    prior <- if (label %in% variables) get_prior(label) else NULL

    # Resolve dotted <source>.<column> references, trying longer source prefixes
    # first and falling back to shorter sources when a longer prefix lacks that column.
    table_col_names <- function(lb) {
      if (is.null(lb)) return(character(0))
      cols <- attr(lb, "table_columns")
      if (is.null(cols)) cols <- setdiff(names(lb), c("value", "dim1", "dim2", "image"))
      intersect(cols, names(lb))
    }
    columns <- setdiff(variables, sources)
    for (variable in columns) {
      candidates <- sources[startsWith(variable, paste0(sources, "."))]
      matched <- NULL
      deferred_cycle <- NULL
      for (cand in candidates) {
        col <- substring(variable, nchar(cand) + 2L)
        if (cand %in% names(contrasts)) {
          if (identical(cand, label)) {
            cand_prior <- get_prior(label)
            if (!is.null(cand_prior)) {
              prior <- cand_prior
              cand_labels <- cand_prior$labels
            } else if (cand %in% image_names) {
              cand_labels <- input_labels[[cand]]
            } else {
              # A shorter atlas name may own this dotted column.
              if (is.null(deferred_cycle)) deferred_cycle <- cand
              next
            }
          } else if (cand %in% resolving) {
            if (is.null(deferred_cycle)) deferred_cycle <- cand
            next
          } else {
            resolve_contrast(cand)
            cand_labels <- img_labels[[cand]]
          }
          if (identical(col, "value") || col %in% names(cand_labels)) {
            matched <- list(image = cand, column = col)
            break
          }
        } else if (identical(col, "value") || col %in% table_col_names(input_labels[[cand]])) {
          matched <- list(image = cand, column = col)
          break
        }
      }
      if (is.null(matched) && !is.null(deferred_cycle)) resolve_contrast(deferred_cycle)
      if (!is.null(matched)) {
        column_map[[variable]] <<- matched
      } else {
        column_map[[variable]] <<- NULL
      }
    }
    unknown <- setdiff(variables, c(image_names, names(contrasts), names(column_map)))
    if (length(unknown) > 0L) {
      stop(glue::glue(
        "Contrast '{label}' contains image, atlas column, or contrast name(s) not found: ",
        "{paste(unknown, collapse = ', ')}. Available images: {paste(image_names, collapse = ', ')}",
        if (length(contrasts) > 0L) ". Available contrasts: {paste(names(contrasts), collapse = ', ')}" else ""
      ))
    }

    eval_env <- new.env(parent = helper_env)
    for (variable in variables) {
      is_self_image <- variable %in% image_names &&
        length(resolving) > 0L &&
        identical(variable, resolving[[length(resolving)]])
      if (identical(variable, label) && !is.null(prior)) {
        eval_env[[variable]] <- prior$values
      } else if (variable %in% names(contrasts) && !is_self_image) {
        eval_env[[variable]] <- resolve_contrast(variable)
      } else if (variable %in% image_names) {
        eval_env[[variable]] <- get_image(variable)
      } else if (variable %in% names(column_map)) {
        col_spec <- column_map[[variable]]
        eval_env[[variable]] <- get_image_column(col_spec$image, col_spec$column,
                                                 if (identical(col_spec$image, label)) prior)
      } else {
        stop(glue::glue("Unable to resolve {tolower(prefix)} variable '{variable}'."))
      }
    }

    measured_inputs <- if (isTRUE(prior$measured)) c(measured_contrasts, label) else measured_contrasts
    background <- setdiff(sources, measured_inputs)
    background_values <- c(background, paste0(background, ".value"))
    eval_env$.mask_vec <- function(value, keep, output_vars) {
      mask_array(value, keep, output_vars, background_values)
    }
    value <- tryCatch(
      eval(transformed, envir = eval_env),
      error = function(e) {
        stop(glue::glue("Error evaluating contrast '{label}': {e$message}"))
      }
    )
    if (condition && is.logical(value) && length(value) == 1L) return(array(value, expected_dims))
    if (length(value) == 1L && is.null(dim(value))) {
      stop(glue::glue(
        "Contrast '{label}' returned a scalar; it must evaluate to a per-voxel numeric or logical volume."
      ))
    }
    if (!identical(dim(value), expected_dims)) {
      value_dims <- dim(value)
      value_dims <- if (is.null(value_dims)) "<none>" else paste(value_dims, collapse = "x")
      stop(glue::glue(
        "Contrast '{label}' returned dimensions {value_dims}; expected {paste(expected_dims, collapse = 'x')}."
      ))
    }
    if (!is.numeric(value) && !is.logical(value)) {
      if (allow_categories) stop("Use case_when() to define a categorical volume.")
      stop("Cluster definitions must evaluate to numeric or logical volumes; categorical contrasts are not supported.")
    }
    if (condition) return(value)
    source <- if (is.call(expr) && identical(expr[[1L]], as.name("["))) expr[[2L]] else expr
    source_labels <- source_levels <- NULL
    if (is.symbol(source)) {
      src <- as.character(source)
      if (src %in% names(column_map) && column_map[[src]]$column == "value") src <- column_map[[src]]$image
      if (identical(src, label) && !is.null(prior)) {
        source_labels <- prior$labels
        source_levels <- prior$levels
      } else if (identical(src, label) && src %in% image_names) {
        source_labels <- input_labels[[src]]
      } else {
        source_labels <- img_labels[[src]]
        source_levels <- categories[[src]]
      }
    }
    img_labels[[label]] <<- source_labels
    categories[[label]] <<- source_levels
    output_vars <- collect_contrast_output_vars(transformed)
    if (label %in% names(contrasts) && is.numeric(value) &&
        any(!output_vars %in% background_values)) {
      measured_contrasts <<- union(measured_contrasts, label)
    }
    if (label %in% names(contrasts) && length(output_vars) > 0L) {
      parcels <- if (isTRUE(prior$discrete)) c(parcel_contrasts, label) else parcel_contrasts
      is_parcel_var <- vapply(output_vars, function(v) {
        (v %in% names(column_map) && column_map[[v]]$column != "value") ||
          v %in% parcels ||
          v %in% paste0(parcels, ".value")
      }, logical(1L))
      if (all(is_parcel_var)) {
        parcel_contrasts <<- union(parcel_contrasts, label)
      }
    }
    value
  }

  resolve_contrast <- function(name) {
    if (exists(name, envir = contrast_cache, inherits = FALSE)) {
      return(get(name, envir = contrast_cache, inherits = FALSE))
    }
    if (name %in% resolving) {
      cycle_start <- match(name, resolving)
      cycle <- c(resolving[cycle_start:length(resolving)], name)
      stop(glue::glue("Circular {tolower(prefix)} dependency detected: {paste(cycle, collapse = ' -> ')}"))
    }

    resolving <<- c(resolving, name)
    on.exit(resolving <<- resolving[-length(resolving)], add = TRUE)
    value <- evaluate_expression(contrasts[[name]], name)
    assign(name, value, envir = contrast_cache)
    value
  }

  function(definition) {
    expression <- trimws(contrast_split(trimws(definition))$value)
    values <- if (expression %in% names(contrasts)) {
      resolve_contrast(expression)
    } else if (expression %in% image_names) {
      get_image(expression)
    } else {
      evaluate_expression(expression, definition)
    }
    if (!length(reference_images) && !allow_categories) stop("Contrast did not reference any input image.")
    list(values = values, reference_image = reference_images[1L],
         labels = img_labels[[expression]], levels = categories[[expression]],
         measured = expression %in% measured_contrasts,
         discrete = expression %in% parcel_contrasts)
  }
}

#' Evaluate an image or numeric/logical contrast over complete 3D volumes
#'
#' @param img_obj A ggbrain_images object.
#' @param definition A numeric or logical image expression.
#' @param contrasts Optional named character contrast definitions available to the expression.
#' @return A list with values, mask, and reference_image.
#' @keywords internal
evaluate_definition_3d <- function(img_obj, definition, contrasts = NULL) {
  checkmate::assert_class(img_obj, "ggbrain_images")
  checkmate::assert_string(definition)

  if (length(img_obj$contrasts)) {
    contrasts <- merge_contrast_definitions(img_obj$contrasts, contrasts)
  }
  result <- volume_evaluator(img_obj, contrasts)(definition)
  values <- result$values
  zero_tol <- img_obj$zero_tol
  if (is.logical(values)) {
    mask <- !is.na(values) & values
    numeric_values <- array(as.numeric(values), dim = dim(values))
    numeric_values[!mask] <- 0
  } else {
    mask <- is.finite(values) & abs(values) > zero_tol
    numeric_values <- values
    numeric_values[!is.finite(numeric_values)] <- 0
  }

  list(
    values = numeric_values,
    mask = mask,
    reference_image = result$reference_image
  )
}
