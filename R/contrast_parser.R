# Rewrite bare image symbols to <image>.value in a contrast AST without touching
# string literals, function call heads, or column names that already exist.
resolve_contrast_symbols <- function(node, img_names, data_cols) {
  if (is.symbol(node)) {
    nm <- as.character(node)
    val_nm <- paste0(nm, ".value")
    if (nm %in% img_names && val_nm %in% data_cols) {
      return(as.name(val_nm))
    }
    return(node)
  }
  if (!is.call(node)) return(node)

  args <- as.list(node)
  if (length(args) > 1L) {
    for (i in 2L:length(args)) {
      if (!identical(args[[i]], quote(expr = ))) {
        args[i] <- list(resolve_contrast_symbols(args[[i]], img_names, data_cols))
      }
    }
  }
  as.call(args)
}

collect_contrast_output_vars <- function(node) {
  if (is.symbol(node)) return(as.character(node))
  if (!is.call(node)) return(character(0))
  if (identical(node[[1L]], as.name(".mask_vec"))) {
    return(collect_contrast_output_vars(node[[2L]]))
  }
  args <- as.list(node)[-1L]
  unique(unlist(lapply(args, collect_contrast_output_vars), use.names = FALSE))
}

transform_contrast_subset_calls <- function(node, volume = FALSE) {
  if (!is.call(node)) return(node)

  # Qualified calls bypass the volume evaluator's dimension-preserving helpers.
  if (volume && is.call(node[[1L]]) && identical(node[[1L]][[1L]], as.name("::")) &&
      length(node[[1L]]) == 3L) {
    pkg <- as.character(node[[1L]][[2L]])
    fn <- as.character(node[[1L]][[3L]])
    wrapped <- switch(pkg,
      dplyr = c("if_else", "between", "coalesce", "near"),
      base = c("grepl", "startsWith", "endsWith", "as.numeric", "as.double",
               "as.integer", "as.logical", "pmin", "pmax"),
      stats = "p.adjust",
      character()
    )
    if (fn %in% wrapped) node[[1L]] <- as.name(fn)
  }
  if (identical(node[[1L]], as.name("["))) {
    if (length(node) != 3L) {
      stop("Contrast subsetting must use exactly one condition inside brackets.")
    }
    lhs <- transform_contrast_subset_calls(node[[2L]], volume)
    cond_raw <- replace_array_subset_value(node[[3L]], node[[2L]])
    cond <- transform_contrast_subset_calls(cond_raw, volume)
    lhs_vars <- collect_contrast_output_vars(lhs)
    return(as.call(list(as.name(".mask_vec"), lhs, cond, as.character(lhs_vars))))
  }

  args <- as.list(node)
  if (length(args) > 1L) {
    for (i in 2L:length(args)) {
      if (!identical(args[[i]], quote(expr = ))) {
        args[i] <- list(transform_contrast_subset_calls(args[[i]], volume))
      }
    }
  }
  as.call(args)
}

# Only raw image intensities use zero as the masked background. A joined
# measurement can legitimately equal zero and needs NA for excluded voxels.
mask_contrast_values <- function(value, keep, output_vars, background_values) {
  raw_image <- length(output_vars) > 0L && all(output_vars %in% background_values)
  value[is.na(keep) | !keep] <- if (raw_image && !is.logical(value)) 0 else NA
  value
}

# Build categorical conjunction output using shared first-match precedence.
build_conjunction <- function(clauses, data) {
  category_labels <- vapply(clauses, `[[`, character(1L), "val")
  if (anyDuplicated(category_labels)) {
    stop("Conjunction labels must be unique")
  }

  is_logical <- vapply(clauses, function(clause) is.logical(clause$df$value), logical(1L))
  if (any(!is_logical)) {
    stop("Each conjunction condition must evaluate to TRUE or FALSE")
  }

  comb_df <- data.frame(data[, c("dim1", "dim2")], value = NA_integer_, label = NA_character_)
  for (clause in clauses) {
    matched <- is.na(comb_df$value) & !is.na(clause$df$value) & clause$df$value
    comb_df$value[matched] <- clause$num
    comb_df$label[matched] <- clause$val
  }
  comb_df$label <- factor(comb_df$label, levels = category_labels)

  attr(comb_df, "label_columns") <- "label"
  attr(comb_df, "categorical_fill_column") <- "label"
  attr(comb_df, "categorical_fill_levels") <- category_labels

  comb_df
}

#' helper function to calculate contrasts of one or more images using a combination of
#'   image arithmetic and logical subsetting
#' @param expr a string or expression containing the image calculation to be performed
#' @param data a data.frame containing all variables used in \code{expr}. This will be used
#'   to perform contrast calculations
#' @param default_val the value to be returned for any element of the contrast calculation that
#'   does not pass through the arithmetic, either because of logical subsetting or because it
#'   is exactly zero. In general, leave this as \code{NA_real_} unless you know what you're doing.
#' @details Categorical conjunctions can be written using
#'   \code{case_when(<logical expression> ~ "<label>", ...)}, where the first
#'   matching clause takes precedence. Unmatched values remain missing; a final
#'   \code{TRUE ~ "Other"} clause can provide a fallback. The legacy semicolon-separated
#'   \code{<label> = <logical expression>} syntax is also supported. Both forms
#'   use first-match precedence, retain integer codes in \code{value} for image
#'   processing, and return the user labels as factor levels in \code{label}.
#' @author Michael Hallquist
#' @importFrom checkmate assert_data_frame assert_subset
#' @importFrom dplyr across mutate
#' @importFrom tidyselect everything
#' @importFrom stats as.formula
#' @importFrom utils capture.output
#' @return A \code{data.frame} with columns \code{dim1}, \code{dim2}, and evaluated \code{value}
#'   (plus a factor \code{label} column for categorical conjunctions).
#' @keywords internal
contrast_parser <- function(expr, data = NULL, default_val=NA_real_) {
  if (is.expression(expr)) { # expand expression as character vector
    expr <- capture.output(cat(as.character(expr), sep = "\n"))
  } else if (!checkmate::test_string(expr)) {
    stop("expr must be an expression or a character string")
  }

  checkmate::assert_data_frame(data)

  parsed_expr <- tryCatch(parse(text = expr), error = function(e) NULL)
  clauses <- conjunction_clauses(expr, parsed_expr)
  if (length(clauses)) {
    for (i in seq_along(clauses)) {
      clauses[[i]]$num <- i
      clauses[[i]]$df <- contrast_parser(clauses[[i]]$condition, data, default_val)
    }
    return(build_conjunction(clauses, data))
  }

  if (is.null(parsed_expr) || length(parsed_expr) != 1L) {
    stop("Could not parse contrast expression: ", expr)
  }

  # Disambiguate image names from columns/attributes via AST rewriting so string
  # literals, function names, parentheses, numeric constants, and dotted image names work safely.
  img_names <- attr(data, "image")
  image_values <- paste0(img_names, ".value")
  background_values <- paste0(setdiff(img_names, attr(data, "measured_images")), ".value")
  attribute_expr <- paste0("^(", paste(img_names, collapse="|"), ")\\..*$")
  attribute_cols <- grep(attribute_expr, names(data), value=TRUE)

  resolved_ast <- resolve_contrast_symbols(parsed_expr[[1L]], img_names, names(data))

  # Detect simple subset of a primary image (<image>[<cond>]) so joined table/label columns carry forward.
  simple_subset <- is.call(resolved_ast) &&
    identical(resolved_ast[[1L]], as.name("[")) &&
    length(resolved_ast) == 3L &&
    is.symbol(resolved_ast[[2L]]) &&
    as.character(resolved_ast[[2L]]) %in% image_values
  simple_source_col <- if (isTRUE(simple_subset)) as.character(resolved_ast[[2L]]) else NULL

  transformed_ast <- transform_contrast_subset_calls(resolved_ast)

  expr_vars <- all.vars(transformed_ast)
  has_var <- expr_vars %in% names(data)
  if (any(!has_var)) {
    bad_cols <- expr_vars[!has_var]
    stop(paste0("Contrast contains variable(s) that cannot be found in the data: ", paste(bad_cols, collapse=", "),
                ". Options are: ", paste(attribute_cols, collapse=", ")
    ))
  }

  output_vars <- intersect(collect_contrast_output_vars(transformed_ast), names(data))

  # start with a copy of relevant variables
  out_data <- data[, expr_vars, drop = FALSE]

  rm_na <- function(v) {
    if (is.logical(v)) return(v)
    v[is.na(v)] <- 0
    return(v)
  }

  # Convert NAs to 0s only for primary image *.value columns (where background zeros
  # were masked to NA during slicing), so expressions like img1 - img2 or img1 < 0
  # evaluate cleanly. Preserve NAs in joined table/label columns so predicates like
  # atlas.p_fdr < 0.05 or is.na(atlas.beta) do not treat missing parcel data as 0.
  value_cols <- intersect(background_values, names(out_data))
  if (length(value_cols) > 0L) {
    out_data[value_cols] <- lapply(out_data[value_cols], rm_na)
  }

  n_rows <- nrow(data)
  mask_vec <- function(val, keep, output_vars) {
    if (length(val) == 1L) val <- rep_len(val, n_rows)
    if (length(keep) == 1L && is.logical(keep)) keep <- rep_len(keep, n_rows)
    mask_contrast_values(val, keep, output_vars, background_values)
  }

  eval_env <- list2env(out_data, parent = environment())
  eval_env$.mask_vec <- mask_vec
  out_var <- eval(transformed_ast, envir = eval_env)
  if (length(out_var) == 1L) {
    out_var <- rep_len(out_var, n_rows)
  }

  if (!is.logical(out_var)) {
    if (all(output_vars %in% background_values)) {
      # For voxelwise image values, treat near-zero values as background/masked
      out_var[!is.na(out_var) & abs(out_var) < 1e-6] <- default_val
    } else {
      # For joined table columns (e.g., atlas.beta), preserve valid zeros while mapping NAs
      out_var[is.na(out_var)] <- default_val
    }
  }

  # at present, always bind dim1 and dim2 back together with contrast values and
  # return appropriately labeled data.frame that mirrors the $slice_data structure
  checkmate::assert_subset(c("dim1", "dim2"), names(data))

  out_df <- data.frame(data[, c("dim1", "dim2"), drop = FALSE], value = out_var)
  if (is.numeric(out_var) && any(!output_vars %in% background_values)) {
    attr(out_df, "measured_statistic") <- TRUE
  }
  if (isTRUE(simple_subset)) {
    attr(out_df, "img_source") <- img_names[match(simple_source_col, image_values)]
  }

  return(out_df)
}

# for testing
# data <- matrix(rnorm(1000), ncol=5) %>% data.frame() %>%
#   setNames(c("a", "f", "dsf", "abc", "b"))
# data$bin1 <- rbinom(200, 1, .5)
# data$bin2 <- rbinom(200, 1, .5)
# data$dim1 <- rep(1:20, each=10)
# data$dim2 <- rep(1:10, 20)

# res <- contrast_parser("a + f + dsf [ bin1 == 1 ]  * abc[ abc > 1 ] + b", data)
# res <- contrast_parser("dsf [ bin1 == 1 ] + b", data)
# res <- contrast_parser("dsf * abc", data)

# compound logical expressions (conjunction)
# res <- contrast_parser("3 = bin1 == 1L & bin2 == 1L; 1 = bin1 == 1L; 2 = bin2 == 1L", data)



# simple logical expression
#res <- contrast_parser("bin1 == 1L", data)

# Parse both conjunction syntaxes once for slice and volume evaluation.
conjunction_clauses <- function(expr, parsed_expr) {
  is_case_when <- FALSE
  if (!is.null(parsed_expr) && length(parsed_expr) == 1L && is.call(parsed_expr[[1L]])) {
    call_head <- parsed_expr[[1L]][[1L]]
    is_case_when <- identical(call_head, as.name("case_when")) ||
      (is.call(call_head) &&
        identical(call_head[[1L]], as.name("::")) &&
        identical(call_head[[2L]], as.name("dplyr")) &&
        identical(call_head[[3L]], as.name("case_when")))
  }

  if (isTRUE(is_case_when)) {
    case_call <- parsed_expr[[1L]]
    case_args <- as.list(case_call)[-1L]
    arg_names <- names(case_args)
    if (is.null(arg_names)) arg_names <- rep("", length(case_args))

    unsupported <- nzchar(arg_names)
    if (any(unsupported)) {
      stop(
        "Named case_when() arguments are not supported in conjunction definitions: ",
        paste(arg_names[unsupported], collapse = ", "),
        ". Use logical condition ~ \"label\" clauses."
      )
    }
    if (length(case_args) == 0L) {
      stop("case_when() conjunction definitions require at least one condition ~ \"label\" clause")
    }

    c_list <- lapply(seq_along(case_args), function(e) {
      clause <- case_args[[e]]
      if (!is.call(clause) || !identical(clause[[1L]], as.name("~")) || length(clause) != 3L) {
        stop("Each case_when() conjunction clause must use logical condition ~ \"label\" syntax")
      }

      label <- clause[[3L]]
      if (!is.character(label) || length(label) != 1L || is.na(label) || !nzchar(label)) {
        stop("Each case_when() conjunction label must be a non-empty quoted character string")
      }

      condition <- paste(deparse(clause[[2L]], width.cutoff = 500L), collapse = " ")
      list(val = label, condition = condition)
    })

    return(c_list)
  }

  # check for compound contrast (only when top-level ';' separates clauses, not inside string literals)
  is_single_non_assign <- !is.null(parsed_expr) &&
    length(parsed_expr) == 1L &&
    !(is.call(parsed_expr[[1L]]) && identical(parsed_expr[[1L]][[1L]], as.name("=")))
  if (grepl(";", expr, fixed = TRUE) && !is_single_non_assign) {
    expr_list <- strsplit(expr, "\\s*;\\s*", perl = TRUE)[[1]]

    c_list <- lapply(seq_along(expr_list), function(e) {
      this_exp <- expr_list[e]
      # compound expressions should have the syntax: value = expression; value = expression
      if (!grepl("^\\s*[\\w.]+\\s*(?<!=)=(?!=)\\s*.+", this_exp, perl = TRUE)) {
        stop(glue::glue("Compound expression {this_exp} does not follow the <value> = <expr> syntax"))
      }

      eq_pos <- regexpr("(?<!=)=(?!=)", this_exp, perl = TRUE)
      val <- trimws(substr(this_exp, 1, eq_pos - 1)) # just value to be used (left-hand side)
      this_exp <- trimws(substr(this_exp, eq_pos + 1, nchar(this_exp))) # just expression after equals

      list(val = val, condition = this_exp)
    })

    return(c_list)
  }
  NULL
}
