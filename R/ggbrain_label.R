#' R6 class for adding labels to a ggbrain_panel
#' @importFrom checkmate assert_class
#' @importFrom dplyr bind_rows
#' @importFrom ggrepel geom_text_repel geom_label_repel
#' @importFrom ggplot2 aes geom_text geom_label
#' @importFrom rlang sym
#' @importFrom R6 R6Class
#' @return a `ggbrain_label` R6 class containing fields related to ggbrain plot labels
#' @export
ggbrain_label <- R6::R6Class(
  classname = "ggbrain_label",
  private = list(
    pvt_data = NULL, # data.frame containing label data with coordinates of label positions
    pvt_image = NULL, # placeholder for image that contains relevant slice data
    pvt_geom = NULL,
    pvt_avoid_leader_lines = FALSE,
    pvt_mapping = NULL,
    pvt_aesthetics = NULL,

    pvt_min_px = 1L, # minimum number of pixels on a slice required to display a label

    map_data = function(df, mapping) {
      if (is.null(df) || is.null(mapping)) return(NULL)
      tibble::tibble(
        label = rlang::eval_tidy(mapping$label, df),
        color = if (!is.null(mapping$colour)) rlang::eval_tidy(mapping$colour, df),
        .rows = nrow(df)
      )
    }
  ),
  active = list(

    #' @field data a data.frame containing labels to be printed on the panel. Must contain dim1, dim2, n, and the columns used by the mapping.
    #'   The dim1 and dim2 columns control where the labels will appear on the panel
    data = function(value) {
      if (missing(value)) return(private$pvt_data)
      if (!is.null(value)) {
        checkmate::assert_data_frame(value)
        if (!all(c("dim1", "dim2", "n") %in% names(value))) stop("data must contain dim1, dim2, n")
      }
      private$pvt_aesthetics <- private$map_data(value, private$pvt_mapping)
      private$pvt_data <- value
    },

    #' @field image A character string specifying the image to which these labels pertain
    image = function(value) {
      if (missing(value)) {
        return(private$pvt_image)
      } else {
        checkmate::assert_string(value)
        private$pvt_image <- value
      }
    },

    #' @field mapping A ggplot2 aesthetic mapping for label text and optional text color.
    mapping = function(value) {
      if (missing(value)) return(private$pvt_mapping)
      checkmate::assert_class(value, "uneval")
      unknown <- setdiff(names(value), c("label", "colour"))
      if (length(unknown)) stop("Unsupported region label mapping: ", paste(unknown, collapse = ", "),
                                ". Use aes(label = ..., color = ...).", call. = FALSE)
      if (is.null(value$label)) value$label <- ggplot2::aes(label = !!rlang::sym("label"))$label
      private$pvt_aesthetics <- private$map_data(private$pvt_data, value)
      private$pvt_mapping <- value
    },

    #' @field label_column Character shorthand for a label column. An expression has no single column name.
    label_column = function(value) {
      if (missing(value)) {
        expr <- rlang::get_expr(private$pvt_mapping$label)
        if (rlang::is_symbol(expr)) return(rlang::as_string(expr))
        return(NULL)
      }
      checkmate::assert_string(value)
      mapping <- self$mapping
      mapping$label <- ggplot2::aes(label = !!rlang::sym(value))$label
      self$mapping <- mapping
    },

    #' @field mapped_colors Color values of visible labels, used to share scales across slices.
    mapped_colors = function() {
      mapped <- private$pvt_aesthetics
      if (is.null(mapped[["color"]]) || inherits(mapped$color, "AsIs")) return(NULL)
      keep <- private$pvt_data$n >= self$min_px & !is.na(mapped$label) & nzchar(as.character(mapped$label))
      mapped[keep, "color", drop = FALSE]
    },

    #' @field min_px A positive integer indicating the minimum number of pixels present on slice that will generate a label
    min_px = function(value) {
      if (missing(value)) {
        return(private$pvt_min_px)
      } else {
        checkmate::assert_integerish(value, lower=1L, len=1L)
        private$pvt_min_px <- as.integer(value)
      }
    }
  ),
  public = list(
    #' @field region_map Optional matrix of ROI values on the panel's display grid, used for repel placement.
    region_map = NULL,

    #' @field addl_args a named list of additional argument to be passed to geom_text/geom_label at render
    addl_args = NULL,

    #' @description create a new ggbrain_label object
    #' @param data a data.frame containing labels to be printed on the panel. Must contain dim1, dim2, n, and the columns used by the mapping.
    #'   The dim1 and dim2 columns control where the labels will appear on the panel
    #' @param geom The geom type to be plotted. One of text, label, text_repel, or label_repel.
    #' @param image A string specifying the image to which these labels pertain
    #' @param mapping A [ggplot2::aes()] mapping for label and optional color.
    #' @param label_column the column in \code{data} that should be drawn as labels on the plot
    #' @param min_px the minimum number of pixels on a slice required to display label. Default: 1
    #' @param ... All other arguments that will be passed directly to geom_text or geom_label such as hjust, size, and color
    #' @param avoid_leader_lines Whether to check straight leader lines for obstruction when placing repelled labels.
    initialize = function(data = NULL, geom="text", image = NULL, mapping = NULL, min_px = NULL, ..., avoid_leader_lines = FALSE, label_column = NULL) {
      checkmate::assert_flag(avoid_leader_lines)
      private$pvt_avoid_leader_lines <- avoid_leader_lines
      self$addl_args <- list(...)
      if (is.character(mapping)) {
        checkmate::assert_string(mapping)
        mapping <- ggplot2::aes(label = !!rlang::sym(mapping))
      }
      self$mapping <- mapping %||% ggplot2::aes()
      if (!is.null(label_column)) {
        if (!is.null(mapping$label)) stop("Supply either aes(label = ...) or label_column.", call. = FALSE)
        self$label_column <- label_column
      }
      self$data <- data
      if (!is.null(min_px)) self$min_px <- min_px

      checkmate::assert_string(geom)
      checkmate::assert_subset(geom, c("text", "label", "text_repel", "label_repel"))
      private$pvt_geom <- geom
      if (!is.null(image)) self$image <- image
    },

    #' @description add this text layer to an existing ggplot object
    #' @param base_gg the ggplot object to which we add the layer
    add_to_gg = function(base_gg) {
      # if no data are provided, then there is nothing to label
      if (is.null(private$pvt_data)) return(base_gg)
      checkmate::assert_class(base_gg, "gg")

      df <- private$pvt_data
      mapped <- private$pvt_aesthetics
      df$.ggbrain_label <- mapped$label
      args <- self$addl_args
      mapping <- ggplot2::aes(x = !!rlang::sym("dim1"), y = !!rlang::sym("dim2"),
                              label = !!rlang::sym(".ggbrain_label"))
      if (!is.null(self$mapping$colour)) {
        if (!is.null(args$color) || !is.null(args$colour)) {
          stop("Supply either a fixed color or aes(color = ...).", call. = FALSE)
        }
        df$.ggbrain_color <- mapped$color
        mapping$colour <- ggplot2::aes(color = !!rlang::sym(".ggbrain_color"))$colour
      }
      df <- df[df$n >= self$min_px, , drop = FALSE]
      args$na.rm <- TRUE
      if (private$pvt_geom %in% c("text_repel", "label_repel") &&
          is.matrix(self$region_map) && "value" %in% names(df) && nrow(df) &&
          !any(c("position", "nudge_x", "nudge_y", "stat") %in% names(args))) {
        labels <- mapped$label
        values <- private$pvt_data$value[!is.na(labels) & nzchar(as.character(labels))]
        placement <- region_repel_positions(df, ".ggbrain_label", self$region_map, values, args,
                                            private$pvt_avoid_leader_lines)
        args$nudge_x <- placement$x - placement$anchor_x
        args$nudge_y <- placement$y - placement$anchor_y
        df$dim1 <- placement$anchor_x
        df$dim2 <- placement$anchor_y
      }
      
      geom <- do.call(paste0("geom_", private$pvt_geom), c(list(data = df, mapping = mapping), args))
      if (!is.null(self$mapping$colour)) {
        geom <- list(geom, ggplot2::labs(colour = rlang::as_label(self$mapping$colour)))
      }
      base_gg + geom
    }
  )
)

# Patchwork assembles independently built ggplots. Give their label colors
# common limits using only regions that contribute visible text.
shared_region_color_scale <- function(labels_by_slice) {
  if (length(labels_by_slice) < 2L) return(NULL)
  colors <- dplyr::bind_rows(lapply(labels_by_slice, function(labels) {
    dplyr::bind_rows(lapply(labels, function(label) label$mapped_colors))
  }))[["color"]]
  if (!length(colors)) return(NULL)
  if (is_discrete_colour(colors)) {
    limits <- if (is.factor(colors)) levels(droplevels(colors)) else sort(unique(as.character(colors)))
  } else {
    colors <- colors[is.finite(colors)]
    if (!length(colors)) return(NULL)
    limits <- range(colors)
  }
  if (length(limits)) ggplot2::lims(colour = limits)
}

#' S3 method to support adding ggbrain_label objects to an existing ggplot object
#' @param object the \code{ggbrain_label} object to be added to an existing ggplot
#' @param plot the ggplot object
#' @param object_name not used, but required by ggplot_add
#' @param ... additional arguments, not currently used
#' @return A modified \code{ggplot} object with the label layer added.
#' @importFrom ggplot2 ggplot_add
#' @export
ggplot_add.ggbrain_label <- function(object, plot, object_name, ...) {
  object$add_to_gg(plot) # adds the layer to the extant plot
}
