# Approximate the straight leader by the ray from the anchor to the label center.
repel_leader_box <- function(x, y, half_x, half_y, ax, ay, draw_line) {
  dx <- x - ax
  dy <- y - ay
  fraction <- pmax(0, 1 - 1 / pmax(abs(dx) / half_x, abs(dy) / half_y))
  data.frame(x, y, half_x, half_y, ax, ay, draw_line, row.names = NULL,
             dx = dx * fraction * draw_line, dy = dy * fraction * draw_line)
}

# ggrepel can exchange two boxes when their center-to-anchor segments cross.
repel_leaders_cross <- function(a, b) {
  dx <- b$ax - a$ax
  dy <- b$ay - a$ay
  ux <- a$x - a$ax
  uy <- a$y - a$ay
  vx <- b$x - b$ax
  vy <- b$y - b$ay
  side_a <- dx * uy - dy * ux
  side_b <- dx * vy - dy * vx
  det <- ux * vy - uy * vx
  side_a * (side_a - det) < 0 & side_b * (side_b - det) < 0
}

# A segment and an axis-aligned rectangle intersect if their projections
# overlap on x, y, and the normal to the segment. Either argument can be a
# single row compared with many rows, including horizontal or vertical lines.
repel_leader_hits <- function(line, box) {
  rx <- box$x - line$ax
  ry <- box$y - line$ay
  (line$dx != 0 | line$dy != 0) &
    abs(rx - line$dx / 2) <= box$half_x + abs(line$dx) / 2 &
    abs(ry - line$dy / 2) <= box$half_y + abs(line$dy) / 2 &
    abs(line$dx * ry - line$dy * rx) <= abs(line$dy) * box$half_x + abs(line$dx) * box$half_y
}

# Choose starting positions in display pixels. ggrepel measures the final text
# boxes on the graphics device and draws the segments back to the anchors.
region_repel_positions <- function(df, label_column, region_map, values, args, avoid_leader_lines = FALSE) {
  pos <- data.frame(anchor_x = df$dim1, anchor_y = df$dim2, x = df$dim1, y = df$dim2)
  labels <- as.character(df[[label_column]])
  visible <- which(!is.na(labels) & nzchar(labels))
  if (!length(visible)) return(pos)

  # Bound the search cost on resampled slices. A cell is occupied if any of
  # its pixels belongs to a named ROI, including those smaller than min_px.
  stride <- ceiling(max(dim(region_map)) / 128)
  dims <- ceiling(dim(region_map) / stride)
  occupied <- matrix(0, dims[1L], dims[2L])
  pixels <- arrayInd(which(region_map %in% values), dim(region_map))
  occupied[ceiling(pixels / stride)] <- 1
  xs <- pmin((seq_len(dims[1L]) - 0.5) * stride + 0.5, nrow(region_map))
  ys <- pmin((seq_len(dims[2L]) - 0.5) * stride + 0.5, ncol(region_map))

  direction <- if (is.null(args$direction)) "both" else match.arg(args$direction, c("both", "x", "y"))
  size <- rep_len(if (is.null(args$size)) 3.88 else args$size, nrow(df))
  lines <- strsplit(labels, "\n", fixed = TRUE)
  widths <- vapply(lines, function(s) max(c(0L, nchar(s, type = "width"))), integer(1))
  check_leaders <- avoid_leader_lines && length(visible) > 1L &&
    !any(args$segment.curvature != 0, na.rm = TRUE) && !isTRUE(as.numeric(args$min.segment.length) == Inf)
  if (check_leaders) {
    segment_colour <- args$segment.colour
    if (is.null(segment_colour)) segment_colour <- args$segment.color
    draw_line <- rep(TRUE, nrow(df))
    if (!is.null(segment_colour)) draw_line <- rep_len(!segment_colour %in% c(NA, "transparent"), nrow(df))
    if (!is.null(args$segment.alpha)) draw_line <- draw_line & rep_len(!args$segment.alpha %in% 0, nrow(df))
    check_leaders <- any(draw_line[visible])
    alternatives <- vector("list", nrow(df))
    half_width <- half_height <- rep(stride / 2, nrow(df))
  }
  placement_order <- visible[order(widths[visible], decreasing = TRUE)]

  # Place wider labels first. Estimate their footprint for a typical panel
  # before ggrepel knows the device size and reserve each selected rectangle.
  for (i in placement_order) {
    x <- pos$anchor_x[i]
    y <- pos$anchor_y[i]
    # A crescent or disconnected ROI can have its centroid outside the ROI.
    if (!isTRUE(region_map[round(x), round(y)] == df$value[i])) {
      roi <- which(region_map == df$value[i], arr.ind = TRUE)
      if (nrow(roi)) {
        nearest <- which.min((roi[, 1L] - x)^2 + (roi[, 2L] - y)^2)
        pos$anchor_x[i] <- x <- roi[nearest, 1L]
        pos$anchor_y[i] <- y <- roi[nearest, 2L]
      }
    }

    # Approximate one em as 3% of a typical panel at the default text size.
    em <- max(dims) * 0.03 * size[i] / 3.88
    if (!is.finite(em)) em <- 0
    half <- ceiling(em * c(0.3 * widths[i] + 0.4, 0.6 * length(lines[[i]]) + 0.3))
    half <- pmax(0, pmin(half, floor((dims - 1) / 2)))
    window <- 2 * half + 1
    # The box mean times its area is the number of obstructed cells.
    counts <- imager::boxblur_xy(imager::as.cimg(occupied), window[1L], window[2L])
    counts <- matrix(round(counts * prod(window)), dims[1L], dims[2L])
    ix <- if (direction == "y") which.min(abs(xs - x)) else seq(1 + half[1L], dims[1L] - half[1L])
    iy <- if (direction == "x") which.min(abs(ys - y)) else seq(1 + half[2L], dims[2L] - half[2L])
    counts <- counts[ix, iy, drop = FALSE]
    choices <- which(counts == min(counts), arr.ind = TRUE)
    cx <- ix[choices[, 1L]]
    cy <- iy[choices[, 2L]]
    distance <- sqrt((xs[cx] - x)^2 + (ys[cy] - y)^2)
    best <- which.min(distance)
    if (check_leaders) {
      half_width[i] <- (half[1L] + 0.5) * stride
      half_height[i] <- (half[2L] + 0.5) * stride
    }
    if (check_leaders && min(counts) == 0) {
      # Keep only unobstructed alternatives whose leader is at most 15% of a
      # panel length longer than the initial one. Honor single-axis nudges.
      nearby <- which(distance <= distance[best] + 0.15 * max(dim(region_map)))
      alternatives[[i]] <- data.frame(x = if (direction == "y") x else xs[cx[nearby]],
                                      y = if (direction == "x") y else ys[cy[nearby]],
                                      row.names = NULL)
    }
    cell_x <- cx[best]
    cell_y <- cy[best]
    pos$x[i] <- if (direction == "y") x else xs[cell_x]
    pos$y[i] <- if (direction == "x") y else ys[cell_y]
    used_x <- seq(max(1, cell_x - half[1L]), min(dims[1L], cell_x + half[1L]))
    used_y <- seq(max(1, cell_y - half[2L]), min(dims[2L], cell_y + half[2L]))
    occupied[used_x, used_y] <- 1
  }
  if (!check_leaders) return(pos)
  boxes <- repel_leader_box(pos$x, pos$y, half_width, half_height, pos$anchor_x, pos$anchor_y, draw_line)
  adjust_repel_leaders(pos, boxes, alternatives, placement_order)
}

# One repair pass. Already-clear layouts retain their original positions.
adjust_repel_leaders <- function(pos, boxes, alternatives, placement_order) {
  for (i in placement_order) {
    xy <- alternatives[[i]]
    if (is.null(xy)) next
    box <- boxes[i, ]
    others <- boxes[placement_order[placement_order != i], ]
    conflicts <- sum(repel_leader_hits(box, others)) + sum(repel_leader_hits(others, box))
    if (!conflicts) next

    candidates <- repel_leader_box(xy$x, xy$y, box$half_x, box$half_y, box$ax, box$ay,
                                   box$draw_line)
    # Only boxes or leaders within reach of this move can affect the score.
    xmin <- min(box$ax, candidates$x - box$half_x)
    xmax <- max(box$ax, candidates$x + box$half_x)
    ymin <- min(box$ay, candidates$y - box$half_y)
    ymax <- max(box$ay, candidates$y + box$half_y)
    others <- others[pmax(others$ax, others$x + others$half_x) >= xmin &
                     pmin(others$ax, others$x - others$half_x) <= xmax &
                     pmax(others$ay, others$y + others$half_y) >= ymin &
                     pmin(others$ay, others$y - others$half_y) <= ymax, ]

    hits <- integer(nrow(candidates))
    for (j in seq_len(nrow(others))) {
      other <- others[j, ]
      # Later labels and earlier repairs may have filled this candidate spot.
      overlap <- abs(candidates$x - other$x) < box$half_x + other$half_x &
        abs(candidates$y - other$y) < box$half_y + other$half_y
      hits[overlap] <- Inf
      if (!repel_leaders_cross(box, other)) hits[repel_leaders_cross(candidates, other)] <- Inf
      hits <- hits + repel_leader_hits(candidates, other) + repel_leader_hits(other, candidates)
    }
    movement <- (candidates$x - box$x)^2 + (candidates$y - box$y)^2
    best <- order(hits, movement)[1L]
    if (hits[best] < conflicts) {
      boxes[i, ] <- candidates[best, ]
      pos$x[i] <- candidates$x[best]
      pos$y[i] <- candidates$y[best]
    }
  }
  pos
}
