#' Apply a single style entry to the rectangular style dataframe
#' @param style_other Rectangular dataframe with all cells
#' @param style_row Single row from @style dataframe
#' @return Modified style_other dataframe
#' @keywords internal
#' @noRd
apply_style_to_rect <- function(style_other, style_row) {
  # Determine which cells this entry applies to
  if (is.na(style_row$i)) {
    # Apply to all rows
    i_vals <- unique(style_other$i)
  } else {
    i_vals <- style_row$i
  }

  if (is.na(style_row$j)) {
    # Apply to all columns
    j_vals <- unique(style_other$j)
  } else {
    j_vals <- style_row$j
  }

  # Find matching rows in style_other
  mask <- style_other$i %in% i_vals & style_other$j %in% j_vals

  # Overwrite non-NA values from style_row
  for (prop in STYLE_PROPS) {
    if (prop %in% names(style_row) && !is.na(style_row[[prop]])) {
      style_other[[prop]][mask] <- style_row[[prop]]
    }
  }

  return(style_other)
}


#' Append line style entry to the style_lines dataframe
#' @param style_lines Dataframe accumulating line entries
#' @param style_row Single row from @style dataframe
#' @param rect Full rectangular grid of (i,j) cells
#' @return Modified style_lines dataframe with new entries appended
#' @keywords internal
#' @noRd
append_lines_to_rect <- function(style_lines, style_row, rect) {
  # Skip if no line property
  if (is.na(style_row$line)) {
    return(style_lines)
  }

  # Determine which cells this line entry applies to
  if (is.na(style_row$i) && is.na(style_row$j)) {
    # Apply to all cells
    i_vals <- unique(rect$i)
    j_vals <- unique(rect$j)
  } else if (is.na(style_row$i)) {
    # Apply to all rows in these columns
    i_vals <- unique(rect$i)
    j_vals <- style_row$j
  } else if (is.na(style_row$j)) {
    # Apply to all columns in these rows
    i_vals <- style_row$i
    j_vals <- unique(rect$j)
  } else {
    # Specific cells
    i_vals <- style_row$i
    j_vals <- style_row$j
  }

  # Create new entries for all matching (i,j) combinations
  new_entries <- expand.grid(i = i_vals, j = j_vals, stringsAsFactors = FALSE)

  # Add line properties
  new_entries$line <- style_row$line
  new_entries$line_color <- if ("line_color" %in% names(style_row)) style_row$line_color else NA
  new_entries$line_width <- if ("line_width" %in% names(style_row)) style_row$line_width else NA
  new_entries$line_type <- if ("line_type" %in% names(style_row)) style_row$line_type else NA_character_
  new_entries$line_trim <- if ("line_trim" %in% names(style_row)) style_row$line_trim else NA

  # Append to style_lines
  if (nrow(style_lines) == 0) {
    return(new_entries)
  } else {
    return(rbind(style_lines, new_entries))
  }
}


#' Resolve all entries of @style into the rectangular @style_other grid and
#' the line list @style_lines in a single batched pass.
#'
#' This is functionally equivalent to (and produces value-identical output as)
#' the per-row loop:
#' ```r
#'   for (idx in seq_len(nrow(x@style))) {
#'     style_other <- apply_style_to_rect(style_other, x@style[idx,])
#'     style_lines <- append_lines_to_rect(style_lines, x@style[idx,], rect)
#'   }
#' ```
#' but is O(N + cells) instead of O(N * cells * props) by avoiding the per-row
#' full-rect mask scan. The naive loop becomes the dominant bottleneck once a
#' table accumulates more than a few hundred style_tt() entries (which is
#' common when styling individual cells for heat-map-like effects, alternating
#' row backgrounds, or per-column alignment).
#'
#' @param style_other Rectangular dataframe of (i, j, <props>) initialized with NAs
#' @param style_df @style data frame (one row per style_tt setting entry)
#' @return list(other=, lines=) with the populated data frames
#' @keywords internal
#' @noRd
resolve_styles_batch <- function(style_other, style_df) {
  n <- nrow(style_df)
  empty_lines <- data.frame(
    i = integer(0), j = integer(0),
    line = character(0),
    line_color = character(0),
    line_width = numeric(0),
    line_type = character(0),
    line_trim = character(0),
    stringsAsFactors = FALSE
  )
  if (n == 0) {
    return(list(
      other = style_other,
      lines = empty_lines,
      has_style = rep(FALSE, nrow(style_other))
    ))
  }

  # Expand only wildcard settings. Keep the source row so repeated writes
  # follow call order, even when wildcards and explicit cells interleave.
  rows <- unique(style_other$i)
  cols <- unique(style_other$j)
  i <- style_df$i
  j <- style_df$j
  src <- seq_len(n)
  if (anyNA(i) || anyNA(j)) {
    ni <- ifelse(is.na(i), length(rows), 1L)
    nj <- ifelse(is.na(j), length(cols), 1L)
    src <- rep(src, ni * nj)
    offset <- sequence(ni * nj) - 1L
    i <- i[src]
    j <- j[src]
    all_i <- is.na(i)
    all_j <- is.na(j)
    i[all_i] <- rows[1L + offset[all_i] %% length(rows)]
    j[all_j] <- cols[1L + offset[all_j] %/% ni[src[all_j]]]
  }

  # Match without allocating a rows-by-columns lookup for sparse tables.
  key <- function(i, j) match(i, rows) + (match(j, cols) - 1) * length(rows)
  target <- match(key(i, j), key(style_other$i, style_other$j))
  has_style <- logical(nrow(style_other))
  for (prop in intersect(STYLE_PROPS, names(style_df))) {
    values <- style_df[[prop]]
    if (all(is.na(values))) next
    used <- which(!is.na(values[src]) & !is.na(target))
    if (!length(used)) next
    idx <- target[used]
    style_other[[prop]][idx] <- values[src[used]]
    has_style[idx] <- TRUE
  }

  # Borders accumulate, including multiple edges of the same cell.
  style_lines <- empty_lines
  k <- which(!is.na(style_df$line[src]))
  if (length(k)) {
    style_lines <- data.frame(i = as.integer(i[k]), j = as.integer(j[k]))
    for (field in names(empty_lines)[-(1:2)]) {
      values <- style_df[[field]]
      style_lines[[field]] <- if (is.null(values)) empty_lines[[field]][NA_integer_] else values[src[k]]
    }
  }

  list(other = style_other, lines = style_lines, has_style = has_style)
}


#' Filter a rectangular @style_other grid to rows relevant for a backend
#' @keywords internal
#' @noRd
filter_style_other <- function(style_other, style_cols) {
  if (is.null(style_other) || nrow(style_other) == 0) {
    return(style_other)
  }

  style_cols <- intersect(style_cols, names(style_other))
  if (length(style_cols) == 0L) {
    return(style_other[0, , drop = FALSE])
  }

  has_style <- attr(style_other, "has_style", exact = TRUE)
  if (!is.null(has_style) && length(has_style) == nrow(style_other)) {
    style_other <- style_other[has_style, , drop = FALSE]
  }

  if (nrow(style_other) == 0) {
    return(style_other)
  }

  has_backend_style <- rowSums(!is.na(style_other[, style_cols, drop = FALSE])) > 0
  style_other[has_backend_style, , drop = FALSE]
}


# NOTE: expand_lines() and expand_style() have been removed.
# Line styles are now handled via @style_lines in build_tt()
# Other styles are handled via @style_other in build_tt()
