#' Resolve all entries of @style into the rectangular @style_other grid and
#' the line list @style_lines in a single batched pass.
#'
#' See test-style-resolution.R for the equivalent per-row reference loop.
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
