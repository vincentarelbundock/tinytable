#' Convert delimiter-based column names to named list
#'
#' @keywords internal
#' @noRd
j_delim_to_named_list <- function(x, j) {
  nm <- x@names

  # strsplit drops a terminal empty field.
  trailing <- endsWith(nm, j)
  nm[trailing] <- paste0(nm[trailing], " ")

  # Find which columns contain the delimiter
  indices <- grepl(j, nm, fixed = TRUE)

  if (!any(indices)) {
    return(list(colnames = nm, groupnames = NULL))
  }

  # For columns with delimiters, parse the hierarchical structure
  grouped_cols <- nm[indices]

  # Split each column name by the delimiter to get all levels
  split_names <- strsplit(grouped_cols, j, fixed = TRUE)
  split_lengths <- lengths(split_names)

  if (length(unique(split_lengths)) > 1) {
    delim_counts <- split_lengths - 1
    details <- paste(
      sprintf("%s (%d)", grouped_cols, delim_counts),
      collapse = ", "
    )
    stop(
      sprintf(
        "Each column name must have the same number of delimiters. Got: %s.",
        details
      ),
      call. = FALSE
    )
  }
  max_levels <- max(lengths(split_names))

  # Build the nested grouping structure from the outermost level down
  groupings <- list()
  current_colnames <- nm

  cols <- which(indices)
  parts <- do.call(rbind, split_names)
  # Equal labels on opposite sides of a gap must not span the gap.
  # Preserve shared headings across the whole table (#543).
  common_root <- length(cols) == length(nm) && length(unique(parts[, 1L])) == 1L
  breaks <- c(TRUE, diff(cols) != 1L)
  for (level in seq_len(max_levels)) {
    labels <- parts[, level]
    breaks <- breaks | c(TRUE, labels[-1L] != labels[-length(labels)])
    shared <- common_root && level < max_levels && length(unique(labels)) == 1L
    runs <- if (shared) list(cols) else split(cols, cumsum(breaks))
    names(runs) <- if (shared) labels[1L] else labels[breaks]
    keep <- nzchar(names(runs)) & (level < max_levels | lengths(runs) > 1L)
    if (any(keep)) groupings[[length(groupings) + 1L]] <- runs[keep]
  }
  current_colnames[cols] <- parts[, max_levels]
  current_colnames[cols[!nzchar(parts[, max_levels])]] <- " "

  out <- list(colnames = current_colnames, groupnames = groupings)
  return(out)
}

#' Validate and process group indices
#'
#' @keywords internal
#' @noRd
sanitize_group_index <- function(idx, hi, orientation, warn = TRUE) {
  if (is.null(idx)) {
    return(idx)
  }
  assert_list(idx, named = TRUE)
  for (k in seq_along(idx)) {
    n <- names(idx)[k]
    if (orientation == "row") {
      assert_integerish(idx[[k]], len = 1, lower = 1, upper = hi, name = n)
    } else {
      assert_integerish(idx[[k]], lower = 1, upper = hi, name = n)
    }
  }
  # allow duplicated indices for consecutive rows
  # if (anyDuplicated(unlist(idx)) > 0) stop("Duplicate group indices.", call. = FALSE)
  out <- lapply(seq_along(idx), function(k) {
    v <- sort(unique(idx[[k]]))
    span <- min(v):max(v)
    # spans must be contiguous; warn instead of silently swallowing interior columns
    if (isTRUE(warn) && length(v) != length(span)) {
      warning(
        sprintf(
          "Group \"%s\": requested %ss (%s) are not contiguous. The label will span %ss %d to %d.",
          names(idx)[k],
          orientation,
          paste(idx[[k]], collapse = ", "),
          orientation,
          min(v),
          max(v)
        ),
        call. = FALSE
      )
    }
    span
  })
  names(out) <- names(idx)
  return(out)
}

#' Convert vector to list format for grouping
#'
#' @keywords internal
#' @noRd
sanitize_group_vec2list <- function(vec) {
  if (is.factor(vec)) {
    vec <- as.character(vec)
  }
  rle_result <- rle(vec)
  idx <- cumsum(c(1, utils::head(rle_result$lengths, -1)))
  idx <- as.list(idx)
  names(idx) <- rle_result$values
  return(idx)
}
