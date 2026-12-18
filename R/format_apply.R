apply_caption <- function(x, format_fn, source = "original", ...) {
  if (!inherits(x, "tinytable")) {
    return(x)
  }
  x@caption <- format_fn(x@caption, ...)
  return(x)
}

apply_notes <- function(x, format_fn, ...) {
  if (!inherits(x, "tinytable")) {
    return(x)
  }

  for (idx in seq_along(x@notes)) {
    n <- x@notes[[idx]]
    if (is.character(n) && length(n) == 1) {
      x@notes[[idx]] <- format_fn(n, ...)
    } else if (is.list(n) && "text" %in% names(n)) {
      n$text <- format_fn(n$text, ...)
      x@notes[[idx]] <- n
    }
  }
  return(x)
}

update_group_data_cells <- function(data_slot, rows, cols, format_fn, ...) {
  for (row in rows) {
    for (col in cols) {
      current_value <- data_slot[row, col]
      if (!is.na(current_value) && trimws(current_value) != "") {
        formatted_value <- format_fn(current_value, ...)
        if (!is.null(formatted_value)) {
          data_slot[row, col] <- formatted_value
        }
      }
    }
  }
  return(data_slot)
}

apply_group_j <- function(x, i, j, format_fn, components, ...) {
  if (!inherits(x, "tinytable")) {
    return(x)
  }

  if (!"groupj" %in% components && !any(i < 0, na.rm = TRUE)) {
    return(x)
  }

  data_slot <- x@group_data_j

  if ("groupj" %in% components) {
    data_slot <- update_group_data_cells(
      data_slot,
      rows = seq_len(nrow(data_slot)),
      cols = seq_len(ncol(data_slot)),
      format_fn = format_fn,
      ...
    )
  } else {
    i_idx <- i[i < 0 & !is.na(i)]
    i_idx <- i_idx - min(i_idx) + 1
    data_slot <- update_group_data_cells(
      data_slot,
      rows = i_idx,
      cols = j,
      format_fn = format_fn,
      ...
    )
  }

  x@group_data_j <- data_slot
  return(x)
}

apply_colnames <- function(x, i, j, format_fn, components, ...) {
  if ("colnames" %in% components) {
    colnames(x) <- format_fn(colnames(x), ...)
  } else if (!is.matrix(i) && 0 %in% i) {
    formatted <- format_fn(colnames(x)[j], ...)
    if (length(formatted) == length(j)) {
      colnames(x)[j] <- formatted
    }
  }
  return(x)
}

# Global dispatcher function for applying formatting functions
apply_format <- function(
  x,
  i,
  j,
  format_fn,
  components = NULL,
  inherit_class = NULL,
  original_data = TRUE,
  original = NULL,
  ...
) {
  if (is.character(components)) {
    if ("all" %in% components) {
      components <- c(
        "colnames",
        "caption",
        "notes",
        "~groupi",
        "groupi",
        "groupj",
        "cells"
      )
    }
  }

  if (identical(components, "groupi")) {
    i <- x@group_index_i
  }

  if (inherits(x, "tinytable")) {
    out <- x@data_body
    ori <- x@data
  } else {
    out <- x
    # `original` preserves the raw input for data frames / vectors, which do
    # not carry their pre-formatting data the way tinytable objects do
    ori <- if (is.null(original)) x else original
  }

  # Apply formatting to specified components only
  x <- apply_colnames(x, i, j, format_fn, components = components, ...)
  x <- apply_group_j(x, i, j, format_fn, components = components, ...)

  if ("caption" %in% components) {
    x <- apply_caption(x, format_fn, ...)
  }
  if ("notes" %in% components) {
    x <- apply_notes(x, format_fn, ...)
  }

  if (
    is.null(components) || any(c("cells", "groupi", "~groupi") %in% components)
  ) {
    # Apply to specific cells
    # Filter columns based on inherits argument and original data
    j_filtered <- j

    if (inherits(x, "tinytable")) {
      classref <- x@data
    } else {
      classref <- out
    }

    if (length(j) == 0) {
      j_filtered <- integer(0)
    } else if (is.character(inherit_class)) {
      j_filtered <- j[sapply(j, function(col) {
        inherits(classref[[col]], inherit_class)
      })]
    } else if (is.function(inherit_class)) {
      j_filtered <- j[sapply(j, function(col) inherit_class(classref[[col]]))]
    }

    if (!is.matrix(i)) i <- sort(unique(i))

    # group i
    if (inherits(x, "tinytable") && length(x@group_index_i)) {
      for (col in j_filtered) {
        idx_group <- if (is.matrix(i)) {
          which(i[x@group_index_i, col])
        } else {
          which(x@group_index_i %in% i)
        }
        if (!length(idx_group)) next
        tmp <- tryCatch(
          format_fn(x@group_data_i[idx_group, col], ...),
          error = function(e) NULL
        )
        if (length(tmp) > 0) {
          x@group_data_i[idx_group, col] <- tmp
        }
      }
    }

    format_column <- function(vec, rows, col, original, idx) {
      formatted <- tryCatch(
        format_fn(vec = vec, vec_original = original, ...),
        error = function(e) NULL
      )
      if (length(formatted)) {
        list(col = col, idx = idx, values = formatted)
      }
    }
    columns <- evaluate_selection(
      x, i, unique(j_filtered), format_column,
      working = if (!original_data) out,
      source = ori
    )
    for (result in columns) {
      if (is.null(result)) next
      col <- result$col
      # Factors and integer64 columns cannot hold arbitrary formatted text.
      if (is.character(result$values) && inherits(out[[col]], c("factor", "integer64"))) {
        out[[col]] <- as.character(out[[col]])
      }
      out[result$idx, col] <- result$values
    }

    if (inherits(x, "tinytable")) {
      x@data_body <- out
    } else {
      x <- out
    }
  }

  return(x)
}
