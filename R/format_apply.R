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

  if (is.matrix(i) || !nrow(x@group_data_j)) return(x)
  data_slot <- x@group_data_j
  rows <- if ("groupj" %in% components) {
    seq_len(nrow(data_slot))
  } else {
    intersect(i + x@nhead, seq_len(nrow(data_slot)))
  }
  x@group_data_j <- update_group_data_cells(data_slot, rows, unique(j), format_fn, ...)
  return(x)
}

apply_colnames <- function(x, i, j, format_fn, components, ...) {
  if (!length(j)) return(x)
  if ("colnames" %in% components || (!is.matrix(i) && 0 %in% i)) {
    if (!length(colnames(x))) return(x)
    j <- unique(j)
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

  # User formatters must not silently fall back to unformatted data.
  call_formatter <- function(vec, col, ...) {
    tryCatch({
      value <- format_fn(vec = vec, ...)
      if (length(value) && !length(value) %in% c(1L, length(vec))) {
        stop("Expected one value or one per selected row.")
      }
      value
    }, error = function(e) {
      # Numeric sprintf conversions may deliberately skip text columns.
      if (identical(format_fn, format_vector_sprintf) && !is.numeric(vec)) return(NULL)
      stop("Formatting column ", col, " failed: ", conditionMessage(e), call. = FALSE)
    })
  }

  # Apply formatting to specified components only
  headers <- attr(j, "header_columns") %||% j
  x <- apply_colnames(x, i, headers, format_fn, components = components, ...)
  x <- apply_group_j(x, i, headers, format_fn, components = components, ...)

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
        tmp <- call_formatter(x@group_data_i[idx_group, col], col, ...)
        if (length(tmp) > 0) {
          x@group_data_i[idx_group, col] <- tmp
        }
      }
    }

    format_column <- function(vec, rows, col, original, idx) {
      formatted <- call_formatter(vec, col, vec_original = original, ...)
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
      if (is.factor(result$values) && is.character(out[[col]])) {
        result$values <- as.character(result$values)
      }
      # Class-specific replacement (Date, factor, integer64) can reject text.
      if (is.character(result$values) && is.object(out[[col]])) {
        out[[col]] <- as.character(out[[col]])
      }
      # Preserve grouping information while the numeric formatter and its
      # selected cells are known. Only interactive HTML needs this hint.
      if (identical(format_fn, format_vector_numeric) && inherits(x, "tinytable") &&
          length(x@html_interactive) && identical(list(...)$num_mark_big, ".") &&
          any(grepl(".", result$values, fixed = TRUE))) {
        x@html_interactive$grouped[col] <- TRUE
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
