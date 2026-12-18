# Only styles distinguish a whole-column rule (NULL) from explicit rows.
# All other callers need concrete row positions. Column labels are matched
# in selector order for styling and in table order for other operations.
resolve_selection <- function(x, i, j, style = FALSE, default = NULL) {
  # Formatting and rotation can also select components like captions.
  # The special selectors groupi and ~groupi still target displayed rows.
  components <- default
  if (!is.null(default) && (!is.null(i) || !is.null(j))) {
    if (is.character(i) && !identical(i, "groupi") && !identical(i, "~groupi")) {
      components <- i
      i <- NULL
    } else {
      components <- "cells"
    }
  }
  list(
    i = if (style && is.null(i)) NULL else sanitize_i(i, x, allow_empty_groups = !is.null(default)),
    j = sanitize_j(j, x, ordered = style),
    components = components
  )
}

sanitize_i <- function(i, x, allow_empty_groups) {
  if (is.null(i)) return(seq_len(nrow(x)))
  if (is.matrix(i) && is.logical(i)) {
    if (nrow(i) != nrow(x) || ncol(i) != ncol(x)) {
      stop("Logical matrix dimensions must match the table.", call. = FALSE)
    }
    return(i)
  }
  if (is.character(i)) {
    assert_choice(i, choice = c("caption", "colnames", "groupi", "~groupi", "groupj", "notes"))
    if (identical(i, "groupi")) {
      i <- x@group_index_i
      if (!length(i) && !allow_empty_groups) {
        stop("No grouping index found. Please use `group_tt()` first.", call. = FALSE)
      }
    } else if (identical(i, "~groupi")) {
      i <- setdiff(seq_len(nrow(x)), x@group_index_i)
    } else if (identical(i, "groupj")) {
      groups <- nrow(x@group_data_j)
      if (!groups) {
        stop("No column grouping found. Please use `group_tt(j = ...)` first.", call. = FALSE)
      }
      i <- 1L - seq_len(groups) - as.integer(length(names(x)) > 0)
    } else if (identical(i, "colnames")) {
      if (!length(colnames(x))) {
        stop("No column names found. Please set column names first.", call. = FALSE)
      }
      i <- 0
    }
  }
  assert_numeric(i, name = "i")
  if (anyNA(i)) stop("`i` must not contain missing values.", call. = FALSE)
  i
}

# Expand every occurrence in selector order, including duplicate labels.
column_positions <- function(j, labels) {
  if (!anyDuplicated(labels)) return(match(j, labels))
  unlist(lapply(j, function(name) which(labels == name)), use.names = FALSE)
}

sanitize_j <- function(j, x, ordered = FALSE) {
  if (is.null(j)) return(seq_len(ncol(x)))
  # One string is a regex. Multiple strings are exact labels.
  labels <- if (is.character(j) && length(j)) colnames(x)
  if (!is.null(labels)) {
    if (length(j) == 1L) {
      out <- grep(j, labels, perl = TRUE)
      if (length(out) == 0) {
        stop(sprintf("No columns match the pattern: %s", j), call. = FALSE)
      }
      return(out)
    }
    bad <- setdiff(j, labels)
    if (length(bad)) {
      stop(sprintf("Missing columns: %s", paste(bad, collapse = ", ")), call. = FALSE)
    }
    return(if (ordered) column_positions(j, labels) else which(labels %in% j))
  }

  assert_integerish(j, lower = 1, upper = ncol(x))
  if (anyNA(j)) stop("`j` must not contain missing values.", call. = FALSE)
  j
}

# Resolve displayed body rows to source positions only when values are needed.
# Formatting supplies sorted, unique rows. Styling preserves selection order,
# including repeated rows and columns. Each caller validates its own results.
evaluate_selection <- function(x, i, j, fn, working = NULL, source = NULL) {
  if (!length(j)) return(list())
  is_table <- inherits(x, "tinytable")
  if (is.null(source)) source <- if (is_table) x@data else x
  body <- if (is_table) x@index_body else seq_len(nrow(source))
  mask <- is.matrix(i) && is.logical(i)
  if (!mask) {
    idx <- if (is.null(i)) seq_along(body) else match(i, body, nomatch = 0L)
    idx <- idx[idx > 0L]
    if (!length(idx)) return(list())
  }

  # During formatting, group labels are still stored separately. At style
  # time the working data already includes them.
  displayed <- !is.null(working) && nrow(working) != length(body)
  cols <- unique(j)
  counts <- tabulate(match(j, cols), nbins = length(cols))
  results <- vector("list", length(cols))
  n <- 0L
  for (k in seq_along(cols)) {
    col <- cols[k]
    if (mask) {
      idx <- which(i[body, col])
      if (!length(idx)) next
    }
    pos <- if (counts[k] > 1L) rep(idx, counts[k]) else idx
    rows <- body[pos]
    original <- source[[col]][pos]
    vec <- if (is.null(working)) {
      original
    } else {
      working[[col]][if (displayed) rows else pos]
    }
    n <- n + 1L
    results[n] <- list(fn(vec = vec, rows = rows, col = col, original = original, idx = pos))
  }
  results[seq_len(n)]
}
