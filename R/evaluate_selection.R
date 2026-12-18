# Resolve displayed body rows to source positions only when values are needed.
# Formatting supplies sorted, unique rows. Styling preserves selection order,
# including repeated rows and columns. Each caller validates its own results.
evaluate_selection <- function(x, i, j, fn, working = NULL, source = NULL) {
  if (!length(j) || !length(i)) return(list())
  is_table <- inherits(x, "tinytable")
  if (is.null(source)) source <- if (is_table) x@data else x
  body <- if (is_table) x@index_body else seq_len(nrow(source))
  mask <- is.matrix(i) && is.logical(i)
  if (!mask) {
    idx <- if (isTRUE(attr(i, "null"))) seq_along(body) else match(i, body, nomatch = 0L)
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
