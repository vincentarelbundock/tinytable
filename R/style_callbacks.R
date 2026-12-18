assert_style_vector <- function(value, prop, len, label = NULL) {
  if (!is.null(label)) {
    if (!is.null(dim(value))) stop(label, " must be a vector.", call. = FALSE)
    # Bare NA is logical even when used to leave color or font size unchanged.
    if (is.logical(value) && all(is.na(value))) {
      return(assert_length(value, len = len, name = label))
    }
  } else {
    label <- prop
  }
  check <- switch(prop,
    color = , background = assert_character,
    fontsize = assert_numeric,
    assert_logical
  )
  check(value, name = label)
  assert_length(value, len = len, name = label)
}

# Add cell settings separately so literal values retain their usual recycling
# and whole-column settings remain compact.
append_style_callbacks <- function(x, settings, selection, callbacks) {
  per_column <- function(vec, rows, col, ...) {
    cells <- settings[rep(NA_integer_, length(rows)), , drop = FALSE]
    cells$i <- rows
    cells$j <- col
    cells$tabularray <- ""
    for (prop in names(callbacks)) {
      value <- callbacks[[prop]](vec)
      label <- sprintf("%s function result in column %s (%s)", prop, col, names(x@data)[col])
      assert_style_vector(value, prop, c(1L, length(rows)), label)
      cells[[prop]] <- as.vector(value)
    }
    cells
  }
  extra <- evaluate_selection(x, selection$i, selection$j, per_column)
  do.call(rbind, c(list(settings), extra))
}
