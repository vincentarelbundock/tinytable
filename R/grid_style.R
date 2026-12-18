style_eval_grid <- function(x) {
  # For grid formats, styling is handled inside build_eval_grid
  # This allows proper ordering of text styles before padding and background after padding
  return(x)
}


prepare_grid_style <- function(x) {
  # Use populated @style_other from build_tt()
  sty <- x@style_other

  # Return early if no styles
  if (nrow(sty) == 0) {
    return(sty)
  }

  sty <- filter_style_other(sty, STYLE_PROPS_GRID)

  # Select only the columns needed for grid styling
  sty <- sty[, c("i", "j", STYLE_PROPS_GRID), drop = FALSE]

  return(sty)
}


#' Apply text styling to table data before padding
#' @keywords internal
#' @noRd
style_grid_body <- function(x) {
  sty <- prepare_grid_style(x)

  if (nrow(sty) == 0) {
    return(x)
  }

  # Determine the styling function to use based on output type and ANSI setting
  style_string_grid <- if (isTRUE(x@ansi)) {
    style_string_ansi
  } else {
    style_string_markdown
  }

  # Work in display order. Each text formatter accepts a vector of values
  # with the same style, including values from different columns.
  ng <- nrow(x@group_data_j)
  tab <- rbind(
    if (ng) as.matrix(x@group_data_j),
    if (length(colnames(x))) colnames(x),
    as.matrix(x@data_body)
  )
  row <- sty$i + x@nhead
  pos <- row + (sty$j - 1L) * nrow(tab)
  use <- which(!is.na(tab[pos]) & nzchar(trimws(tab[pos])))
  props <- c("bold", "italic", "strikeout", "underline", "smallcap", "indent")
  if (isTRUE(x@ansi)) props <- c(props, "color")
  keys <- do.call(paste, sty[use, props, drop = FALSE])
  for (group in split(use, keys)) {
    styles <- lapply(sty[props], `[[`, group[1])
    idx <- pos[group]
    tab[idx] <- style_string_grid(tab[idx], styles)
  }

  # Only actual spans need to clear covered body cells.
  for (k in which(sty$rowspan > 1 | sty$colspan > 1)) {
    end <- min(nrow(tab), row[k] + max(1, sty$rowspan[k], na.rm = TRUE) - 1)
    last <- min(ncol(tab), sty$j[k] + max(1, sty$colspan[k], na.rm = TRUE) - 1)
    if (end <= x@nhead) next
    value <- tab[pos[k]]
    tab[max(row[k], x@nhead + 1L):end, sty$j[k]:last] <- ""
    tab[pos[k]] <- value
  }
  if (ng) x@group_data_j[] <- tab[seq_len(ng), , drop = FALSE]
  if (length(colnames(x))) colnames(x) <- unname(tab[x@nhead, ])
  x@data_body[] <- tab[x@nhead + seq_len(nrow(x)), , drop = FALSE]
  x
}

# ANSI backgrounds include the padding. Markdown ignores background colors.
style_grid_body_background <- function(tab, x, header) {
  if (!isTRUE(x@ansi)) return(tab)
  sty <- prepare_grid_style(x)
  rows <- sty$i + as.integer(header)
  use <- which(rows > 0 & rows <= nrow(tab) & !is.na(sty$background))
  for (group in split(use, sty$background[use])) {
    idx <- cbind(rows[group], sty$j[group])
    tab[idx] <- style_string_ansi(tab[idx], list(background = sty$background[group[1]]))
  }
  tab
}

###### MUST BE PLACED AFTER style_eval_grid definition
#' tinytable S4 method
#'
#' @keywords internal
setMethod(
  f = "style_eval",
  signature = "tinytable_grid",
  definition = style_eval_grid
)


#' tinytable S4 method
#'
#' @keywords internal
setMethod(
  f = "style_eval",
  signature = "tinytable_dataframe",
  definition = style_eval_grid
)


#' tinytable S4 method
#'
#' @keywords internal
setMethod(
  f = "finalize",
  signature = "tinytable_dataframe",
  definition = identity
)
