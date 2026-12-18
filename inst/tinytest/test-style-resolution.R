source("helpers.R")

style_resolution_props <- c(
  "bold", "italic", "underline", "strikeout", "monospace", "smallcap",
  "align", "alignv", "color", "background", "fontsize", "indent",
  "html_css", "colspan", "rowspan"
)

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
  for (prop in style_resolution_props) {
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


make_style_rect <- function() {
  rect <- expand.grid(i = c(0L, 1L, 2L), j = 1:3)
  for (col in style_resolution_props) {
    rect[[col]] <- NA
  }
  rect
}

make_style_settings <- function() {
  data.frame(
    i = c(NA, 1, 2, NA, 1, 2),
    j = c(1, NA, 2, NA, 3, 3),
    bold = c(TRUE, NA, FALSE, NA, TRUE, NA),
    italic = c(NA, TRUE, NA, NA, FALSE, NA),
    underline = NA,
    strikeout = NA,
    monospace = NA,
    smallcap = NA,
    align = c(NA, "l", NA, NA, NA, NA),
    alignv = NA,
    color = c("red", NA, "blue", NA, "green", NA),
    background = c(NA, "yellow", NA, NA, NA, NA),
    fontsize = c(NA, 1.2, NA, NA, 0.9, NA),
    indent = c(NA, NA, 2, NA, NA, NA),
    html_css = c(NA, NA, NA, NA, NA, "font-feature-settings: 'tnum'"),
    colspan = NA,
    rowspan = NA,
    line = c(NA, "b", "t", "b", "l", NA),
    line_color = c(NA, "red", "blue", "gray", "black", NA),
    line_width = c(NA, 0.1, 0.2, 0.4, 0.3, NA),
    line_type = c(NA, "dashed", NA, "dotted", NA, NA),
    line_trim = c(NA, "lr", NA, NA, NA, NA),
    stringsAsFactors = FALSE
  )
}

resolve_styles_reference <- function(rect, settings) {
  other <- rect
  lines <- data.frame()
  for (idx in seq_len(nrow(settings))) {
    row <- settings[idx, , drop = FALSE]
    other <- apply_style_to_rect(other, row)
    lines <- append_lines_to_rect(lines, row, rect)
  }
  list(other = other, lines = lines)
}

rect <- make_style_rect()
settings <- make_style_settings()
reference <- resolve_styles_reference(rect, settings)
resolved <- tinytable:::resolve_styles_batch(rect, settings)

expect_true(isTRUE(all.equal(reference$other, resolved$other, check.attributes = FALSE)))
expect_true(isTRUE(all.equal(reference$lines, resolved$lines, check.attributes = FALSE)))

expected_has_style <- rowSums(!is.na(reference$other[, style_resolution_props, drop = FALSE])) > 0
expect_identical(resolved$has_style, expected_has_style)

expect_true(exists("filter_style_other", envir = asNamespace("tinytable"), inherits = FALSE))
if (exists("filter_style_other", envir = asNamespace("tinytable"), inherits = FALSE)) {
  attr(resolved$other, "has_style") <- resolved$has_style
  compact <- tinytable:::filter_style_other(resolved$other, style_resolution_props)
  expected <- reference$other[expected_has_style, , drop = FALSE]

  expect_true(nrow(compact) < nrow(resolved$other))
  expect_true(isTRUE(all.equal(expected, compact, check.attributes = FALSE)))
}

empty_resolved <- tinytable:::resolve_styles_batch(rect, data.frame())
expect_identical(empty_resolved$has_style, rep(FALSE, nrow(rect)))
attr(empty_resolved$other, "has_style") <- empty_resolved$has_style
expect_identical(
  tinytable:::filter_style_other(empty_resolved$other, style_resolution_props),
  empty_resolved$other[0, , drop = FALSE]
)

# Compare interleaved wildcards, explicit duplicates, FALSE and additive lines
# against the original per-setting implementation.
set.seed(719)
for (trial in 1:12) {
  random <- settings[sample.int(nrow(settings), 24, replace = TRUE), ]
  random$i <- sample(c(NA, -1:2), 24, replace = TRUE)
  random$j <- sample(c(NA, 1:3), 24, replace = TRUE)
  random$bold <- sample(c(NA, TRUE, FALSE), 24, replace = TRUE)
  random$line <- sample(c("b", "t", NA), 24, replace = TRUE)
  grid <- expand.grid(i = c(0L, -1L, 1:2), j = 1:3)
  for (prop in style_resolution_props) grid[[prop]] <- NA
  expected <- resolve_styles_reference(grid, random)
  actual <- tinytable:::resolve_styles_batch(grid, random)
  expect_true(isTRUE(all.equal(expected$other, actual$other, check.attributes = FALSE)))
  expect_true(isTRUE(all.equal(expected$lines, actual$lines, check.attributes = FALSE)))
  expect_identical(actual$has_style, rowSums(!is.na(expected$other[, style_resolution_props])) > 0)
}

# A batch must preserve row order and stop at callbacks and output filters.
tab <- tt(head(iris))
for (r in c(3, 1, 3)) tab <- style_tt(tab, i = r, j = 1, bold = TRUE)
tab <- style_tt(tab, i = 3, j = 1, bold = FALSE, output = "html")
tab <- style_tt(tab, i = 2, j = 1, bold = TRUE)
html <- build_tt(tab, "html")
expect_equal(html@style$i[!is.na(html@style$bold)], c(3, 1, 3, 3, 2))
expect_false(html@style_other$bold[html@style_other$i == 3 & html@style_other$j == 1])
sparse <- build_tt(tab, "typst")
expect_true(sparse@style_other$bold[sparse@style_other$i == 3 & sparse@style_other$j == 1])
expect_true(nrow(sparse@style_other) < (nrow(tab) + 1) * ncol(tab))
hook <- function(x) {
  attr(x, "grid_size") <- nrow(x@style_other)
  x
}
dense <- build_tt(style_tt(tab, i = 4, j = 1, finalize = hook), "typst")
expect_equal(attr(dense, "grid_size"), (nrow(tab) + 1) * ncol(tab))
bad <- style_tt(tab, i = 1, j = 1, bold = c(TRUE, FALSE)) |> style_tt(i = 2, j = 1, bold = TRUE)
expect_error(build_tt(bad, "typst"), "bold")
whole <- build_tt(style_tt(tt(iris), j = 2:4, bold = TRUE), "html")
expect_equal(length(which(whole@style$bold)), 3L)
