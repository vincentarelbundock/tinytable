# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

#' Handle deprecated arguments
#' @keywords internal
#' @noRd
handle_deprecated_args <- function(...) {
  if ("indent" %in% ...names()) {
    warning(
      'Argument `indent` is deprecated and will be removed in a future version. Use `style_tt("~group", indent = 1)` instead.',
      call. = FALSE
    )
  }
}

#' Process row-group insertion (named list `i`, or integer `i` with matrix `j`)
#'
#' `j = NULL` triggers list-to-matrix conversion in `group_tt_ij_k()`; a
#' matrix `j` is inserted as-is at the positions in `i`. Repeated calls
#' append to `@group_data_i` so row groups can be stacked.
#' @keywords internal
#' @noRd
process_group_i <- function(x, i, j = NULL) {
  k <- group_tt_ij_k(x, i, j)
  converted_from_list <- k[[3]]

  # Calculate indices and update table. Positions are sorted (ascending) by
  # group_tt_ij_k(), so each insertion shifts subsequent positions by one row.
  positions <- k[[1]]
  idx <- positions + seq_along(positions) - 1
  x@nrow <- x@nrow + length(positions)

  # Create group data frame
  group_matrix <- k[[2]]
  group_df <- as.data.frame(group_matrix, stringsAsFactors = FALSE)

  # Handle row duplication for multiple positions with single matrix row
  if (length(positions) > 1 && nrow(group_df) == 1) {
    group_df <- group_df[rep(1, length(positions)), , drop = FALSE]
  }

  # Set column names to match the table
  if (ncol(group_df) == ncol(x@data)) {
    colnames(group_df) <- colnames(x@data)
  }

  # Add to existing group data or create new
  if (nrow(x@group_data_i) == 0) {
    x@group_data_i <- group_df
  } else {
    x@group_data_i <- rbind_nocol(x@group_data_i, group_df)
  }

  # Positions refer to the table before this insertion. Move only the
  # generated spans with their labels. User styles keep display coordinates.
  if (length(x@group_index_i)) {
    shift <- function(rows) rows + findInterval(rows, positions)
    x@group_index_i <- shift(x@group_index_i)
    for (k in seq_along(x@lazy_style)) {
      if (isTRUE(attr(x@lazy_style[[k]], "tt_group_i"))) {
        x@lazy_style[[k]]$i <- shift(x@lazy_style[[k]]$i)
      }
    }
  }
  x@group_index_i <- c(x@group_index_i, idx)

  # Apply styling for list-converted group headers
  if (converted_from_list && ncol(x) > 1L) {
    x <- style_tt(x, i = idx, j = 1, colspan = ncol(x))
    attr(x@lazy_style[[length(x@lazy_style)]], "tt_group_i") <- TRUE
  }

  return(x)
}

#' Process column grouping
#' @keywords internal
#' @noRd
process_group_j <- function(x, j) {
  j <- sanitize_group_index(j, hi = ncol(x), orientation = "column")
  x@nhead <- x@nhead + 1

  # Create group row
  new_row <- rep(NA_character_, ncol(x))

  # Set group labels in appropriate columns
  for (i in seq_along(j)) {
    group_name <- names(j)[i]
    group_cols <- j[[i]]
    # Set the label in the first column of the span
    new_row[group_cols[1]] <- group_name
    # For spans > 1: set continuation columns based on output format
    # HTML needs empty strings, Typst needs repeated text
    if (length(group_cols) > 1) {
      new_row[group_cols[-1]] <- ""
    }
  }

  # Add to existing group data or create new
  if (nrow(x@group_data_j) == 0) {
    x@group_data_j <- data.frame(matrix(
      NA_character_,
      nrow = 1,
      ncol = ncol(x@data)
    ))
    colnames(x@group_data_j) <- colnames(x@data)
    x@group_data_j[1, ] <- new_row
  } else {
    new_header_row <- data.frame(matrix(
      NA_character_,
      nrow = 1,
      ncol = ncol(x@data)
    ))
    colnames(new_header_row) <- colnames(x@data)
    new_header_row[1, ] <- new_row
    x@group_data_j <- rbind_nocol(new_header_row, x@group_data_j)
  }

  return(x)
}

#' Regenerate the alignment and underline styles of every column group
#'
#' The styles are derived entirely from `@group_data_j`, and the entries this
#' function appends are tagged with a `"tt_group_j"` attribute so that a later
#' call can discard and rebuild them. `subset()` relies on this: when columns
#' are removed, the spans are re-laid out and their styles must follow, and
#' patching the stored anchors and colspans one by one is not possible because
#' a span's position depends on the spans to its left.
#' @keywords internal
#' @noRd
style_group_j <- function(x) {
  is_tagged <- vapply(
    x@lazy_style,
    function(e) isTRUE(attr(e, "tt_group_j")),
    logical(1)
  )
  x@lazy_style <- x@lazy_style[!is_tagged]

  if (nrow(x@group_data_j) == 0) {
    return(x)
  }

  n_before <- length(x@lazy_style)
  n_groups <- nrow(x@group_data_j)

  # The last group row in @group_data_j is closest to the table body, so it
  # sits at i = -1; earlier rows go to -2, -3, etc.
  for (group_idx in n_groups:1) {
    table_row_i <- -(n_groups - group_idx + 1)

    # Center the whole header row
    x <- style_tt(x, i = table_row_i, align = "c")

    spans <- parse_group_spans(as.character(x@group_data_j[group_idx, ]))

    # Duplicate labels each get their own span, alignment, and underline
    for (idx in seq_len(nrow(spans))) {
      group_cols <- spans$start[idx]:spans$end[idx]

      if (length(group_cols) > 1) {
        x <- style_tt(
          x,
          i = table_row_i,
          j = group_cols[1],
          align = "c",
          colspan = length(group_cols)
        )
      } else {
        x <- style_tt(x, i = table_row_i, j = group_cols[1], align = "c")
      }

      # Determine trimming based on column positions
      trim_left <- min(group_cols) > 1
      trim_right <- max(group_cols) < ncol(x)

      # Build trim specification
      line_trim_spec <- ""
      if (trim_left && trim_right) {
        line_trim_spec <- "lr"
      } else if (trim_left) {
        line_trim_spec <- "l"
      } else if (trim_right) {
        line_trim_spec <- "r"
      } else {
        line_trim_spec <- NULL # No trimming
      }

      x <- style_tt(
        x,
        i = table_row_i,
        j = group_cols,
        line = "b",
        line_width = 0.03,
        line_trim = line_trim_spec
      )
    }
  }

  if (length(x@lazy_style) > n_before) {
    for (k in seq.int(n_before + 1L, length(x@lazy_style))) {
      attr(x@lazy_style[[k]], "tt_group_j") <- TRUE
    }
  }

  return(x)
}

#' Process delimiter-based column grouping
#' @keywords internal
#' @noRd
process_delimiter_grouping <- function(x, j) {
  if (any(grepl(j, x@names, fixed = TRUE))) {
    j_delim <- j_delim_to_named_list(x = x, j = j)
    x@names <- j_delim$colnames

    # Apply multiple levels of grouping if they exist (in reverse order)
    if (length(j_delim$groupnames) > 0) {
      for (level_groups in rev(j_delim$groupnames)) {
        x <- process_group_j(x, level_groups)
      }
    }
    j <- NULL # Set to NULL since we've already applied the groupings
  } else {
    j <- NULL
  }
  return(list(x = x, j = j))
}

# =============================================================================
# MAIN FUNCTION
# =============================================================================

#' Spanning labels to identify groups of rows or columns
#'
#' @export
#' @inheritParams tt
#' @inheritParams style_tt
#' @param i Character vector, named list, or integer vector
#' + A character vector of labels with length equal to the number of rows in `x`
#' + A named list of row indices to group. The names of the list will be used as labels. The indices represent the position where labels should be inserted in the original table. For example,
#'   - `i=list("Hello"=5)`: insert the "Hello" label after the 4th row in the original table.
#'   - `i=list("Hello"=2, "World"=2)`: insert the two labels consecutively after the 1st row in the original table.
#'   - `i=list("Foo Bar"=0)`: insert the label in the first row after the header.
#' + Vector of positive integers: For matrix insertion: `i` specifies row positions and `j` must be a character matrix to insert in the table (see below for details).
#' @param j String, named list, or character matrix
#' - Named list of column indices to group, ex: `j=list("A"=1:2,"B"=3:6)`. The names of the list will be used as labels. See below for more examples. Note: empty labels must be a space: " ".
#' - A single string when column names include the group name as a prefix, ex: group1_column1, group1_column2, etc.
#' - Character matrix for inserting rows at positions specified by `i`. The matrix must have the same number of columns as the table, or be a single column with a number of elements that is a multiple of the table's column count (which will be automatically reshaped). Each row of the matrix matches an element
#' - Unquoted expression: Non-standard evaluation is supported. When supplying an unquoted expression, it is first evaluated in the calling environment, then in the data frame passed to `tt()`.
#' @param ... Other arguments are ignored.
#' @return An object of class `tt` representing the table.
#' @template limitations_word_markdown
#' @details
#' Use `style_tt()` to style group headers in Word, HTML, LaTeX and Typst. Markdown has limited styling support.
#' @examples
#'
#' # vector of row labels
#' dat <- data.frame(
#'   label = c("a", "a", "a", "b", "b", "c", "a", "a"),
#'   x1 = rnorm(8),
#'   x2 = rnorm(8)
#' )
#' tt(dat[, 2:3]) |> group_tt(i = dat$label)
#'
#' # named lists of labels
#' tt(mtcars[1:10, 1:5]) |>
#'   group_tt(
#'     i = list(
#'       "Hello" = 3,
#'       "World" = 8
#'     ),
#'     j = list(
#'       "Foo" = 2:3,
#'       "Bar" = 4:5
#'     )
#'   )
#'
#' dat <- mtcars[1:9, 1:8]
#' tt(dat) |>
#'   group_tt(i = list(
#'     "I like (fake) hamburgers" = 3,
#'     "She prefers halloumi" = 4,
#'     "They love tofu" = 7
#'   ))
#'
#' tt(dat) |>
#'   group_tt(
#'     j = list(
#'       "Hamburgers" = 1:3,
#'       "Halloumi" = 4:5,
#'       "Tofu" = 7
#'     )
#'   )
#'
#' x <- mtcars[1:5, 1:6]
#' tt(x) |>
#'   group_tt(j = list("Hello" = 1:2, "World" = 3:4, "Hello" = 5:6)) |>
#'   group_tt(j = list("Foo" = 1:3, "Bar" = 4:6))
#'
#' # column names with delimiters
#' dat <- data.frame(
#'   A_id = 1,
#'   A_a1 = 2,
#'   A_a2 = "3",
#'   B_b1 = 4,
#'   B_b2 = 5,
#'   B_C = 6
#' )
#' tt(dat) |> group_tt(j = "_")
#'
#' # matrix insertion
#' rowmat <- matrix(colnames(iris))
#' tt(head(iris, 7)) |>
#'   group_tt(i = c(2, 5), j = rowmat)
#'
#' rowmat <- matrix(c(
#'   "a", "b", "c", "d", "e",
#'   1, 2, 3, 4, 5))
#' tt(head(iris, 7)) |>
#'   group_tt(i = 2, j = rowmat) |>
#'   style_tt(i = "groupi", background = "pink")
group_tt <- function(
    x,
    i = getOption("tinytable_group_i", default = NULL),
    j = getOption("tinytable_group_j", default = NULL),
    ...) {
  handle_deprecated_args(...)
  if (!inherits(x, "tinytable")) {
    stop("`x` must be generated by `tinytable::tt()`.", call. = FALSE)
  }

  # non-standard evaluation before anything else
  tmp <- nse_i_j(x,
    i_expr = substitute(i),
    j_expr = substitute(j),
    pf = parent.frame(), predicates = FALSE)
  i <- tmp$i

  if (is.null(i) && is.null(j)) {
    stop("At least one of `i` or `j` must be specified.", call. = FALSE)
  }

  # Atomic vector `i` supplies one label per row: convert to named-list form.
  # This works regardless of `j`, so row labels can be combined with column
  # spans in a single call. Character and factor vectors are always labels;
  # other vectors (e.g., numeric columns selected via NSE) are treated as
  # labels only when they supply one label per row.
  if (!is.null(i) && !is.list(i) && isTRUE(check_atomic_vector(i)) && !isTRUE(check_matrix(j))) {
    if (is.character(i) || is.factor(i) || length(i) == nrow(x)) {
      if (anyNA(i)) {
        stop("`i` must not contain missing values (`NA` group labels).", call. = FALSE)
      }
      assert_length(i, len = c(1L, nrow(x)), name = "i")
      i <- sanitize_group_vec2list(i)
    } else {
      stop(
        "`i` must be a vector of row labels (one per row), a named list of positions, or a vector of row positions combined with a character matrix `j`.",
        call. = FALSE
      )
    }
  }

  # matrix insertion case
  if (isTRUE(check_integerish(i)) && isTRUE(check_matrix(j))) {
    return(process_group_i(x, i, j))
  }

  # row grouping when i is (or has been converted to) a named list
  if (is.list(i)) {
    x <- process_group_i(x, i, NULL)
  }

  # delimiter-based column grouping
  grouped_j <- FALSE
  if (isTRUE(check_string(j))) {
    result <- process_delimiter_grouping(x, j)
    grouped_j <- !identical(result$x@group_data_j, x@group_data_j)
    x <- result$x
    j <- result$j
  }

  # column grouping
  if (!is.null(j)) {
    x <- process_group_j(x, j)
    grouped_j <- TRUE
  }

  if (grouped_j) {
    x <- style_group_j(x)
  }

  return(x)
}
