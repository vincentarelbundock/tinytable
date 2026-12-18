#' Helper functions for row insertion in group_tt
#'
#' @keywords internal
#' @noRd
group_tt_ij_k <- function(x, i, j) {
  # Convert list input to matrix format for unified processing
  converted_from_list <- FALSE
  if (is.list(i) && is.null(j)) {
    # Convert list like list("Blah blah" = 2) to matrix insertion format
    positions <- unlist(i)
    labels <- if (!is.null(names(i))) rep(names(i), lengths(i))

    if (is.null(labels) || anyNA(labels) || any(labels == "")) {
      stop(
        "All list entries must have (non-missing) names for group labels.",
        call. = FALSE
      )
    }

    # Create matrix with labels repeated in all columns (recycled by column)
    matrix_data <- matrix(labels, nrow = length(labels), ncol = ncol(x))

    # Convert to matrix insertion format
    i <- positions
    j <- matrix_data
    converted_from_list <- TRUE
  }

  # Ensure j is a character matrix (coerce if needed)
  if (!is.character(j)) {
    j[] <- as.character(j)
  }

  # If x has more than 1 column and j is a 1-column matrix, try to reshape j
  if (is.matrix(j) && ncol(x) > 1 && ncol(j) == 1) {
    total_elements <- nrow(j) * ncol(j)
    if (total_elements %% ncol(x) == 0) {
      # Reshape j to have the same number of columns as x
      j <- matrix(
        j,
        nrow = total_elements / ncol(x),
        ncol = ncol(x),
        byrow = TRUE
      )
    }
  }

  # Check that matrix width matches table width
  if (is.matrix(j) && ncol(j) != ncol(x)) {
    stop(
      sprintf(
        "Matrix must have the same number of columns as the table (%d columns)",
        ncol(x)
      ),
      call. = FALSE
    )
  }

  assert_integerish(i, lower = 0, upper = nrow(x) + 1L)
  if (!length(i) || anyNA(i) || !nrow(j) ||
      (length(i) > 1L && nrow(j) > 1L && nrow(j) != length(i))) {
    stop("Supply one position per matrix row, a single position, or a single row.", call. = FALSE)
  }

  # If single position but multiple matrix rows, replicate the position
  matrix_rows <- nrow(j)
  if (length(i) == 1 && matrix_rows > 1) {
    i <- rep(i, matrix_rows)
  }

  # Position 0 is a documented synonym for the first row after the header
  i[i == 0] <- 1

  # The insertion-offset arithmetic in process_group_i() assumes ascending
  # positions: stable-sort positions (and their matrix rows) so unsorted
  # input, e.g. list("B" = 5, "A" = 2), is placed correctly
  if (length(i) > 1) {
    ord <- order(i)
    i <- i[ord]
    if (is.matrix(j) && nrow(j) == length(i)) {
      j <- j[ord, , drop = FALSE]
    }
  }

  list(i, j, converted_from_list)
}
