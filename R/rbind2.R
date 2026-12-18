#' Combine `tinytable` objects by rows (vertically)
#'
#' @details
#' Transformations recorded via `format_tt()` and `style_tt()` are evaluated at the very end of the rendering pipeline, after `rbind2()` has combined the tables. When headers are inserted or columns differ in type, the combined data is first coerced to character, so subsequent formatting/styling works on strings. Apply `format_tt()` directly to raw data frames before calling `tt()`, or re-run the formatting/styling steps on the combined table to preserve rounding and other rules.
#'
#' Calls to other `tinytable` functions such as `style_tt()` or `group_tt()` are ignored when applied to `x` or `y`. These functions should be applied to the final table instead.
#'
#' Information in these S4 slots is carried over from `x` to the combined table:
#'
#' + `x@output`
#' + `x@caption`
#' + `x@width`
#'
#' Information in these S4 slots is concatenated and carried over to the combined table:
#'
#' + `c(x@notes, y@notes)`
#'
#' This function relies on the `rbindlist()` function from the `data.table` package.
#'
#' @param x `tinytable` object
#' @param y `tinytable` object
#' @param use_names `TRUE` binds by matching underlying data names, `FALSE` by position.
#'   The top header retains the display labels of `x`, extended with labels from
#'   `y` for new columns. A hidden top header stays hidden.
#' @param headers Logical. TRUE inserts the visible display labels of `y` as an extra row between the two tables.
#' @param ... Additional arguments are ignored.
#' @aliases rbind2
#' @examples
#' library(tinytable)
#' x <- tt(mtcars[1:3, 1:2], caption = "Combine two tiny tables.")
#' y <- tt(mtcars[4:5, 8:10])
#'
#' # rbind() does not support additional aarguments
#' # rbind2() supports additional arguments
#'
#' # basic combination
#' rbind(x, y)
#'
#' rbind(x, y) |> format_tt(replace = "")
#'
#' # omit y header
#' rbind2(x, y, headers = FALSE)
#'
#' # bind by position rather than column names
#' rbind2(x, y, use_names = FALSE)
#'
#' # `iris` example with pre-tt() formatting
#' dat <- iris[1:3, 1:4]
#' a <- format_tt(dat, i = 1:3, digits = 1) |> tt()
#' b <- format_tt(dat, i = 1:3, digits = 2) |> tt()
#' rbind2(a, b)
#'
#' @importFrom methods rbind2
#' @export
setMethod(
  "rbind2",
  signature = signature(x = "tinytable", y = "tinytable"),
  definition = function(x, y, use_names = TRUE, headers = TRUE, ...) {
    assert_class(x, "tinytable")
    assert_class(y, "tinytable")
    assert_dependency("data.table")
    assert_flag(use_names)
    assert_flag(headers)

    x_df <- x@data_body
    y_df <- y@data_body

    # Keep the data names as binding keys and the display labels as values.
    x_labels <- colnames(x)
    y_labels <- colnames(y)
    y_header <- if (length(y_labels)) stats::setNames(as.list(y_labels), names(y_df))

    out <- data.table::rbindlist(
      list(x_df, if (headers) y_header, y_df),
      fill = TRUE,
      use.names = use_names
    )

    out <- tt(out, colnames = length(x_labels) > 0)
    if (length(x_labels)) {
      if (ncol(out) > ncol(x)) {
        # Let rbindlist align even repeated names when y adds columns.
        extra <- seq.int(ncol(x) + 1L, ncol(out))
        labels <- rep("", length(extra))
        if (length(y_labels)) {
          aligned <- data.table::rbindlist(
            list(x_df[0, , drop = FALSE], y_header), fill = TRUE, use.names = use_names
          )
          labels <- unlist(aligned, use.names = FALSE)[extra]
        }
        x_labels <- c(x_labels, labels)
      }
      colnames(out) <- x_labels
    }

    out@output <- x@output
    notes <- y@notes
    if (any(vapply(notes, is.list, logical(1)))) {
      # Let rbindlist match duplicate names exactly as it did for the data.
      ids <- stats::setNames(as.list(seq_along(y_df)), names(y_df))
      aligned <- data.table::rbindlist(list(x_df[0, , drop = FALSE], ids),
        fill = TRUE, use.names = use_names)
      columns <- match(seq_along(y_df), unlist(aligned, use.names = FALSE))
      header <- as.integer(headers && length(y_labels) > 0L)
      for (k in seq_along(notes)) {
        n <- notes[[k]]
        if (!is.list(n)) next
        n$j <- columns[intersect(n$j, seq_along(columns))]
        n$i <- intersect(n$i, 0:nrow(y_df))
        if (!header) n$i <- setdiff(n$i, 0L)
        n$i <- n$i + nrow(x_df) + header
        notes[[k]] <- n
      }
    }
    out@notes <- c(x@notes, notes)
    out@width <- x@width
    out@caption <- x@caption

    return(out)
  }
)
