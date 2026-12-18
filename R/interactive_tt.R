#' Make an HTML table interactive
#'
#' Enhance a standard tinytable or Bootstrap table in the browser. Other output
#' formats ignore this call. No additional JavaScript library is required.
#' Use `theme_html(portable = TRUE)` for a standalone offline table.
#'
#' @param x A table created by [tt()].
#' @param sort Enable sorting. Click a header to cycle through ascending,
#'   descending and original order. Shift-click to sort by additional columns.
#' @param search Enable case-insensitive global search of displayed text.
#' @param filter Enable column filters, or a named list mapping column labels
#'   to `"text"`, `"select"`, `"range"`, `"date"`, `"datetime"`, or `"boolean"`.
#'   Automatic filters use text if a formatted value cannot be interpreted safely.
#' @param pagination `FALSE`, `TRUE` for automatic page sizes, or positive
#'   integers. The first size is the default. Multiple sizes enable a menu.
#' @param export `FALSE`, `TRUE`, or a vector containing `"csv"` and/or
#'   `"clipboard"`. Export visible columns of matching rows across all pages,
#'   restricted to selected rows if any are selected. Values are displayed text.
#' @param reset Show a button to restore the original view.
#' @param resize Allow readers to resize columns.
#' @param reorder Allow moving columns within their header groups.
#' @param hide Allow readers to toggle column visibility.
#' @param select `FALSE`, `"single"`, or `"multiple"` (also `TRUE`). Selection
#'   emits a bubbling `tinytable:selection` event with 1-based data row numbers
#'   in `detail.rows`.
#' @param sticky Keep the header visible when scrolling.
#' @param height Optional maximum table height. A number is in em units.
#'   CSS lengths such as `"240px"` or `"60vh"` are also accepted.
#' @param persist Remember the view in browser local storage. Use a unique
#'   string for a stable identifier or `TRUE` for a page-specific table index.
#'   Search terms and filters are saved. Selected rows are never saved.
#' @param raw Include original values in HTML for search and exact filters.
#'   Anyone with access to the HTML can read these values. Even with `FALSE`,
#'   sorting reveals relative order and ties, filters identify missing values,
#'   and automatic spans identify equal values. Hidden rows and columns are
#'   still part of the document.
#' @param lazy Build only the visible page of large plain-text tables.
#'   Set to `FALSE` to keep a visible static table if inline scripts are blocked.
#' @details
#' `sort`, `search`, `filter`, `resize`, `reorder`, `hide`, and `raw` accept
#' logical flags or column selectors as in [style_tt()] (positions, a regular
#' expression, or a vector of labels). Sorts are stable within row groups,
#' with missing values last. Filtering precedes pagination. Automatic row
#' spans are recomputed on each page. Manual body spans are unsupported.
#' Date-time filters use UTC for raw values. Use explicit `raw` selectors
#' for comparisons involving rounded or custom-formatted numbers and dates.
#' @return A modified tinytable object.
#' @examples
#' tt(iris) |> interactive_tt(filter = TRUE, pagination = c(10, 25, 50))
#' tt(mtcars) |>
#'   format_tt(j = "mpg", digits = 1, num_fmt = "decimal") |>
#'   interactive_tt(filter = list(cyl = "select", mpg = "range"), raw = "mpg")
#' @export
interactive_tt <- function(x, sort = TRUE, search = TRUE, filter = FALSE,
                           pagination = FALSE, export = FALSE, reset = TRUE,
                           resize = FALSE, reorder = FALSE, hide = FALSE,
                           select = FALSE, sticky = FALSE, height = NULL,
                           persist = FALSE, raw = FALSE, lazy = TRUE) {
  assert_class(x, "tinytable")
  assert_flag(lazy)
  assert_flag(reset)
  assert_flag(sticky)
  if (is.numeric(height)) {
    assert_numeric(height, len = 1, lower = 0)
    height <- format_markup_unit(height, "em")
  }
  assert_string(height, null.ok = TRUE)
  if (!is.null(height) && !grepl("^[0-9]+([.][0-9]+)?(px|em|rem|vh|vw|%|pt|cm|mm|in|dvh)$", height)) {
    stop("`height` must be a number in em units or a CSS length such as '60vh'.", call. = FALSE)
  }
  if (is.character(persist)) {
    assert_string(persist)
    if (!nzchar(persist)) stop("Supply a non-empty storage identifier.", call. = FALSE)
  } else {
    assert_flag(persist)
  }
  if (isTRUE(select)) select <- "multiple"
  if (!isFALSE(select)) assert_choice(select, c("single", "multiple"))
  if (isTRUE(export)) export <- c("csv", "clipboard")
  if (isFALSE(export)) export <- character()
  if (length(export)) assert_subset(export, c("csv", "clipboard"))
  if (is.numeric(pagination)) {
    assert_integerish(pagination, lower = 1)
    if (!length(pagination) || any(!is.finite(pagination))) stop("Invalid page sizes.")
  } else {
    assert_flag(pagination)
  }
  if (is.list(filter)) {
    if (!length(filter) || is.null(names(filter)) || anyDuplicated(names(filter)) ||
        any(!names(filter) %in% colnames(x))) {
      stop("Supply a named list of filters for existing column labels.", call. = FALSE)
    }
    for (kind in filter) {
      assert_choice(kind, c("text", "select", "range", "date", "datetime", "boolean"))
    }
  }
  opt <- list(
    sort = sort, search = search, filter = filter, pagination = pagination,
    csv = "csv" %in% export, clipboard = "clipboard" %in% export,
    reset = reset, resize = resize, reorder = reorder, hide = hide,
    select = select, sticky = sticky, height = height, persist = persist, raw = raw,
    allow_lazy = lazy
  )

  # Resolve selectors now so renaming or subsetting cannot silently transfer
  # permission to publish raw data to a different column.
  columns <- seq_len(ncol(x))
  enabled <- function(arg) {
    if (is.logical(arg)) {
      assert_flag(arg)
      return(rep(arg, length(columns)))
    }
    if (is.null(arg) || !length(arg)) stop("Supply a flag or column selector.", call. = FALSE)
    columns %in% sanitize_j(arg, x)
  }
  types <- rep(NA_character_, length(columns))
  if (is.list(opt$filter)) {
    types <- unlist(opt$filter, use.names = FALSE)[match(x@names, names(opt$filter))]
  } else {
    types[enabled(opt$filter)] <- "auto"
  }
  for (name in interactive_selectors) {
    opt[[name]] <- enabled(opt[[name]])
  }
  opt$filter <- types
  x@html_interactive <- opt
  x
}

interactive_selectors <- c("sort", "search", "resize", "hide", "reorder", "raw")

# Keep every covered cell in the document so the next page can have a
# different anchor. Only equality identifiers, never the labels, are sent.
interactive_spans <- function(x, selection) {
  keys <- x@html_interactive$spans
  for (item in evaluate_selection(x, selection$i, selection$j,
      function(vec, idx, col, ...) list(idx = idx, col = col))) {
    j <- as.character(item$col)
    v <- x@data[[item$col]]
    id <- keys[[j]]
    if (is.null(id)) id <- rep(NA_integer_, length(v))
    pos <- sort(unique(item$idx))
    pos <- pos[!is.na(v[pos])]
    if (!length(pos)) next
    # Disjoint selections are separate even if sorting closes a gap.
    runs <- cumsum(c(TRUE, diff(pos) != 1L))
    if (inherits(v, "integer64")) v <- as.character(v)
    id[pos] <- max(c(0, id), na.rm = TRUE) +
      match(v[pos], unique(v[pos])) + (runs - 1) * length(v)
    keys[[j]] <- id
  }
  x@html_interactive$spans <- keys
  x
}

interactive_array <- function(v) {
  json_raw(paste0("[", paste(json_serialize_column(v), collapse = ","), "]"))
}

interactive_type <- function(v) {
  if (inherits(v, "POSIXt")) return("datetime")
  if (inherits(v, "Date")) return("date")
  if (inherits(v, "integer64")) return("integer64")
  if (is.numeric(v)) return("range")
  if (is.logical(v)) return("boolean")
  if (is.factor(v)) return("select")
  "text"
}

interactive_raw <- function(v) {
  out <- if (inherits(v, "POSIXt")) {
    format(v, "%Y-%m-%dT%H:%M:%OS6", tz = "UTC")
  } else if (is.double(v) && !is.object(v)) {
    # Shortest ordinary R display when it round trips, otherwise retain precision.
    txt <- chartr(",", ".", as.character(v))
    more <- which(as.numeric(txt) != v)
    txt[more] <- sprintf("%.17g", v[more])
    txt
  } else {
    as.character(v)
  }
  out[is.na(v)] <- NA_character_
  out
}

interactive_config <- function(x) {
  opt <- x@html_interactive
  sizes <- opt$pagination
  if (isTRUE(sizes)) {
    sizes <- tabulator_pagination_options(TRUE, nrow(x@data))$sizes
  }
  if (isFALSE(sizes)) sizes <- numeric()
  cfg <- opt[c("csv", "clipboard", "reset", "select", "sticky", "height", "persist")]
  cfg$sizes <- interactive_array(unique(sizes[sizes > 0]))
  cfg$groups <- interactive_array(x@group_index_i)
  cols <- lapply(seq_len(ncol(x)), function(j) {
    v <- x@data[[j]]
    col <- lapply(opt[c("sort", "search", "resize", "hide", "reorder", "filter")], `[[`, j)
    col$type <- interactive_type(v)
    if (col$sort) {
      scores <- opt$plots[[as.character(j)]]
      if (is.null(scores)) scores <- v
      if (is.list(scores) && !inherits(scores, "POSIXlt")) {
        scores <- as.character(x@data_body[[j]][x@index_body])
      }
      # Dense ranks retain ties without converting integer64 values to doubles.
      ordered <- sort(unique(scores[!is.na(scores)]))
      if (inherits(scores, "integer64")) {
        scores <- as.character(scores)
        ordered <- as.character(ordered)
      }
      ranks <- match(scores, ordered)
      if (isTRUE(opt$lazy) && length(ordered) < length(v) / 2) {
        # Send ranks once per distinct label only if formatting preserved ties.
        # For example, two different p-values may both display as "0.05".
        shown <- as.character(x@data_body[[j]])
        shown[is.na(shown)] <- "NA"
        first <- match(shown, shown)
        keep <- first == seq_along(first)
        if (identical(ranks, ranks[first]) && sum(keep) < length(v) / 2) {
          col$labelRanks <- interactive_array(ranks[keep])
        }
      }
      if (is.null(col$labelRanks)) col$ranks <- interactive_array(ranks)
    }
    if (!is.na(col$filter)) {
      col$missing <- interactive_array(which(is.na(v)))
      if (!opt$raw[j] && col$type %in% c("range", "integer64") &&
          col$filter %in% c("auto", "range")) {
        # Custom formatters can change units. Only infer grouping when
        # removing the separator recovers the original integer exactly.
        grouped <- isTRUE(opt$grouped[j])
        if (!grouped && col$type == "range") {
          shown <- trimws(x@data_body[[j]][x@index_body])
          dots <- which(!is.na(v) & grepl("^[+-]?[1-9][0-9]{0,2}[.][0-9]{3}$", shown))
          grouped <- any(as.numeric(sub(".", "", shown[dots], fixed = TRUE)) == v[dots])
        }
        if (grouped) {
          if (col$filter == "range") {
            stop("Ambiguous decimal or grouping mark in column ", j,
                 ". Use a text filter or select this column with `raw`.", call. = FALSE)
          }
          col$filter <- "text"
        }
      }
      if (col$filter %in% c("range", "date", "datetime", "boolean")) {
        shown <- if (opt$raw[j]) interactive_raw(v) else trimws(x@data_body[[j]][x@index_body])
        valid <- switch(col$filter,
          range = grepl("^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]+)?$", shown),
          date = grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", shown),
          datetime = grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}(:[0-9]{2})?([.][0-9]+)?$", shown),
          boolean = tolower(shown) %in% c("true", "false")
        )
        if (!all(valid | is.na(v))) {
          stop("Cannot interpret values for filter in column ", j,
               ". Check the filter type and the `raw` selector.", call. = FALSE)
        }
      }
    }
    if (opt$raw[j]) col$raw <- interactive_array(interactive_raw(v))
    span <- opt$spans[[as.character(j)]]
    if (!is.null(span)) col$span <- interactive_array(span)
    col
  })
  cfg$columns <- json_raw(df_to_json(cols))
  # No user string can terminate the script element.
  gsub("<", "\\u003c", list_to_json(cfg), fixed = TRUE)
}

interactive_html <- function(x, out) {
  assets <- function(file) {
    path <- system.file("interactive", file, package = "tinytable", mustWork = TRUE)
    paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  bottom <- if (isTRUE(x@html_interactive$bottom_rule)) {
    sprintf("#tinytable_%s > tbody:not(:empty) { border-bottom: 0.08em solid var(--tt-line-color); }\n", x@id)
  }
  stripes <- if (isTRUE(x@html_interactive$striped)) {
    # Keep the selector less specific than per-cell background styles.
    sprintf("#tinytable_%s > tbody > :where(tr:nth-child(odd)) > td { background-color: var(--tt-striped-bg, rgba(128, 128, 128, .14)); }\n", x@id)
  }
  script <- paste0("<style>\n", bottom, stripes, assets("table.css"), "\n</style>\n<script>\n",
    assets("table.js"), "\n(document.getElementById('", if (isTRUE(x@html_interactive$lazy)) "lazy_", "tinytable_", x@id, "'),",
    interactive_config(x), ");\n</script>\n")
  sub("<!-- postamble start -->", paste0(script, "<!-- postamble start -->"), out, fixed = TRUE)
}
