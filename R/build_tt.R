# internal function
# style_tt() stores style calls and we only want to evaluate them at the end because
# some rows may be added, which changes how the style is applied
#
# THE ORDER MATTERS A LOT!

#' Build group header and body parts with position calculations
#' @keywords internal
#' @noRd
rbind_body_groupi <- function(x) {
  # Reconstruct the final table by combining formatted data_body and group_data_i parts
  if (nrow(x@group_data_i) == 0) {
    # No groups - @data_body already contains the final formatted data
    return(x)
  }

  # Calculate total final table size
  total_rows <- nrow(x@data_body) + nrow(x@group_data_i)
  final_ncol <- ncol(x@data_body)

  # Create final data frame with proper structure
  final_df <- data.frame(matrix(
    NA_character_,
    nrow = total_rows,
    ncol = final_ncol
  ))
  colnames(final_df) <- colnames(x@data_body)

  stopifnot(length(x@index_body) == nrow(x@data_body),
            length(x@group_index_i) == nrow(x@group_data_i))
  final_df[x@index_body, ] <- x@data_body
  final_df[x@group_index_i, ] <- x@group_data_i

  x@data_body <- final_df

  return(x)
}


# Vector formatting stops here, before grid layout inserts headers and padding.
build_format <- function(x, output) {
  x@output <- output

  # Calculate which positions are body vs group
  if (nrow(x@group_data_i) == 0) {
    x@index_body <- seq_len(nrow(x))
  } else {
    x@index_body <- setdiff(seq_len(nrow(x)), x@group_index_i)
  }

  # Tabulator also consumes this queue when preparing its columns.
  x@lazy_format <- Filter(function(l) {
    targets <- attr(l, "output")
    is.null(targets) || output %in% targets
  }, x@lazy_format)
  for (l in x@lazy_format) {
    l[["x"]] <- x
    x <- eval(l)
  }

  x
}

build_tt <- function(x, output = NULL, data_only = FALSE) {
  # Objects serialized before interactive_tt() lack this S4 slot.
  if (is.null(attr(x, "html_interactive", exact = TRUE))) x@html_interactive <- list()
  x <- sanitize_output(x, output)
  output <- infer_output(x)

  x <- switch(output,
    html = {
      if (identical(x@html_engine, "tabulator")) {
        swap_class(x, "tinytable_tabulator")
      } else {
        swap_class(x, "tinytable_html")
      }
    },
    latex = swap_class(x, "tinytable_tabularray"),
    markdown = swap_class(x, "tinytable_grid"),
    docx = swap_class(x, "tinytable_docx"),
    typst = swap_class(x, "tinytable_typst"),
    dataframe = swap_class(x, "tinytable_dataframe"),
    stop("Unsupported output format: '", output, "'. Supported formats are: html, latex, markdown, typst, docx, dataframe", call. = FALSE)
  )

  if (output == "html" && length(x@html_interactive)) {
    if (x@html_engine == "tabulator") {
      stop("Use interactive_tt() with the standard or Bootstrap HTML engine.", call. = FALSE)
    }
    if (!length(x@names)) stop("Interactive tables require column headers.", call. = FALSE)
  }
  x <- build_format(x, output)

  # insert group rows into body
  x <- rbind_body_groupi(x)

  # pre-process: theme_*() calls that need formatting conditional on @output
  # this is useful after rbind() because we now have the final indices and headers
  # Word permits just one border per edge. Resolve default theme rules
  # before explicit styles, even though themes compute their rows lazily.
  if (output == "docx") {
    explicit_styles <- x@lazy_style
    x@lazy_style <- list()
  }
  for (p in x@lazy_prepare) {
    o <- attr(p, "output")
    if (is.null(o) || x@output %in% o) {
      x <- p(x)
    }
  }

  if (output == "docx") x@lazy_style <- c(x@lazy_style, explicit_styles)

  x <- build_plots(x)

  # add footnote markers just after formatting, otherwise appending converts to string
  x <- footnote_markers(x)

  # apply style_tt() and theme_*() after all group operations.
  # style_tt_lazy() exposes only the current call's settings frame in @style;
  # collect those frames here and rbind() them once. This replaces the previous
  # pattern where every style_tt() call grew @style with an incremental rbind(),
  # an O(N^2) cost that dominated on tables with many style_tt() calls.
  lazy_style <- batch_style_calls(x@lazy_style)
  x@lazy_style <- list()

  style_frames <- vector("list", length(lazy_style))
  for (k in seq_along(lazy_style)) {
    p <- lazy_style[[k]]
    o <- attr(p, "output")
    if (is.null(o) || x@output %in% o) {
      if (inherits(x, "tinytable_tabulator") && isTRUE(attr(p, "tt_group_j"))) next
      # With no column names, the bottom group occupies style row 0.
      if (!length(x@names) && isTRUE(attr(p, "tt_group_j"))) {
        p$i <- p$i + 1L
      }
      p[["x"]] <- x
      x <- eval(p)
      if (nrow(x@style) > 0L) style_frames[[k]] <- x@style
    }
  }
  style_frames <- style_frames[!vapply(style_frames, is.null, logical(1))]
  x@style <- if (length(style_frames)) do.call(rbind, style_frames) else data.frame()

  # Fix colspan that exceeds column count after lazy styles are evaluated
  x@style <- clamp_colspan(x@style, x@ncol)

  # apply styling AFTER formatting/escaping to avoid escaping the style brackets
  x <- style_notes(x)
  x <- style_caption(x)

  # These renderers can use explicit coordinates. Keep the full grid for
  # wildcard selections and public style finalize callbacks.
  iseq <- c(1L - seq_len(x@nhead), seq_len(nrow(x)))
  jseq <- seq_len(ncol(x))
  sparse <- output %in% c("markdown", "dataframe", "latex", "typst") &&
    !anyNA(x@style$i) && !anyNA(x@style$j) &&
    !any(vapply(lazy_style, function(p) is.function(p$finalize), logical(1)))
  if (sparse) {
    rect <- unique(data.frame(i = as.numeric(x@style$i), j = as.numeric(x@style$j)))
    rect <- rect[rect$i %in% iseq & rect$j %in% jseq, , drop = FALSE]
  } else {
    rect <- expand.grid(i = iseq, j = jseq, KEEP.OUT.ATTRS = FALSE)
  }
  for (col in STYLE_PROPS) rect[[col]] <- rep(NA, nrow(rect))
  resolved <- resolve_styles_batch(rect, x@style)
  has_style <- resolved$has_style
  x@style_other <- resolved$other
  x@style_lines <- resolved$lines

  # expand.grid() is already in column/row order for ordinary tables.
  if (sparse || x@nhead > 1L) {
    ord <- order(x@style_other$j, x@style_other$i)
    x@style_other <- x@style_other[ord, , drop = FALSE]
    has_style <- has_style[ord]
  }
  attr(x@style_other, "has_style") <- has_style

  # inline plots must be re-boxed for `alignv` to have an effect in LaTeX (#673)
  x <- plot_alignv_latex(x)

  # A data frame export needs styled cells and labels, but no Markdown
  # borders or padding. Keep layout when a finalize callback can inspect it.
  if (data_only && output == "dataframe" && !x@ansi &&
      !any(vapply(x@lazy_finalize, function(p) is.null(attr(p, "output")), logical(1)))) {
    if (nrow(x@style)) x <- style_grid_body(x)
    x@data_body <- stats::setNames(as.data.frame(grid_values(x)), names(x@data_body))
    return(x)
  }

  # draw the table
  x <- build_eval(x)

  # groups require the table to be drawn first, especially group_tabularray_col() and friends
  # Handle column groups from @group_data_j
  if (nrow(x@group_data_j) > 0) {
    # Calculate ihead for the group headers - start from -1 for the top header row
    ihead <- -1
    # Apply group_eval_j once with all groups
    x <- group_eval_j(x, j = seq_len(ncol(x)), ihead = ihead)
  }

  x <- style_eval(x)

  # no-op: only modifies markdown
  x <- grid_colspan(x)

  x <- finalize(x)

  # post-process: theme_*() calls that need formatting conditional on @output and table drawn
  for (p in x@lazy_finalize) {
    o <- attr(p, "output")
    if (is.null(o) || x@output %in% o) {
      x <- p(x)
    }
  }

  x@table_string <- lines_drop_consecutive_empty(x@table_string)
  if (output == "markdown" && x@markdown_style == "gfm") {
    assert_dependency("pandoc")
    x@table_string <- paste(
      pandoc::pandoc_convert(text = x@table_string, to = "gfm"),
      collapse = "\n"
    )
  }

  return(x)
}


build_prepare <- function(x, fn, output = NULL) {
  attr(fn, "output") <- output
  x@lazy_prepare <- c(x@lazy_prepare, list(fn))
  return(x)
}


build_finalize <- function(x, fn, output = NULL) {
  attr(fn, "output") <- output
  x@lazy_finalize <- c(x@lazy_finalize, list(fn))
  return(x)
}

build_plots <- function(x) {
  # plots and images
  for (l in x@lazy_plot) {
    o <- attr(l, "output")
    if (is.null(o) || x@output %in% o) {
      l[["x"]] <- x
      x <- eval(l)
    }
  }
  x
}
