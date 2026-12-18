# Group headers are emitted with their attributes in build_eval().
#' tinytable S4 method
#'
#' @keywords internal
setMethod("group_eval_j", "tinytable_html", function(x, i = NULL, j = NULL, ihead = NULL, ...) x)

html_groupj <- function(x, attrs) {
  n <- nrow(x@group_data_j)
  vapply(seq_len(n), function(k) {
    spans <- parse_group_spans(as.character(x@group_data_j[k, ]))
    html_groupj_html(x, spans, k - x@nhead, attrs[k, ])
  }, character(1))
}

# Helper function to create HTML for a group row
# `spans` is the data.frame returned by parse_group_spans(): label/start/end,
# positional so duplicate labels are preserved.
html_groupj_html <- function(x, spans, ihead, attrs) {
  # Add missing columns as empty single-column groups
  covered <- unlist(Map(seq.int, spans$start, spans$end))
  miss <- setdiff(seq_len(ncol(x)), covered)
  if (length(miss) > 0) {
    spans <- rbind(
      spans,
      data.frame(label = " ", start = miss, end = miss, stringsAsFactors = FALSE)
    )
  }

  # Sort by column position
  spans <- spans[order(spans$end), , drop = FALSE]

  # Generate HTML for each group
  jstring <- lapply(seq_len(nrow(spans)), function(k) {
    colspan_val <- spans$end[k] - spans$start[k] + 1

    # Calculate width style if x@width has multiple values (individual column widths)
    width_style <- ""
    if (length(x@width) > 1 && colspan_val > 1) {
      # Sum the widths of the columns this header spans
      spanned_cols <- spans$start[k]:spans$end[k]
      total_width <- sum(x@width[spanned_cols]) / sum(x@width) * 100
      width_style <- sprintf(' style="width: %s;"', format_markup_unit(round(total_width, 2), "%"))
    }

    sprintf(
      '<th scope="col" align="center" colspan=%s data-row="%d" data-col="%d"%s>%s</th>',
      colspan_val,
      ihead,
      spans$start[k], # Use the first column of the span, not the loop index
      paste0(width_style, attrs[spans$start[k]]),
      spans$label[k]
    )
  })

  jstring <- paste(unlist(jstring), collapse = "\n")
  sprintf("<tr>\n%s\n</tr>", jstring)
}
