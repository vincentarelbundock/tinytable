# Find runs in display order, independently of selector order or repetition.
# Only add settings for anchors, keeping other whole-column styles compact.
append_auto_rowspans <- function(x, selection, settings) {
  anchors <- function(vec, rows, col, ...) {
    keep <- order(rows)
    keep <- keep[!duplicated(rows[keep])]
    rows <- rows[keep]
    vec <- vec[keep]
    same <- diff(rows) == 1L & vec[-1L] == vec[-length(vec)]
    starts <- c(1L, which(!same | is.na(same)) + 1L)
    sizes <- diff(c(starts, length(rows) + 1L))
    merged <- sizes > 1L
    if (!any(merged)) return(NULL)
    data.frame(i = rows[starts[merged]], j = col, rowspan = sizes[merged])
  }

  spans <- evaluate_selection(x, selection$i, selection$j, anchors)
  spans <- do.call(rbind, spans)
  if (is.null(spans)) return(settings)

  extra <- settings[rep(NA_integer_, nrow(spans)), , drop = FALSE]
  extra[names(spans)] <- spans
  extra$tabularray <- ""
  rbind(settings, extra)
}
