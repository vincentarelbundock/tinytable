footnote_markers <- function(x) {
  notes <- x@notes
  tab <- x@data_body

  # Define superscript syntax for each output format
  superscript_syntax <- list(
    latex = "\\textsuperscript{%s}",
    html = "<sup>%s</sup>",
    bootstrap = "<sup>%s</sup>",
    tabulator = "<sup>%s</sup>",
    typst = "#super[%s]",
    docx = "\001%s\002",
    markdown = "^%s^"
  )

  # Get the appropriate superscript format
  sup_format <- superscript_syntax[[x@output]] %||%
    superscript_syntax[["markdown"]]

  # Helper function to add superscript to a value
  add_superscript <- function(value, sup) {
    paste0(value, sprintf(sup_format, sup))
  }

  for (idx in seq_along(notes)) {
    n <- notes[[idx]]
    if (!is.list(n)) next
    sup <- names(notes)[idx]
    cols <- intersect(n$j, seq_len(ncol(tab)))
    rows <- intersect(n$i, seq_len(nrow(tab)))
    if (length(setdiff(n$j, cols)) || length(setdiff(n$i, c(0L, rows)))) {
      warning("Ignoring footnote markers outside the table.", call. = FALSE)
    }
    if (length(rows)) {
      for (col in cols) {
        tab[[col]][rows] <- add_superscript(tab[[col]][rows], sup)
      }
    }
    if (0 %in% n$i && length(x@names) && length(cols)) {
      x@names[cols] <- add_superscript(x@names[cols], sup)
    }
  }

  x@data_body <- tab
  return(x)
}
