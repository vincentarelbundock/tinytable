# build_tt() has already resolved both group and cell styles. Serialize
# them together: a merged cell needs the borders of its outer edges.
setMethod("build_eval", "tinytable_docx", function(x, ...) x)
setMethod("group_eval_j", "tinytable_docx", function(x, ...) x)
setMethod("style_eval", "tinytable_docx", function(x, ...) x)

docx_fragment <- function(x) {
  if (length(docx_image_indices(x))) {
    stop("Word XML fragments cannot include image files. Use save_tt() with a .docx path or print with output = 'markdown' for Pandoc images.", call. = FALSE)
  }
  x@table_string
}

# Reserve each full rectangle before rendering. Even a span whose anchor
# is covered by an earlier span has to participate in overlap validation.
docx_span_owners <- function(styles, nr, nc) {
  owner <- matrix(seq_len(nr * nc), nr, nc)
  occupied <- matrix(FALSE, nr, nc)
  for (k in which(styles$colspan > 1L | styles$rowspan > 1L)) {
    i <- (k - 1L) %% nr + 1L
    j <- styles$j[k]
    end <- i + styles$rowspan[k] - 1L
    last <- j + styles$colspan[k] - 1L
    if (end > nr || last > nc) stop("Word cell span exceeds table dimensions.", call. = FALSE)
    if (any(occupied[i:end, j:last])) stop("Overlapping Word cell spans.", call. = FALSE)
    occupied[i:end, j:last] <- TRUE
    owner[i:end, j:last] <- 0L
    owner[i:end, j] <- k
  }
  owner
}

docx_table <- function(x) {
  opts <- attr(x, "docx_options")
  nr <- x@nhead + nrow(x)
  nc <- ncol(x)
  # Unname the arguments so a column called deparse.level is data.
  body <- do.call(cbind, unname(lapply(x@data_body, as.character)))
  values <- rbind(
    if (nrow(x@group_data_j)) as.matrix(x@group_data_j),
    if (length(x@names)) x@names,
    body
  )
  if (nrow(values) != nr || ncol(values) != nc || nrow(x@style_other) != nr * nc) {
    stop("Word table dimensions do not match the resolved style grid.", call. = FALSE)
  }
  values[is.na(values)] <- ""
  styles <- x@style_other
  styles$background <- docx_colors(styles$background)
  styles$color <- docx_colors(styles$color)
  styles$align <- map_align(styles$align, "docx")
  styles$colspan[is.na(styles$colspan)] <- 1L
  styles$rowspan[is.na(styles$rowspan)] <- 1L


  # Table widths are relative to the printable page, cell widths relative
  # to the table. The grid uses the standalone page's 6.5 inches in twips.
  width <- x@width
  # Row names or rbind2() can introduce columns without specified widths.
  if (length(width) > 1L && length(width) != nc) width <- NULL
  total <- sum(width)
  fixed <- length(width) > 1L && total > 0
  fraction <- if (fixed) width / total else rep(1 / nc, nc)
  # Always give the grid widths, even for autofit tables. LibreOffice maps
  # vMerge continuations onto the grid by position: without widths, adjacent
  # merged columns collapse and the merged cells, their shading and their
  # borders land in the wrong place. Word still autofits auto-width tables.
  grid <- sprintf('<w:gridCol w:w="%d"/>', round(9360 * (if (total > 0) total else 1) * fraction))
  props <- paste0(
    if (length(opts$table_style)) {
      id <- gsub('"', "&quot;", docx_escape(opts$table_style), fixed = TRUE)
      sprintf('<w:tblStyle w:val="%s"/>', id)
    },
    if (total > 0) {
      sprintf('<w:tblW w:w="%d" w:type="pct"/>', round(5000 * total))
    } else {
      '<w:tblW w:w="0" w:type="auto"/>'
    },
    '<w:jc w:val="center"/>',
    if (fixed) '<w:tblLayout w:type="fixed"/>'
  )

  # The sorted style frame and the data matrix have identical linear
  # indices. Horizontal continuations disappear, vertical ones need a tc.
  owner <- docx_span_owners(styles, nr, nc)
  borders <- docx_borders(x@style_lines, nr, nc, x@nhead, styles)
  image_cells <- attr(x, "docx_image_cells")
  # Ordinary cells with the same properties can share XML construction.
  # Rich runs, merged cells and drawings need individual handling.
  cells <- matrix("", nr, nc)
  plain <- styles$colspan == 1 & styles$rowspan == 1 &
    owner == seq_along(owner) & !grepl("[$\001-\006\016]", values)
  if (!is.null(image_cells)) plain[!is.na(image_cells)] <- FALSE
  idx <- which(plain)
  if (length(idx)) {
    style_props <- styles[idx, STYLE_PROPS_BASE, drop = FALSE]
    widths <- if (fixed) round(5000 * fraction[styles$j])
    if (fixed) style_props$width <- widths[idx]
    key <- do.call(paste, c(style_props, as.data.frame(borders[idx, , drop = FALSE])))
    for (group in split(idx, key)) {
      k <- group[1]
      s <- lapply(styles, `[[`, k)
      cell <- docx_cell_properties(s, borders[k, ], 1L, "", widths[k])
      cells[group] <- paste0("<w:tc><w:tcPr>", cell, "</w:tcPr>",
                              docx_paragraph(values[group], s), "</w:tc>")
    }
  }
  for (pos in which(owner != 0L & !plain)) {
    k <- owner[pos]
    j <- (pos - 1L) %/% nr + 1L
    s <- lapply(styles, `[[`, k)
    span <- s$colspan
    continuation <- k != pos
    merge <- if (continuation) "continue" else if (s$rowspan > 1) "restart" else ""
    w <- if (fixed) round(5000 * sum(fraction[j:(j + span - 1L)]))
    cell <- docx_cell_properties(s, borders[pos, ], span, merge, w)
    image <- if (!is.null(image_cells) && !is.na(image_cells[k])) docx_image_marker(image_cells[k])
    p <- if (continuation) "<w:p/>" else docx_paragraph(values[k], s, image)
    cells[pos] <- paste0("<w:tc><w:tcPr>", cell, "</w:tcPr>", p, "</w:tc>")
  }
  rows <- paste0(
    "<w:tr><w:trPr>",
    if (!isTRUE(opts$split)) "<w:cantSplit/>",
    if (length(x@height)) sprintf('<w:trHeight w:val="%d" w:hRule="atLeast"/>', round(20 * DOCX_EM * x@height)),
    ifelse(seq_len(nr) <= x@nhead & !isFALSE(opts$repeat_header), "<w:tblHeader/>", ""),
    "</w:trPr>", do.call(paste0, unname(as.data.frame(cells))), "</w:tr>"
  )
  paste0("<w:tbl><w:tblPr>", props, "</w:tblPr><w:tblGrid>",
         paste(grid, collapse = ""), "</w:tblGrid>\n",
         paste(rows, collapse = "\n"), "\n</w:tbl>")
}

setMethod("finalize", "tinytable_docx", function(x, ...) {
  parts <- docx_table(x)
  if (length(x@caption)) {
    s <- x@style_caption
    s$color <- docx_colors(s$color)
    number <- isTRUE(attr(x, "docx_options")$number_caption)
    parts <- c(docx_paragraph(x@caption, s, keep = TRUE, number = number), parts)
  }
  s <- x@style_notes
  s$color <- docx_colors(s$color)
  for (k in seq_along(x@notes)) {
    note <- x@notes[[k]]
    if (is.list(note)) note <- note$text
    label <- names(x@notes)[k]
    if (length(label) && nzchar(label)) note <- paste0("\001", label, "\002 ", note)
    parts <- c(parts, docx_paragraph(note, s))
  }
  xml <- paste(parts, collapse = "\n")
  # Only a knitted document passes through Pandoc to resolve citations.
  if (!isTRUE(attr(x, "docx_pandoc"))) xml <- docx_literal_citations(xml)
  x@table_string <- xml
  x
})
