# Word measures type in half-points, lengths in twips, and borders in
# eighths of a point. Use the standalone Normal style's 11pt as one em.
DOCX_EM <- 11

docx_escape <- function(text) {
  text <- enc2utf8(as.character(text))
  text <- gsub("[\u0001-\u0008\u000B\u000C\u000E-\u001F\ufffe\uffff]", "", text, perl = TRUE)
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  gsub(">", "&gt;", text, fixed = TRUE)
}

docx_colors <- function(colors) {
  keys <- unique(colors[!is.na(colors)])
  if (!length(keys)) return(rep(NA_character_, length(colors)))
  normalized <- standardize_colors(keys)
  normalized[keys == "transparent"] <- "transparent"
  rgb <- vapply(normalized, function(color) {
    rgba <- tryCatch(grDevices::col2rgb(color, alpha = TRUE), error = function(e) NULL)
    if (is.null(rgba)) {
      warning("Unrecognized Word color: ", color, call. = FALSE)
      return(NA_character_)
    }
    if (rgba[4] == 0) return(NA_character_)
    # Word has no alpha channel for cell shading. Composite over white.
    paste(sprintf("%02X", round(255 - (255 - rgba[1:3]) * rgba[4] / 255)), collapse = "")
  }, character(1))
  unname(rgb[match(colors, keys)])
}

# Missing properties inherit the reference style. Explicit FALSE must
# disable an inherited style, including a table style set in theme_docx().
docx_toggle <- function(value, tag) {
  if (isTRUE(value)) return(sprintf("<w:%s/>", tag))
  if (isFALSE(value)) return(sprintf('<w:%s w:val="0"/>', tag))
  ""
}

docx_run_properties <- function(s) {
  # Each property is either a scalar or absent for captions and notes.
  paste0("",
    if (isTRUE(s$monospace)) '<w:rFonts w:ascii="Courier New" w:hAnsi="Courier New"/>',
    if (isFALSE(s$monospace)) '<w:rFonts w:asciiTheme="minorHAnsi" w:hAnsiTheme="minorHAnsi"/>',
    docx_toggle(s$bold, "b"),
    docx_toggle(s$italic, "i"),
    docx_toggle(s$smallcap, "smallCaps"),
    docx_toggle(s$strikeout, "strike"),
    if (length(s$color) && !is.na(s$color)) sprintf('<w:color w:val="%s"/>', s$color),
    if (length(s$fontsize) && !is.na(s$fontsize)) {
      sprintf('<w:sz w:val="%d"/>', max(2, round(2 * DOCX_EM * s$fontsize)))
    },
    if (isTRUE(s$underline)) '<w:u w:val="single"/>',
    if (isFALSE(s$underline)) '<w:u w:val="none"/>'
  )
}

docx_borders <- function(lines, nr, nc, nhead, styles) {
  # Index by the same column-major offset as the sorted style grid.
  out <- matrix("", nr * nc, 4L, dimnames = list(NULL, c("t", "l", "b", "r")))
  valid <- lines$i > -nhead & lines$i <= nr - nhead & lines$j %in% seq_len(nc)
  lines <- lines[which(valid), , drop = FALSE]
  if (!nrow(lines)) return(out)
  edge <- c(t = "top", l = "left", b = "bottom", r = "right")[lines$line]
  type <- lines$line_type
  type[is.na(type) | type == "solid"] <- "single"
  type[lines$line_width == 0] <- "nil"
  size <- pmin(96, pmax(2, round(8 * DOCX_EM * lines$line_width)))
  color <- docx_colors(lines$line_color)
  color[is.na(color)] <- "auto"
  xml <- sprintf('<w:%s w:val="%s" w:sz="%d" w:color="%s"/>', edge, type, size, color)
  pos <- lines$i + nhead + (lines$j - 1L) * nr
  side <- match(lines$line, colnames(out))
  # Use the order of the resolved rules to compare conflicting edges.
  # A rule on the anchor applies to the entire merged cell. Also consider
  # rules on its physical perimeter, ignoring borders inside the merge.
  rank <- matrix(0L, nr * nc, 4L, dimnames = dimnames(out))
  rank[cbind(pos, side)] <- seq_len(nrow(lines))
  for (k in which(styles$colspan > 1L | styles$rowspan > 1L)) {
    top <- k + (seq_len(styles$colspan[k]) - 1L) * nr
    left <- k + seq_len(styles$rowspan[k]) - 1L
    bottom <- top + styles$rowspan[k] - 1L
    right <- left + (styles$colspan[k] - 1L) * nr
    b <- max(rank[c(k, bottom), "b"])
    rank[k, "t"] <- max(rank[top, "t"])
    rank[left, "l"] <- pmax(rank[k, "l"], rank[left, "l"])
    rank[left, "r"] <- pmax(rank[k, "r"], rank[right, "r"])
    rank[left[-1L], "t"] <- 0L
    rank[left, "b"] <- 0L
    rank[bottom[1L], "b"] <- b
  }
  out[] <- c("", xml)[rank + 1L]
  out
}

docx_cell_properties <- function(s, border, span, merge, width) {
  paste0("",
    if (!is.null(width)) sprintf('<w:tcW w:w="%d" w:type="pct"/>', width),
    if (span > 1) sprintf('<w:gridSpan w:val="%d"/>', span),
    if (nzchar(merge)) sprintf('<w:vMerge w:val="%s"/>', merge),
    if (any(nzchar(border))) paste0("<w:tcBorders>", paste(border, collapse = ""), "</w:tcBorders>"),
    if (!is.na(s$background)) sprintf('<w:shd w:val="clear" w:fill="%s"/>', s$background),
    if (!is.na(s$alignv)) {
      sprintf('<w:vAlign w:val="%s"/>', switch(s$alignv, t = "top", m = "center", b = "bottom"))
    }
  )
}
