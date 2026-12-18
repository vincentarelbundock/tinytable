docx_image_marker <- function(index) paste0("\003", index, "\004")

# Only final markers count. A later plot can replace a cell, and a merge
# can hide it. Never copy the corresponding unused files into the archive.
docx_image_indices <- function(x) {
  if (!length(attr(x, "docx_images"))) return(integer())
  xml <- x@table_string
  tokens <- regmatches(xml, gregexpr("\003[0-9]+\004", xml))[[1L]]
  unique(as.integer(substr(tokens, 2L, nchar(tokens) - 1L)))
}

# plot_tt() stores an index in the cell so neither user text nor a
# filename is ever interpolated into XML as markup.
docx_drawings <- function(x, indices) {
  xml <- x@table_string
  images <- attr(x, "docx_images")
  if (!length(indices)) return(xml)
  drawings <- vapply(indices, function(i) {
    img <- images[i, ]
    # One point is 12700 English Metric Units.
    cy <- round(img$height * DOCX_EM * 12700)
    ratio <- img$ratio
    if (endsWith(img$target, ".png")) {
      header <- readBin(img$path, "raw", 24)
      if (length(header) == 24) {
        size <- readBin(header[17:24], "integer", 2, endian = "big")
        ratio <- size[1] / size[2]
      }
    }
    extent <- sprintf('cx="%d" cy="%d"', round(cy * ratio), cy)
    paste0(
      '<w:r><w:drawing><wp:inline xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing">',
      '<wp:extent ', extent, '/><wp:docPr id="', i, '" name="', img$id, '"/>',
      '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main">',
      '<a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">',
      '<pic:pic xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture">',
      '<pic:nvPicPr><pic:cNvPr id="0" name="', img$id, '"/><pic:cNvPicPr/></pic:nvPicPr>',
      '<pic:blipFill><a:blip r:embed="', img$id, '"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>',
      '<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext ', extent, '/></a:xfrm>',
      '<a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr>',
      '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>'
    )
  }, character(1))
  # Replace all occurrences together, including repeated or reordered markers.
  pos <- gregexpr("\003[0-9]+\004", xml)
  ids <- match(regmatches(xml, pos)[[1L]], docx_image_marker(indices))
  regmatches(xml, pos) <- list(drawings[ids])
  xml
}

# Pandoc owns the relationships in a knitted document and resolves
# citations. Give it a single paragraph per image or citation cell,
# keeping adjacent styled runs as raw inlines.
docx_knit <- function(x) {
  xml <- x@table_string
  images <- attr(x, "docx_images")
  marker <- "\003[0-9]+\004|\020.*?\021"
  if (!grepl(marker, xml, perl = TRUE)) return(knitr_fence(xml, "openxml"))

  pandoc_paragraph <- function(p) {
    # Pandoc generates a new paragraph with its own style. Keep our opening
    # tag and properties, commenting out just the opening markup generated
    # by Pandoc. Its closing tag completes the paragraph.
    prefix <- regmatches(p, regexpr("^<w:p><w:pPr>.*?</w:pPr>", p, perl = TRUE))
    runs <- substring(p, nchar(prefix) + 1L)
    runs <- sub("</w:p>$", "", runs)
    parts <- regmatches(runs, gregexpr(marker, runs, perl = TRUE), invert = NA)[[1]]
    for (k in seq_along(parts)) {
      value <- parts[k]
      if (k == 1L) value <- paste0("-->", value)
      if (!nzchar(value)) next
      if (k %% 2L == 0L && startsWith(value, "\020")) {
        # A Markdown citation, resolved by Pandoc's citeproc or Quarto.
        parts[k] <- sub("^.*\022", "", substr(value, 1L, nchar(value) - 1L))
      } else if (k %% 2L == 0L) {
        i <- as.integer(substr(value, 2L, nchar(value) - 1L))
        path <- images$path[i]
        if (grepl("^https?://", path, ignore.case = TRUE)) {
          # Preserve existing percent escapes while encoding delimiters.
          path <- utils::URLencode(path, repeated = TRUE)
          path <- gsub("%25([[:xdigit:]]{2})", "%\\1", path)
          path <- gsub("&", "&amp;", path, fixed = TRUE)
        } else {
          if (!grepl("[.](png|jpe?g|gif|svg)$", path, ignore.case = TRUE) || !file.exists(path)) {
            stop("Knitted Word images must be local PNG, JPEG, GIF, or SVG files or HTTP(S) URLs.", call. = FALSE)
          }
          path <- knitr::image_uri(path)
        }
        height <- format_markup_num(images$height[i] * DOCX_EM / 72)
        parts[k] <- sprintf("![](<%s>){height=%sin}", path, height)
      } else {
        # Literal backticks in user text must not end a raw inline.
        value <- gsub("`", "&#96;", value, fixed = TRUE)
        parts[k] <- paste0("`", value, "`{=openxml}")
      }
    }
    paste0(prefix, "<!--\n```\n\n", paste(parts, collapse = ""), "\n\n```{=openxml}\n")
  }

  pattern <- "<w:p>(?:(?!</w:p>).)*?(?:\003[0-9]+\004|\020).*?</w:p>"
  matches <- gregexpr(pattern, xml, perl = TRUE)
  paragraphs <- regmatches(xml, matches)[[1]]
  regmatches(xml, matches) <- list(vapply(paragraphs, pandoc_paragraph, character(1)))
  knitr_fence(xml, "openxml")
}
