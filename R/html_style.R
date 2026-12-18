
# =============================================================================
# CSS Utility Layer
# =============================================================================

# HTML engines that use the tinytable stylesheet share its default rules.
get_default_line_color <- function(x) {
  if (identical(x@output, "html") && x@html_engine %in% c("tinytable", "bootstrap")) {
    "var(--tt-line-color)"
  } else if (identical(x@output, "typst")) {
    # NULL leaves the paint out of the Typst stroke, so the document's own
    # styling supplies it. See Issue #679.
    NULL
  } else {
    "black"
  }
}

style_to_css <- function(row) {
  out <- character()

  row$align <- map_align(row$align, "css")
  row$alignv <- map_alignv(row$alignv, "css")

  # simple properties
  if (isTRUE(row$bold))      out <- c(out, "font-weight: bold")
  if (isTRUE(row$italic))    out <- c(out, "font-style: italic")
  if (isTRUE(row$monospace)) out <- c(out, "font-family: monospace")
  if (isTRUE(row$smallcap))  out <- c(out, "font-variant: small-caps")
  if (!is.na(row$align))     {
    out <- c(out, paste0("text-align: ", row$align))
  }
  if (!is.na(row$alignv))    out <- c(out, paste0("vertical-align: ", row$alignv))
  if (!is.na(row$fontsize))  out <- c(out, paste0("font-size: ", format_markup_unit(row$fontsize, "em")))
  if (!is.na(row$indent))    out <- c(out, paste0("padding-left: ", format_markup_unit(row$indent, "em")))
  if (!is.na(row$color)) {
    out <- c(out, paste0("color: ", standardize_colors(row$color, "hex")))
  }
  if (!is.na(row$background)) {
    out <- c(out, paste0("background-color: ", standardize_colors(row$background, "hex")))
  }
  if (!is.na(row$html_css)) {
    out <- c(out, html_css = row$html_css)
  }

  # text decorations can be multiple
  td <- c()
  if (isTRUE(row$underline)) td <- c(td, "underline")
  if (isTRUE(row$strikeout)) td <- c(td, "line-through")
  if (length(td)) out <- c(out, paste0("text-decoration: ", paste(td, collapse = " ")))

  # combine
  out <- paste(out, collapse = "; ")
  return(out)
}

# Vectorized counterpart used by the HTML backend. Keeping the property order
# identical to style_to_css() preserves byte-for-byte CSS output while avoiding
# one-row data-frame extraction and S3 dispatch for every styled cell.
styles_to_css <- function(x) {
  n <- nrow(x)
  if (n == 0L) {
    return(character())
  }

  css <- matrix("", nrow = n, ncol = 12L)
  css[which(x$bold %in% TRUE), 1L] <- "font-weight: bold"
  css[which(x$italic %in% TRUE), 2L] <- "font-style: italic"
  css[which(x$monospace %in% TRUE), 3L] <- "font-family: monospace"
  css[which(x$smallcap %in% TRUE), 4L] <- "font-variant: small-caps"

  align <- map_align(x$align, "css")
  idx <- which(!is.na(align))
  css[idx, 5L] <- paste0("text-align: ", align[idx])

  alignv <- map_alignv(x$alignv, "css")
  idx <- which(!is.na(alignv))
  css[idx, 6L] <- paste0("vertical-align: ", alignv[idx])

  idx <- which(!is.na(x$fontsize))
  css[idx, 7L] <- paste0("font-size: ", format_markup_unit(x$fontsize[idx], "em"))
  idx <- which(!is.na(x$indent))
  css[idx, 8L] <- paste0("padding-left: ", format_markup_unit(x$indent[idx], "em"))

  color <- normalize_colors(x$color, "hex", default = NA_character_)
  idx <- which(!is.na(color))
  css[idx, 9L] <- paste0("color: ", color[idx])
  background <- normalize_colors(x$background, "hex", default = NA_character_)
  idx <- which(!is.na(background))
  css[idx, 10L] <- paste0("background-color: ", background[idx])

  # An opaque cell covers the table surface. Use the same contrast threshold
  # as tinytable_watch_rules(), leaving explicit per-edge colors untouched.
  opaque <- which(grepl("^(black|white|#([0-9a-f]{3}|[0-9a-f]{6}(ff)?))$", background, ignore.case = TRUE))
  if (length(opaque)) {
    colors <- unique(background[opaque])
    rgb <- grDevices::col2rgb(colors) / 255
    linear <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    luminance <- drop(c(0.2126, 0.7152, 0.0722) %*% linear)
    contrast <- ifelse(luminance + 0.05 >= sqrt(0.05 * 1.05), "black", "white")
    css[opaque, 10L] <- paste0(
      css[opaque, 10L], "; --tt-line-color: var(--tt-print-line, ",
      contrast[match(background[opaque], colors)], ")"
    )
  }

  idx <- which(!is.na(x$html_css))
  css[idx, 11L] <- x$html_css[idx]
  decorations <- paste(
    ifelse(x$underline %in% TRUE, "underline", ""),
    ifelse(x$strikeout %in% TRUE, "line-through", "")
  )
  decorations <- trimws(decorations)
  idx <- which(nzchar(decorations))
  css[idx, 12L] <- paste0("text-decoration: ", decorations[idx])

  out <- css[, 1L]
  for (k in 2:ncol(css)) {
    idx <- which(nzchar(css[, k]))
    if (length(idx)) {
      out[idx] <- paste0(out[idx], ifelse(nzchar(out[idx]), "; ", ""), css[idx, k])
    }
  }
  out
}


# Match inst/assets/tinytable.css even with an older custom stylesheet
# that draws only solid rules on the ::before and ::after pseudo-elements.
line_type_css <- function(table_id, css_rule = NULL) {
  # Replacement stylesheets (including RevealJS) may omit both the default
  # line color and the pseudo-elements that actually draw the borders.
  custom <- !is.null(css_rule) && !css_rule %in% c("tinytable", "dark")
  before <- after <- ""
  fallback <- ", black"
  if (custom) {
    fallback <- ", currentColor"
    base <- 'content: ""; position: absolute; pointer-events: none; '
    before <- paste0(base,
      "top: var(--trim-top-left, var(--trim-top-right, 0)); left: var(--trim-left-top, 0); ",
      "right: var(--trim-right-top, 0); bottom: 0; z-index: 1; "
    )
    after <- paste0(base,
      "left: var(--trim-bottom-left, 0); right: var(--trim-bottom-right, 0); ",
      "bottom: var(--trim-left-bottom, var(--trim-right-bottom, 0)); z-index: 2; "
    )
  }
  border <- function(side) {
    sprintf(
      "border-%1$s: calc(var(--border-%1$s) * var(--line-width-%1$s)) var(--line-type-%1$s, solid) var(--line-color-%1$s%2$s);",
      side, fallback
    )
  }
  selector <- sprintf('    #%s :is(td, th)[class*="tinytable_css_"]', table_id)
  paste0(
    selector, "::before { ", before, paste(border(c("top", "right", "left")), collapse = " "), " }\n",
    selector, "::after { ", after, "height: 0; background: none; ", border("bottom"), " }"
  )
}


line_to_css <- function(
  border_top = 0,
  border_right = 0,
  border_bottom = 0,
  border_left = 0,
  color_top = "black",
  color_right = "black",
  color_bottom = "black",
  color_left = "black",
  width_top = .1,
  width_right = .1,
  width_bottom = .1,
  width_left = .1,
  type_top = "solid",
  type_right = "solid",
  type_bottom = "solid",
  type_left = "solid",
  trim_top_left = 0,
  trim_top_right = 0,
  trim_bottom_left = 0,
  trim_bottom_right = 0,
  trim_left_top = 0,
  trim_left_bottom = 0,
  trim_right_top = 0,
  trim_right_bottom = 0
) {
  width_bottom <- format_markup_num(width_bottom)
  width_left <- format_markup_num(width_left)
  width_right <- format_markup_num(width_right)
  width_top <- format_markup_num(width_top)
  trim_bottom_left <- format_markup_num(trim_bottom_left)
  trim_bottom_right <- format_markup_num(trim_bottom_right)
  trim_left_bottom <- format_markup_num(trim_left_bottom)
  trim_left_top <- format_markup_num(trim_left_top)
  trim_right_bottom <- format_markup_num(trim_right_bottom)
  trim_right_top <- format_markup_num(trim_right_top)
  trim_top_left <- format_markup_num(trim_top_left)
  trim_top_right <- format_markup_num(trim_top_right)

  out <- sprintf('
    position: relative;
    --border-bottom: %s;
    --border-left: %s;
    --border-right: %s;
    --border-top: %s;
    --line-color-bottom: %s;
    --line-color-left: %s;
    --line-color-right: %s;
    --line-color-top: %s;
    --line-width-bottom: %sem;
    --line-width-left: %sem;
    --line-width-right: %sem;
    --line-width-top: %sem;
    --line-type-bottom: %s;
    --line-type-left: %s;
    --line-type-right: %s;
    --line-type-top: %s;
    --trim-bottom-left: %s%%;
    --trim-bottom-right: %s%%;
    --trim-left-bottom: %s%%;
    --trim-left-top: %s%%;
    --trim-right-bottom: %s%%;
    --trim-right-top: %s%%;
    --trim-top-left: %s%%;
    --trim-top-right: %s%%;
    ',
    border_bottom, border_left, border_right, border_top,
    color_bottom, color_left, color_right, color_top,
    width_bottom, width_left, width_right, width_top,
    type_bottom, type_left, type_right, type_top,
    trim_bottom_left, trim_bottom_right, trim_left_bottom, trim_left_top,
    trim_right_bottom, trim_right_top, trim_top_left, trim_top_right
  )
  gsub("\\s+", " ", out)
}

# Combine all rules for each edge. Color and type use the first supplied
# value, width uses the maximum, and trims are additive.
html_border_css <- function(x, lines, ids, cells) {
  color <- normalize_colors(lines$line_color, "hex", preserve_css_vars = TRUE)
  width <- lines$line_width
  width[is.na(width)] <- 0.1
  left <- grepl("l", lines$line_trim)
  right <- grepl("r", lines$line_trim)
  params <- list()
  sides <- c(t = "top", r = "right", b = "bottom", l = "left")
  for (side in names(sides)) {
    name <- sides[[side]]
    k <- which(grepl(side, lines$line, fixed = TRUE))
    first <- function(values, default) {
      valid <- k[!is.na(values[k])]
      out <- values[valid[match(cells, ids[valid])]]
      out[is.na(out)] <- default
      out
    }
    params[[paste0("border_", name)]] <- as.integer(cells %in% ids[k])
    params[[paste0("color_", name)]] <- first(color, get_default_line_color(x))
    params[[paste0("type_", name)]] <- first(lines$line_type, "solid")
    widest <- k[order(width[k], decreasing = TRUE)]
    widths <- width[widest[match(cells, ids[widest])]]
    widths[is.na(widths)] <- 0.1
    params[[paste0("width_", name)]] <- widths
    trim <- function(mask) 3 * (cells %in% ids[k[mask[k]]])
    if (side %in% c("t", "b")) {
      params[[paste0("trim_", name, "_left")]] <- trim(left)
      params[[paste0("trim_", name, "_right")]] <- trim(right)
    } else {
      both <- trim(if (side == "l") left else right)
      params[[paste0("trim_", name, "_top")]] <- both
      params[[paste0("trim_", name, "_bottom")]] <- both
    }
  }
  do.call(line_to_css, params)
}

# Standard HTML emits final attributes during build_eval().
setMethod("style_eval", "tinytable_html", function(x, ...) x)

html_cell_styles <- function(x) {
  inputs <- style_backend_inputs(x, STYLE_PROPS_HTML)
  other <- inputs$other
  lines <- inputs$lines
  nr <- nrow(x) + x@nhead
  index <- function(d) d$i + x@nhead + (d$j - 1L) * nr
  other_idx <- index(other)
  line_idx <- integer()
  line_css <- character()
  if (!is.null(lines)) {
    valid <- lines$i > -x@nhead & lines$i <= nrow(x) & lines$j %in% seq_len(ncol(x))
    lines <- lines[which(valid), , drop = FALSE]
    if (nrow(lines)) {
      positions <- index(lines)
      line_idx <- sort(unique(positions))
      line_css <- html_border_css(x, lines, positions, line_idx)
    }
  }
  ids <- union(line_idx, other_idx)
  border <- line_css[match(ids, line_idx)]
  text <- styles_to_css(other)[match(ids, other_idx)]
  merged <- ifelse(is.na(border), text,
    ifelse(is.na(text) | !nzchar(text), border, paste(border, text, sep = "; ")))
  keep <- which(nzchar(merged) & !is.na(merged))
  # Scope short class names to the table. Preserve the old cascade: rules
  # appear in reverse order of the first cell of each distinct style.
  attrs <- matrix("", nr, ncol(x))
  rules <- character()
  if (length(keep)) {
    key <- paste(!is.na(border[keep]), merged[keep])
    first <- which(!duplicated(key))
    first <- first[order(ids[keep[first]], decreasing = TRUE)]
    # The bundled CSS creates two pseudo-elements for every border class.
    # Text-only styles need neither. Keep positioning for embedded content.
    css <- merged[keep[first]]
    has_border <- !is.na(border[keep[first]]) | grepl("--border-", css, fixed = TRUE)
    classes <- paste0(ifelse(has_border, "tinytable_css_", "tt-s"), seq_along(first))
    css[!has_border] <- paste("position: relative;", css[!has_border])
    attrs[ids[keep]] <- classes[match(key, key[first])]
    rules <- sprintf(
      "    #tinytable_%1$s td.%2$s, #tinytable_%1$s th.%2$s { %3$s }",
      x@id, classes, css
    )
    if (any(lines$line_type != "solid", na.rm = TRUE)) {
      rules <- c(rules, line_type_css(paste0("tinytable_", x@id), x@html_css_rule))
    }
  }

  # A covered cell contributes its own classes to the visible anchor.
  # Group headers already have native spans and use only the anchor style.
  first_row <- if (length(x@names)) 0L else 1L
  spans <- which(other$i >= first_row & (other$rowspan > 1 | other$colspan > 1))
  for (k in rev(spans)) {
    row <- other$i[k] + x@nhead
    col <- other$j[k]
    if (is.na(attrs[row, col])) next
    h <- max(1L, other$rowspan[k], na.rm = TRUE)
    w <- max(1L, other$colspan[k], na.rm = TRUE)
    rows <- row:min(nr, row + h - 1L)
    cols <- col:min(ncol(x), col + w - 1L)
    values <- unique(as.vector(attrs[rows, cols]))
    attrs[rows, cols] <- NA_character_
    attrs[row, col] <- paste(values[!is.na(values) & nzchar(values)], collapse = " ")
  }
  styled <- which(nzchar(attrs) & !is.na(attrs))
  attrs[styled] <- sprintf(' class="%s"', attrs[styled])
  for (k in spans) {
    pos <- other_idx[k]
    if (is.na(attrs[pos])) next
    attrs[pos] <- sprintf('%s rowspan="%d" colspan="%d"', attrs[pos],
      max(1L, other$rowspan[k], na.rm = TRUE), max(1L, other$colspan[k], na.rm = TRUE))
  }
  list(attrs = attrs, rules = rules)
}

html_width_style <- function(x) {
  width <- x@width
  if (length(width) <= 1L || length(width) != ncol(x) || sum(width) == 0) {
    x@style <- data.frame()
    return(x)
  }
  css <- sprintf("width: %s;", format_markup_unit(width / sum(width) * 100, "%"))
  style_tt_lazy(x, j = seq_along(width), html_css = css)
}
