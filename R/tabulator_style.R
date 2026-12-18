#' Internal styling function
#'
#' @inheritParams style_tt
#' @keywords internal
#' @noRd
setMethod(
  f = "style_eval",
  signature = "tinytable_tabulator",
  definition = function(x,
                        i = NULL,
                        j = NULL,
                        bold = FALSE,
                        italic = FALSE,
                        monospace = FALSE,
                        underline = FALSE,
                        strikeout = FALSE,
                        color = NULL,
                        background = NULL,
                        fontsize = NULL,
                        align = NULL,
                        alignv = NULL,
                        line = NULL,
                        line_color = "black",
                        line_width = 0.1,
                        colspan = NULL,
                        rowspan = NULL,
                        indent = 0,
                        ...) {

    x <- tabulator_apply_styles(x)
    return(x)
  })


#' Apply styles to Tabulator table
#' @keywords internal
#' @noRd
tabulator_apply_styles <- function(x) {
  if (nrow(x@style) == 0) return(x)

  # Use populated @style_other from build_tt() (Tabulator ignores line styles)
  other <- filter_style_other(x@style_other, STYLE_PROPS_TABULATOR)

  # Precompute field names once (dots/spaces -> underscores)
  field_names <- tabulator_clean_column_name(names(x@data))

  align <- which(is.na(x@style$i) & (!is.na(x@style$align) | !is.na(x@style$alignv)))
  for (idx in align) {
    x <- tabulator_apply_column_alignment(x, x@style[idx, ], field_names)
  }

  # Tabulator displays only body rows. Work in its original row order,
  # including when the displayed table also has synthetic group rows.
  rows <- match(other$i, x@index_body)
  css <- styles_to_css(other)
  use <- which(!is.na(rows) & nzchar(css))
  if (!length(use)) return(x)

  css_rules <- character()
  targets <- list()
  for (idx in split(use, other$j[use])) {
    field <- field_names[other$j[idx[1L]]]
    rules <- unique(css[idx])
    if (length(rules) == 1L && length(idx) == length(x@index_body)) {
      css_rules <- c(css_rules, sprintf(
        "$TINYTABLE_ID .tabulator-cell[tabulator-field='%s'] { %s }", field, rules
      ))
    } else {
      classes <- paste0("tinytable_style_", length(css_rules) + seq_along(rules))
      css_rules <- c(css_rules, sprintf("$TINYTABLE_ID .%s { %s }", classes, rules))
      targets[[field]] <- data.frame(
        row = rows[idx],
        entry = sprintf("'%s':'%s'", field, classes[match(css[idx], rules)])
      )
    }
  }

  # Append CSS rules once
  if (length(css_rules) > 0) {
    css_block <- paste(css_rules, collapse = "\n")
    if (nchar(x@tabulator_css_rule) > 0) {
      x@tabulator_css_rule <- paste(x@tabulator_css_rule, css_block, sep = "\n")
    } else {
      x@tabulator_css_rule <- css_block
    }
  }

  # Build cellStyles map keyed by row index (stable across sorts)
  if (length(targets) > 0) {
    cells <- do.call(rbind, unname(targets))
    entries <- split(cells$entry, cells$row)
    map_entries <- sprintf("[%s,{%s}]", names(entries),
      vapply(entries, paste, character(1), collapse = ","))
    map_str <- paste0("[", paste(map_entries, collapse = ","), "]")

    js_block <- sprintf(
      "const cellStyles_tinytable_%s = new Map(%s);",
      x@id,
      map_str
    )

    # Append to post_init
    if (is.null(x@tabulator_post_init) || nchar(x@tabulator_post_init) == 0) {
      x@tabulator_post_init <- js_block
    } else {
      x@tabulator_post_init <- paste(x@tabulator_post_init, js_block, sep = "\n")
    }

    # Add rowFormatter to options
    row_formatter <- sprintf(
      "index: '_tinytable_row_index',\n    rowFormatter: function(row) {\n      const d = row.getData();\n      const rowIdx = d._tinytable_row_index;\n      const spec = cellStyles_tinytable_%s.get(rowIdx);\n      if (!spec) return;\n      for (const [field, cls] of Object.entries(spec)) {\n        const cell = row.getCell(field);\n        if (cell) cell.getElement().classList.add(cls);\n      }\n    }",
      x@id
    )

    # Prepend to tabulator_options
    if (nchar(x@tabulator_options) > 0) {
      x@tabulator_options <- paste0(row_formatter, ",\n    ", x@tabulator_options)
    } else {
      x@tabulator_options <- row_formatter
    }
  }

  return(x)
}


#' Apply column-wide alignment
#' @keywords internal
#' @noRd
tabulator_apply_column_alignment <- function(x, style_row, field_names) {
  j_indices <- style_row$j[[1]]

  for (j in j_indices) {
    col_name <- field_names[j]

    # Initialize column styling if needed
    if (is.null(x@tabulator_column_styles)) {
      x@tabulator_column_styles <- list()
    }
    if (is.null(x@tabulator_column_styles[[col_name]])) {
      x@tabulator_column_styles[[col_name]] <- list()
    }

    # Map align values
    if (!is.na(style_row$align)) {
      x@tabulator_column_styles[[col_name]]$hozAlign <-
        map_align(style_row$align, "tabulator")
    }

    # Map alignv values (Tabulator vertAlign uses the CSS top/middle/bottom values)
    if (!is.na(style_row$alignv)) {
      x@tabulator_column_styles[[col_name]]$vertAlign <-
        map_alignv(style_row$alignv, "css")
    }
  }

  return(x)
}
