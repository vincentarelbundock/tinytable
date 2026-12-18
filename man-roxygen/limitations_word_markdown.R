#' @section Markdown limitations:
#'
#' Markdown is a text-only format that only supports these styles: italic, bold, strikeout. The `width` argument is also unavailable.
#' These limitations exist because there is no standard markdown syntax for the other styling options.
#' 
#' However, in terminals (consoles) that support it, `tinytable` can display colors and text styles using 
#' ANSI escape codes by setting `theme_markdown(ansi = TRUE)`. This allows for rich formatting in 
#' compatible terminal environments.
#'
#' @section Word output:
#'
#' Word tables are editable. Cell styles, colors, borders, row and column groups,
#' merged cells, widths, captions and notes are written directly as WordprocessingML.
#' Use `theme_docx()` to control pagination and caption numbering.
#' Word uses 11 points per em. Decimal alignment centers the text. Trimmed rules
#' span the full cell. HTML CSS and LaTeX commands are specific to their own formats.
#' Use `format_tt(markdown = TRUE)` for simple inline emphasis, code and links.
#' For full Pandoc Markdown processing in a knitted document, set the
#' `tinytable_print_output` option to `"markdown"` and accept Markdown's styling limits.
