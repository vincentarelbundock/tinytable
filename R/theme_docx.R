#' Word table layout
#'
#' Each call updates only the supplied settings. By default, headers repeat,
#' rows stay together, and captions are unnumbered.
#'
#' @inheritParams theme_tinytable
#' @param repeat_header Repeat the column names and group headers on new pages.
#' @param split Allow a row to break across pages.
#' @param table_style Optional Word table style ID from the reference document
#'   used by Quarto or R Markdown. Direct cell formatting takes precedence.
#' @param number_caption Prefix the caption with a Word table sequence field.
#'   Update fields in Word to refresh the numbers after combining tables.
#' @return A modified `tinytable` object.
#' @export
#' @examples
#' tt(head(iris), caption = "Iris measurements") |>
#'   theme_docx(number_caption = TRUE)
theme_docx <- function(x, repeat_header = NULL, split = NULL,
                       table_style = NULL, number_caption = NULL) {
  assert_flag(repeat_header, null.ok = TRUE)
  assert_flag(split, null.ok = TRUE)
  assert_string(table_style, null.ok = TRUE)
  assert_flag(number_caption, null.ok = TRUE)
  options <- list(repeat_header = repeat_header, split = split,
                  table_style = table_style, number_caption = number_caption)
  build_prepare(x, function(x) {
    current <- attr(x, "docx_options")
    supplied <- !vapply(options, is.null, logical(1))
    current[names(options)[supplied]] <- options[supplied]
    attr(x, "docx_options") <- current
    x
  }, output = "docx")
}
