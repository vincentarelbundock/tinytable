#' Word table layout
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
theme_docx <- function(x, repeat_header = TRUE, split = FALSE,
                       table_style = NULL, number_caption = FALSE) {
  assert_flag(repeat_header)
  assert_flag(split)
  assert_string(table_style, null.ok = TRUE)
  assert_flag(number_caption)
  options <- list(repeat_header = repeat_header, split = split,
                  table_style = table_style, number_caption = number_caption)
  build_prepare(x, function(x) {
    attr(x, "docx_options") <- options
    x
  }, output = "docx")
}
