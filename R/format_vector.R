#' Format a Vector
#'
#' @details
#' This function formats a vector by passing it to `format_tt()`. All formatting arguments must be of length 1 or `length(x)`.
#'
#' @param x A vector to be formatted.
#' @param output Output format. One of "html", "latex", "typst", "docx", "markdown", etc.
#' @inheritParams format_tt
#' @return For `output = "docx"`, the result contains WordprocessingML runs.
#' A character vector with formatted values.
#' @export
#' @examples
#' # Format numeric vector
#' format_vector(c(1234.567, 9876.543), digits = 2, num_mark_big = ",")
#'
#' # Omit leading zeros for correlations
#' format_vector(c(-0.35, 0.82), digits = 2, num_zero_leading = FALSE)
#'
#' # Format dates
#' dates <- as.Date(c("2023-01-01", "2023-12-31"))
#' format_vector(dates, date = "%B %d, %Y")
#'
#' # Format logical values
#' format_vector(c(TRUE, FALSE, TRUE), bool = function(x) ifelse(x, "Yes", "No"))
format_vector <- function(
    x,
    output = "html",
    digits = NULL,
    num_fmt = "significant",
    num_zero = FALSE,
    num_suffix = FALSE,
    num_mark_big = "",
    num_mark_dec = getOption("OutDec", default = "."),
    date = NULL,
    bool = NULL,
    math = FALSE,
    other = NULL,
    replace = FALSE,
    escape = FALSE,
    markdown = FALSE,
    quarto = FALSE,
    fn = NULL,
    sprintf = NULL,
    linebreak = NULL,
    num_zero_leading = TRUE) {
  assert_atomic_vector(x)

  # Convert vector to data frame and then to tinytable
  df <- data.frame(x = x, stringsAsFactors = FALSE)
  tt_obj <- tt(df, output = output)

  # Apply formatting (specify j = 1 to target the single column)
  result <- format_tt(
    tt_obj,
    j = 1,
    digits = digits,
    num_fmt = num_fmt,
    num_zero = num_zero,
    num_zero_leading = num_zero_leading,
    num_suffix = num_suffix,
    num_mark_big = num_mark_big,
    num_mark_dec = num_mark_dec,
    date = date,
    bool = bool,
    math = math,
    other = other,
    replace = replace,
    escape = escape,
    markdown = markdown,
    quarto = quarto,
    fn = fn,
    sprintf = sprintf,
    linebreak = linebreak
  )

  # A vector needs formatted values only. Layout would insert synthetic
  # headers and padding in Markdown, and render a throwaway table elsewhere.
  result <- sanitize_output(result, output)
  if (output == "markdown" && is.character(x)) result@data_body[[1L]] <- x
  formatted_data <- build_format(result, infer_output(result))@data_body[[1L]]
  if (output %in% c("markdown", "docx")) {
    # tt() initially renders NA as text. Preserve missing inputs in the
    # vector API unless the caller supplied a replacement or formatter.
    if (isFALSE(replace) && is.null(fn) && is.null(other) && is.null(bool)) {
      missing <- is.na(x)
      if (is.numeric(x) || is.complex(x)) missing <- missing & !is.nan(x)
      formatted_data[missing] <- NA_character_
    }
  }
  if (output == "docx") {
    return(vapply(formatted_data, docx_runs, character(1), style = list(), USE.NAMES = FALSE))
  }
  return(formatted_data)
}
