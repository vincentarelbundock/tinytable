#' @section Dependencies:
#'
#' * `.pdf` output requires a full LaTeX installation on the local computer.
#' * `.png` output requires the `webshot2` package.
#' * Embedding images in portable HTML or Typst tables and encoding Quarto Markdown for LaTeX require the `xfun` package.
#' * Standalone `.docx` files use the system `zip` command via `utils::zip()` or the optional `zip` package. Pandoc is unnecessary for standalone Word export.
