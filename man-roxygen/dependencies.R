#' @section Dependencies:
#'
#' * `.pdf` output requires a full LaTeX installation on the local computer.
#' * `.png` output requires the `webshot2` package.
#' * `.html` self-contained files and `theme_typst(portable = TRUE)` require the `base64enc` package.
#' * Standalone `.docx` files use the system `zip` command via `utils::zip()` or the optional `zip` package. Pandoc is unnecessary for standalone Word export.
