#' Save a Tiny Table to File
#'
#' This function saves an object of class tinytable to a specified file and format, with an option to overwrite existing files.
#'
#' @param x The tinytable object to be saved.
#' @param output String or file path.
#' + If `output` is "markdown", "latex", "html", or "typst", the table is returned in a string as an `R` object.
#' + If `output` is "docx", return a WordprocessingML fragment. Use a .docx file path to create a document with embedded images.
#' + If `output` is "dataframe", the formatted table is returned as a data frame.
#' + If `output` is a valid file path, the table is saved to file. The supported extensions are: .docx, .html, .png, .pdf, .tex, .typ, and .md (with aliases .txt, .Rmd and .qmd).
#' + If `theme_html(portable = TRUE)` or `theme_typst(portable = TRUE)` is used,
#' images are included as base64 encoded strings instead of links to local files.
#' @param overwrite A logical value indicating whether to overwrite an existing file.
#' @return A string with the table when `output` is a format, and the file path when `output` is a valid path.
#' @template dependencies
#' @template latex_preamble
#' @template global_options
#' @export
#' @examples
#' library(tinytable)
#' x <- mtcars[1:4, 1:5]
#'
#' fn <- file.path(tempdir(), "test.html")
#' tt(x) |> save_tt(fn, overwrite = TRUE)
#'
#' library(tinytable)
#' filename <- file.path(tempdir(), "table.tex")
#' tt(mtcars[1:4, 1:4]) |> save_tt(filename)
#'
save_tt <- function(
    x,
    output = get_option("tinytable_save_output", default = NULL),
    overwrite = get_option("tinytable_save_overwrite", default = FALSE)) {
  assert_class(x, "tinytable")
  assert_string(output)
  assert_flag(overwrite)


  if (identical(output, "docx")) {
    return(docx_fragment(build_tt(x, output = "docx")))
  } else if (output %in% c("markdown", "html", "latex", "typst")) {
    return(as.character(build_tt(x, output = output)@table_string))
  } else if (identical(output, "dataframe")) {
    out <- build_tt(x, output = "dataframe", data_only = TRUE)@data_body
    out <- as.data.frame(lapply(out, trimws))
    colnames(out) <- NULL
    return(out)
  }

  # normalize to an absolute path immediately: the PDF branch below changes
  # the working directory, which would otherwise re-resolve a relative path
  # (e.g. "sub/table.pdf" ending up in "sub/sub/table.pdf")
  output <- file.path(
    normalizePath(dirname(output), mustWork = TRUE),
    basename(output)
  )

  if (file.exists(output) && !overwrite) {
    stop("File already exists and overwrite is set to FALSE.", call. = FALSE)
  }

  x@output_dir <- dirname(output)

  file_ext <- tolower(tools::file_ext(output))

  output_format <- switch(file_ext,
    "png" = "html",
    "html" = "html",
    "pdf" = "latex",
    "tex" = "latex",
    "md" = "markdown",
    "rmd" = "markdown",
    "qmd" = "markdown",
    "txt" = "markdown",
    "docx" = "docx",
    "typ" = "typst",
    stop(
      "The supported file extensions are: .png, .html, .pdf, .tex, .typ, .qmd, .Rmd, .txt, .docx, and .md. Supported output formats are: markdown, latex, typst, docx, html, and dataframe.",
      call. = FALSE
    )
  )

  # PNG uses a browser to capture the complete static table.
  if (file_ext == "png") x@html_interactive <- list()

  # evaluate styles at the very end of the pipeline, just before writing
  x <- build_tt(x, output = output_format)

  if (file_ext %in% c("html", "tex", "md", "rmd", "qmd", "txt", "typ")) {
    write(x@table_string, file = output)
  } else if (file_ext == "png") {
    assert_dependency("webshot2")
    # this doesn't work in tempdir() for some reason.
    # probably webshot2's fault. we need to build in `output`
    tmp <- tempfile(tmpdir = dirname(output), fileext = ".html")
    on.exit(unlink(tmp), add = TRUE)
    write(x@table_string, file = tmp)
    webshot2::webshot(
      tmp,
      file = output,
      selector = "body > div > table",
      zoom = 4,
      quiet = TRUE
    )
  } else if (file_ext == "pdf") {
    assert_dependency("tinytex")
    tmp <- sprintf(latex_standalone, x@table_string)
    # tinytex is fiddly with file paths, so we need to hack
    # it by changing the working directory
    wd <- getwd()
    on.exit(setwd(wd))
    temp_wd <- dirname(output)
    setwd(temp_wd)
    f <- basename(tempfile(tmpdir = temp_wd, fileext = ".tex"))
    on.exit(unlink(f), add = TRUE, after = FALSE)
    flag <- get_option("tinytable_pdf_clean", default = TRUE)
    assert_flag(flag, name = "tinytable_pdf_clean")
    if (flag) {
      log_file <- paste0(tools::file_path_sans_ext(f), ".log")
      on.exit(unlink(log_file), add = TRUE, after = FALSE)
    }
    write(tmp, f)

    # render
    engine <- x@latex_engine
    assert_choice(
      engine,
      c("xelatex", "pdflatex", "lualatex"),
      name = "latex_engine"
    )
    tinytex::latexmk(f, pdf_file = output, engine = engine)
  } else if (file_ext == "docx") {
    docx_save(x, output)
  }

  return(invisible(path.expand(output)))
}

latex_standalone <- "
\\documentclass{standalone}
\\usepackage{tabularray}
\\usepackage{graphicx}
\\usepackage{rotating}
\\usepackage{float}
\\usepackage[normalem]{ulem}
\\usepackage[x11names, svgnames]{xcolor}
\\UseTblrLibrary{siunitx}
\\newcommand{\\tinytableTabularrayUnderline}[1]{\\underline{#1}}
\\newcommand{\\tinytableTabularrayStrikeout}[1]{\\sout{#1}}
\\NewTableCommand{\\tinytableDefineColor}[3]{\\definecolor{#1}{#2}{#3}}
\\begin{document}
\\minipage{\\textwidth}
%s
\\endminipage
\\end{document}
"
