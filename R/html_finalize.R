# Process css_rule: detect file paths, URLs, or inline CSS
process_css_rule <- function(css_rule) {
  if (is.null(css_rule)) {
    return(list(type = "none", content = NULL))
  }

  # Check if it's a URL (starts with http/https and ends with .css)
  if (grepl("^https?://.*\\.css$", css_rule, ignore.case = TRUE)) {
    return(list(type = "url", content = css_rule))
  }

  # Check if it's a local file path
  if (file.exists(css_rule)) {
    css_content <- readLines(css_rule, warn = FALSE)
    css_content <- paste(css_content, collapse = "\n")
    return(list(type = "file", content = css_content))
  }

  # Otherwise, treat as inline CSS content
  return(list(type = "inline", content = css_rule))
}

setMethod(
  f = "finalize",
  signature = "tinytable_html",
  definition = function(x, ...) {
    # class
    cl <- x@html_class
    if (!grepl("\\btinytable\\b", cl)) {
      cl <- paste("tinytable", cl)
    }

    out <- sub(
      "$tinytable_HTML_CLASS",
      cl,
      x@table_string,
      fixed = TRUE
    )

    # Handle CSS inclusion - portable vs external
    if (isTRUE(x@html_portable)) {
      # If custom css_rule is provided, use it exclusively (even in portable mode)
      if (!is.null(x@html_css_rule)) {
        css_processed <- process_css_rule(x@html_css_rule)
        if (css_processed$type == "url") {
          # For URLs, use link tag
          css_content <- NULL
          css_include <- sprintf('<link rel="stylesheet" href="%s">', css_processed$content)
        } else {
          # For files or inline CSS, use the content
          css_content <- css_processed$content
        }
      } else {
        # For portable HTML, inline the CSS content from the file
        css_file_path <- system.file("tinytable.css", package = "tinytable")
        if (file.exists(css_file_path)) {
          css_content <- readLines(css_file_path, warn = FALSE)
          css_content <- paste(css_content, collapse = "\n")
        } else {
          # Fallback to external if file not found
          css_include <- sprintf(
            '<link rel="stylesheet" href="%s">',
            "https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@main/inst/tinytable.css"
          )
          css_content <- NULL
        }
      }

      if (!is.null(css_content)) {
        css_include <- paste0("<style>\n", css_content, "\n</style>")

        # Also include Bootstrap CSS via external link if using bootstrap engine
        if (identical(x@html_engine, "bootstrap")) {
          bootstrap_css_link <- '<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/bootstrap@5.3.8/dist/css/bootstrap.min.css">'
          css_include <- paste(bootstrap_css_link, css_include, sep = "\n")
        }
      }
    } else if (is.null(x@html_css_rule)) {
      # Use external CSS file
      css_include <- sprintf(
        '<link rel="stylesheet" href="%s">',
        "https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@main/inst/tinytable.css"
      )
    } else {
      # Process css_rule (could be file path, URL, or inline CSS)
      css_processed <- process_css_rule(x@html_css_rule)
      if (css_processed$type == "url") {
        # For URLs, use link tag
        css_include <- sprintf('<link rel="stylesheet" href="%s">', css_processed$content)
      } else {
        # For files or inline CSS, use style tag with content
        css_include <- paste0("<style>\n", css_processed$content, "\n</style>")
      }
    }

    out <- sub(
      "$tinytable_CSS_INCLUDE",
      css_include,
      out,
      fixed = TRUE
    )

    # Handle JavaScript inclusion - portable vs external
    if (isTRUE(x@html_portable)) {
      # For portable HTML, inline the JS content from the file
      js_file_path <- system.file("tinytable.js", package = "tinytable")
      if (file.exists(js_file_path)) {
        js_content <- readLines(js_file_path, warn = FALSE)
        js_content <- paste(js_content, collapse = "\n")
        js_include <- paste0("<script>\n", js_content, "\n</script>")
      } else {
        # Fallback to external if file not found
        js_include <- '<script src="https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@main/inst/tinytable.js"></script>'
      }

      # Note: For portable mode, we still use external Bootstrap as it's large
      # Users can override with custom css_rule if they need full portability
      if (identical(x@html_engine, "bootstrap")) {
        bootstrap_include <- '   <script src="https://cdn.jsdelivr.net/npm/bootstrap@5.3.8/dist/js/bootstrap.bundle.min.js"></script>'
        js_include <- paste(js_include, bootstrap_include, sep = "\n")
      }
    } else {
      # Use external files
      js_include <- '<script src="https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@main/inst/tinytable.js"></script>'
      bootstrap_include <- '   <script src="https://cdn.jsdelivr.net/npm/bootstrap@5.3.8/dist/js/bootstrap.bundle.min.js"></script>'

      if (identical(x@html_engine, "bootstrap")) {
        js_include <- paste(js_include, bootstrap_include, sep = "\n")
      }
    }

    out <- sub(
      "$tinytable_JS_INCLUDE",
      js_include,
      out,
      fixed = TRUE
    )

    # Handle custom script inclusion
    if (!is.null(x@html_script)) {
      out <- sub(
        "$tinytable_SCRIPT",
        x@html_script,
        out,
        fixed = TRUE
      )
    } else {
      # Remove placeholder if no script is provided
      marker <- "    $tinytable_SCRIPT\n"
      if (grepl(marker, out, fixed = TRUE)) {
        out <- sub(marker, "", out, fixed = TRUE)
      } else {
        out <- lines_drop(
          out,
          "$tinytable_SCRIPT",
          fixed = TRUE,
          unique = FALSE
        )
      }
    }

    if (isTRUE(getOption("knitr.in.progress"))) {
      out <- html_fragment(out)
    }

    x@table_string <- out

    return(x)
  })

# knitr and pkgdown supply their own document and Bootstrap dependencies.
html_fragment <- function(out) {
  # knitr may already have stripped the document wrapper.
  if (!grepl("<!-- preamble start -->", out, fixed = TRUE)) {
    return(out)
  }
  out <- lines_drop(out, "jsdelivr.*bootstrap", unique = FALSE)
  out <- lines_drop_between(
    out,
    regex_start = "<!-- preamble start -->",
    regex_end = "<!-- preamble end -->",
    fixed = TRUE
  )
  lines_drop_between(
    out,
    regex_start = "<!-- postamble start -->",
    regex_end = "<!-- postamble end -->",
    fixed = TRUE
  )
}
