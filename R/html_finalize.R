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

    # Resolve shortcuts here so a later theme_html() can change portable.
    rule <- x@html_css_rule
    if (is.null(rule) || rule %in% c("tinytable", "dark")) {
      file <- if (identical(rule, "dark")) "tinytable_dark.css" else "tinytable.css"
      rule <- if (isTRUE(x@html_portable)) asset_path(file) else asset_url(file)
    }
    css <- process_css_rule(rule)
    if (css$type == "url") {
      css_include <- sprintf('<link rel="stylesheet" href="%s">', css$content)
    } else {
      css_include <- paste0("<style>\n", css$content, "\n</style>")
      if (isTRUE(x@html_portable) && identical(x@html_engine, "bootstrap")) {
        bootstrap_css_link <- '<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/bootstrap@5.3.8/dist/css/bootstrap.min.css">'
        css_include <- paste(bootstrap_css_link, css_include, sep = "\n")
      }
    }

    out <- sub(
      "$tinytable_CSS_INCLUDE",
      css_include,
      out,
      fixed = TRUE
    )

    js_include <- html_asset_script(x@html_portable)
    if (identical(x@html_engine, "bootstrap")) {
      bootstrap_include <- '   <script src="https://cdn.jsdelivr.net/npm/bootstrap@5.3.8/dist/js/bootstrap.bundle.min.js"></script>'
      js_include <- paste(js_include, bootstrap_include, sep = "\n")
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
