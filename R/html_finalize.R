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
    out <- x@table_string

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
    }

    out <- sub(
      "$tinytable_CSS_INCLUDE",
      css_include,
      out,
      fixed = TRUE
    )

    js_include <- html_asset_script(x@html_portable)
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

    if (length(x@html_interactive)) out <- interactive_html(x, out)
    if (isTRUE(getOption("knitr.in.progress"))) {
      out <- html_fragment(out)
    } else {
      bootstrap <- ""
      if (identical(x@html_engine, "bootstrap")) {
        bootstrap <- paste(
          html_dependency_notice(x@html_portable),
          html_dependency("bootstrap.min.css", x@html_portable),
          html_dependency("bootstrap.bundle.min.js", x@html_portable),
          sep = "\n"
        )
      }
      out <- sub("$tinytable_BOOTSTRAP_CDN", bootstrap, out, fixed = TRUE)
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
  # Slice at the template markers without splitting every table row twice.
  first <- regexpr("<!-- preamble end -->\n", out, fixed = TRUE)
  last <- regexpr("\n *<!-- postamble start -->", out, perl = TRUE)
  tail <- regexpr("<!-- postamble end -->\n", out, fixed = TRUE)
  if (first < 1L || last <= first || tail <= last) {
    stop("Invalid HTML document wrapper.", call. = FALSE)
  }
  paste0(
    substr(out, first + attr(first, "match.length"), last),
    substr(out, tail + attr(tail, "match.length"), nchar(out))
  )
}
