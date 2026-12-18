# Detect changes or incomplete downloads before embedding third-party files.
html_dependency_md5 <- c(
  bootstrap.bundle.min.js = "5cc1b73e70520fa84b1846afe0ec8fb6",
  bootstrap.min.css = "1b1cb0e2be9a21f091a87691f20c6300",
  luxon.min.js = "adb6bd271250a9faaf4fb1d1fb932a1c",
  tabulator.min.css = "a7dfad260a232a6259980186fd32a143",
  tabulator.min.js = "bca01795e09397a9bd19ca54622cec21",
  tabulator_bootstrap3.min.css = "cbfa022e0d90aceaa2324cfc58c6cdbd",
  tabulator_bootstrap4.min.css = "d487a5059e689bb370e2629bc80c568b",
  tabulator_bootstrap5.min.css = "8abb63234b4c1ed129170b972d6cf757",
  tabulator_bulma.min.css = "348092d7789090a6195ada2971f92ca1",
  tabulator_materialize.min.css = "12ace6eae85c2025506cc1e973009a38",
  tabulator_midnight.min.css = "c37c6b99ef8a4fb42e319d5b5c85754c",
  tabulator_modern.min.css = "e20201b3396066a244c3fa325b5c7e1f",
  tabulator_semanticui.min.css = "e514049eb56454f54783ba3248672ec7",
  tabulator_simple.min.css = "39360e8c11b9018cd530bc046ad748a6",
  tabulator_site.min.css = "88bbfffbbc5b62f4f5c0e21a1bea2723",
  tabulator_site_dark.min.css = "535627d17b614efc8008dac032ee7b89"
)

html_dependency_cache <- new.env(parent = emptyenv())

html_dependency_url <- function(file) {
  path <- if (file == "luxon.min.js") {
    "luxon@3.7.2/build/global"
  } else {
    package <- if (startsWith(file, "bootstrap")) "bootstrap@5.3.8" else "tabulator-tables@6.3.1"
    paste(package, "dist", tools::file_ext(file), sep = "/")
  }
  paste("https://cdn.jsdelivr.net/npm", path, file, sep = "/")
}

html_dependency_text <- function(file, url) {
  read_text <- function(path) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Respect local and remote overrides without caching user-supplied code.
  if (file == "tabulator.min.js") {
    path <- get_option("tinytable_tabulator_js_path")
    if (!is.null(path) && file.exists(path)) return(read_text(path))
    custom <- get_option("tinytable_tabulator_js_url")
    if (!is.null(custom)) {
      if (!nzchar(custom)) return(NULL)
      return(read_text(custom))
    }
  }
  cached <- html_dependency_cache[[url]]
  if (!is.null(cached)) return(cached)

  path <- tempfile()
  on.exit(unlink(path))
  status <- utils::download.file(url, path, quiet = TRUE, mode = "wb")
  if (status != 0 || tools::md5sum(path) != html_dependency_md5[[file]]) {
    stop("Downloaded file did not match the expected checksum.")
  }
  text <- read_text(path)
  html_dependency_cache[[url]] <- text
  text
}

html_dependency <- function(file, portable) {
  url <- html_dependency_url(file)
  css <- endsWith(file, ".css")
  if (isTRUE(portable)) {
    content <- tryCatch(
      suppressWarnings(html_dependency_text(file, url)),
      error = function(e) NULL
    )
    if (!is.null(content)) {
      tag <- if (css) "style" else "script"
      return(sprintf("<%s>\n%s\n</%s>", tag, content, tag))
    }
    warning("Could not embed ", file, ". This table requires network access to ", url, call. = FALSE)
  }
  if (css) sprintf('<link rel="stylesheet" href="%s">', url) else sprintf('<script src="%s"></script>', url)
}

html_dependency_notice <- function(portable) {
  if (!isTRUE(portable)) return("")
  path <- system.file("templates/html-dependencies.txt", package = "tinytable", mustWork = TRUE)
  paste(c("<!--", readLines(path), "-->"), collapse = "\n")
}
