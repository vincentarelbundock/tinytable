source("helpers.R")

sha <- get("asset_sha", asNamespace("tinytable"))
expect_true(grepl("^[0-9a-f]{40}$", sha))
cdn <- paste0("https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@", sha, "/inst/assets/")
installed <- function(file) {
  path <- system.file("assets", file, package = "tinytable", mustWork = TRUE)
  paste(readLines(path, warn = FALSE), collapse = "\n")
}

x <- tt(head(iris, 2))
for (rule in list(NULL, "tinytable", "dark")) {
  css <- if (identical(rule, "dark")) "tinytable_dark.css" else "tinytable.css"
  tab <- theme_html(x, css_rule = rule)
  linked <- save_tt(tab, "html")
  expect_true(grepl(paste0(cdn, css), linked, fixed = TRUE))
  expect_true(grepl(paste0(cdn, "tinytable.js"), linked, fixed = TRUE))
  # A later theme call can enable portable output after selecting the CSS.
  inline <- save_tt(theme_html(tab, portable = TRUE), "html")
  expect_false(grepl("cdn.jsdelivr.net", inline, fixed = TRUE))
  expect_true(grepl(installed(css), inline, fixed = TRUE))
  expect_true(grepl(installed("tinytable.js"), inline, fixed = TRUE))
}

custom <- tempfile(fileext = ".css")
writeLines(".example { color: purple; }", custom)
for (portable in c(FALSE, TRUE)) {
  for (rule in c(custom, ".example { color: purple; }", "https://example.org/custom.css")) {
    out <- save_tt(theme_html(x, css_rule = rule, portable = portable), "html")
    expected <- if (rule == custom) readLines(custom) else rule
    expect_true(grepl(expected, out, fixed = TRUE))
    expect_false(grepl(paste0(cdn, "tinytable.css"), out, fixed = TRUE))
  }
}
unlink(custom)

tab <- theme_html(x, engine = "tabulator", tabulator_stylesheet = "tinytable")
linked <- save_tt(tab, "html")
expect_true(grepl(paste0(cdn, "tabulator_tinytable.min.css"), linked, fixed = TRUE))
expect_true(grepl(paste0(cdn, "tinytable.js"), linked, fixed = TRUE))

expect_true(grepl("tabulator-tables@6.3.1/dist/js/", linked, fixed = TRUE))
expect_true(grepl("luxon@3.7.2/", linked, fixed = TRUE))
expect_false(grepl("fontawesome", linked, fixed = TRUE))
bootstrap <- theme_html(x, engine = "bootstrap")
linked <- save_tt(bootstrap, "html")
expect_equal(lengths(regmatches(linked, gregexpr("bootstrap@5.3.8/", linked, fixed = TRUE))), 2L)
expect_false(grepl("bootstrap@5.3.2", linked, fixed = TRUE))

# Seed the session cache so package tests never fetch third-party resources.
ns <- asNamespace("tinytable")
cache <- get("html_dependency_cache", ns)
urls <- vapply(names(get("html_dependency_md5", ns)), get("html_dependency_url", ns), character(1))
previous <- as.list(cache)
for (file in names(urls)) cache[[urls[[file]]]] <- paste("/* fixture", file, "*/")
inline <- save_tt(theme_html(bootstrap, portable = TRUE), "html")
expect_false(grepl("cdn.jsdelivr.net", inline, fixed = TRUE))
expect_true(grepl("fixture bootstrap.min.css", inline, fixed = TRUE))
expect_true(grepl("fixture bootstrap.bundle.min.js", inline, fixed = TRUE))
old <- options(knitr.in.progress = TRUE)
fragment <- save_tt(theme_html(bootstrap, portable = TRUE), "html")
options(old)
expect_false(grepl("fixture bootstrap", fragment, fixed = TRUE))

# A local override takes precedence over cached JavaScript.
js <- tempfile(fileext = ".js")
writeLines("// Tabulator fixture", js)
old <- options(tinytable_tabulator_js_path = js)
inline <- save_tt(theme_html(tab, portable = TRUE), "html")
options(old)
unlink(js)
expect_false(grepl("vincentarelbundock/tinytable@", inline, fixed = TRUE))
expect_true(grepl(installed("tabulator_tinytable.min.css"), inline, fixed = TRUE))
expect_true(grepl(installed("tinytable.js"), inline, fixed = TRUE))
expect_true(grepl("// Tabulator fixture", inline, fixed = TRUE))
expect_true(grepl("fixture luxon.min.js", inline, fixed = TRUE))
expect_true(grepl("fixture tabulator.min.css", inline, fixed = TRUE))
expect_false(grepl("cdn.jsdelivr.net", inline, fixed = TRUE))
for (theme in c("tabulator", "simple", "bootstrap3", "midnight")) {
  inline <- save_tt(theme_html(tab, portable = TRUE, tabulator_stylesheet = theme), "html")
  expect_false(grepl("cdn.jsdelivr.net", inline, fixed = TRUE))
  expect_true(grepl("fixture tabulator.min.js", inline, fixed = TRUE))
  if (theme != "tabulator") {
    expect_true(grepl(paste0("fixture tabulator_", theme, ".min.css"), inline, fixed = TRUE))
  }
}
custom <- "https://example.org/custom.css"
inline <- save_tt(theme_html(tab, portable = TRUE, tabulator_stylesheet = custom), "html")
expect_true(grepl(custom, inline, fixed = TRUE))
old <- options(tinytable_tabulator_js_url = "")
expect_warning(save_tt(theme_html(tab, portable = TRUE), "html"), "Could not embed tabulator")
options(old)
for (url in urls) cache[[url]] <- previous[[url]]

old <- options(tinytable_html_mathjax = TRUE)
expect_warning(save_tt(theme_html(x, portable = TRUE), "html"), "MathJax requires network")
expect_true(grepl("mathjax@4.1.3/", save_tt(x, "html"), fixed = TRUE))
options(old)

# A variant name alone must not suppress the base class.
for (cl in c("tinytable-striped", "tinytable-sm tinytable-hover", "tinytable tinytable-bordered")) {
  html <- save_tt(theme_html(x, class = cl), "html")
  expected <- if (startsWith(cl, "tinytable ")) cl else paste("tinytable", cl)
  expect_true(grepl(paste0('class="', expected, '"'), html, fixed = TRUE))
}

for (engine in c("tinytable", "bootstrap")) {
  tab <- theme_html(x, engine = engine) |>
    theme_striped() |>
    style_tt(i = 1, j = 1, line = "b", line_color = "black", background = "#ededed") |>
    style_tt(i = 1, j = 2, line = "l")
  html <- save_tt(tab, "html")
  expect_true(grepl("--line-color-left: var(--tt-line-color)", html, fixed = TRUE))
  expect_true(grepl("--line-color-bottom: black", html, fixed = TRUE))
  expect_true(grepl("background-color: #ededed", html, fixed = TRUE))
  expect_true(grepl("background-color: var(--tt-striped-bg", html, fixed = TRUE))
}
