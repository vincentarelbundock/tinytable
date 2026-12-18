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

# Supply the third-party library locally to keep this test offline.
js <- tempfile(fileext = ".js")
writeLines("// Tabulator fixture", js)
old <- options(tinytable_tabulator_js_path = js)
inline <- save_tt(theme_html(tab, portable = TRUE), "html")
options(old)
unlink(js)
expect_false(grepl("vincentarelbundock/tinytable@", inline, fixed = TRUE))
expect_true(grepl(installed("tabulator_tinytable.min.css"), inline, fixed = TRUE))
expect_true(grepl(installed("tinytable.js"), inline, fixed = TRUE))
