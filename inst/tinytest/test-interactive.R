source("helpers.R")

# #713. Searching displayed text and sorting by rank must not publish the
# unrounded values. No metadata or script for ordinary static HTML.
dat <- data.frame(id = c("A", "B", "C"), p = c(0.051, 0.049, 0.20))
base <- tt(dat) |>
  format_tt(j = "p", digits = 2, num_fmt = "decimal", num_zero = TRUE)
tab <- interactive_tt(base, filter = TRUE)
html <- save_tt(tab, "html")
expect_false(grepl("0[.]049|0[.]051", html))
expect_true(grepl('"ranks":[2,1,3]', html, fixed = TRUE))
expect_false(grepl('"raw":', html, fixed = TRUE))
expect_false(grepl("tt-interactive", save_tt(base, "html"), fixed = TRUE))
expect_false(grepl("tabulator-tables|luxon@", html))
for (fmt in c("markdown", "latex", "typst", "docx")) {
  expect_equal(strip_random(save_tt(base, fmt)), strip_random(save_tt(tab, fmt)))
}

# Opt-ins remain attached to the original columns, including after subsetting.
raw <- interactive_tt(base, sort = FALSE, raw = 2, pagination = 2, export = "csv")
html <- save_tt(raw, "html")
expect_true(grepl('"raw":["0.051","0.049","0.2"]', html, fixed = TRUE))
expect_false(grepl('"raw":["A"', html, fixed = TRUE))
expect_false(grepl('"ranks":', html, fixed = TRUE))
expect_true(grepl('"sizes":[2]', html, fixed = TRUE))
one <- interactive_tt(tt(dat), raw = 1) |> subset(select = "p")
expect_false(grepl('"raw":', save_tt(one, "html"), fixed = TRUE))

# Duplicate headers, non-alphabetical levels, ties and missing keys.
d <- data.frame(x = factor(c("a", "z", "a"), levels = c("z", "a")),
                x = c(2, NA, 1), check.names = FALSE)
html <- tt(d) |> interactive_tt(pagination = TRUE) |> save_tt("html")
expect_true(grepl('"ranks":[2,1,2]', html, fixed = TRUE))
expect_true(grepl('"ranks":[2,null,1]', html, fixed = TRUE))
expect_true(grepl('"sizes":[3]', html, fixed = TRUE))
if (requireNamespace("bit64", quietly = TRUE)) {
  v <- bit64::as.integer64(c("-1", "-2", NA, "9007199254740993", "9007199254740992"))
  html <- tt(data.frame(x = v)) |> interactive_tt() |> save_tt("html")
  expect_true(grepl('"ranks":[2,1,null,4,3]', html, fixed = TRUE))
}

# Author-supplied strings cannot terminate the inline script.
special <- tt(data.frame(x = "</script>")) |>
  format_tt(j = 1, fn = function(x) "redacted") |>
  interactive_tt(raw = TRUE, persist = "</script>")
html <- save_tt(special, "html")
expect_true(grepl('"raw":["\\u003c/script>"]', html, fixed = TRUE))
expect_true(grepl('"persist":"\\u003c/script>"', html, fixed = TRUE))
expect_error(interactive_tt(base, pagination = 0))
expect_error(interactive_tt(base, filter = list(id = "oops")))
expect_error(interactive_tt(base, sort = 4))
expect_error(interactive_tt(base, height = "blue"))
expect_error(interactive_tt(base, select = "oops"))
expect_error(interactive_tt(base, export = "pdf"))
expect_error(save_tt(theme_html(tab, engine = "tabulator"), "html"), "standard")
expect_error(save_tt(style_tt(tab, i = 1, j = 1, rowspan = 2), "html"), "manual")
expect_error(save_tt(style_tt(tab, i = 1, j = 1, colspan = 2), "html"), "manual")
expect_error(save_tt(interactive_tt(base, filter = list(id = "range")), "html"), "interpret")
