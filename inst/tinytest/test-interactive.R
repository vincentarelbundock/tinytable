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

# Large paginated tables ship formatted text and a complete static fallback.
large <- data.frame(id = 1:250, p = rep(0.049, 250))
paged <- tt(large) |>
  format_tt(j = "p", digits = 2, num_fmt = "decimal", num_zero = TRUE) |>
  interactive_tt(pagination = 10)
html <- save_tt(paged, "html")
expect_true(grepl("<noscript>", html, fixed = TRUE))
expect_true(grepl('<tr><td>1<td>0.05<tr>', html, fixed = TRUE))
expect_false(grepl('"display":', html, fixed = TRUE))
expect_true(grepl('"labelRanks":[1]', html, fixed = TRUE))
expect_false(grepl("0.049", html, fixed = TRUE))
expect_false(grepl("<noscript>", save_tt(interactive_tt(tt(large)), "html"), fixed = TRUE))

# Quarto passes the fallback through Pandoc's HTML reader.
old <- options(knitr.in.progress = TRUE)
knitted <- save_tt(paged, "html")
options(old)
expect_true(grepl("<tr><td>1</td><td>0.05</td></tr>", knitted, fixed = TRUE))

# Distinct values with the same displayed label must retain separate ranks.
ties <- tt(data.frame(p = rep(c(0.051, 0.049), 100))) |>
  format_tt(j = 1, digits = 2, num_fmt = "decimal", num_zero = TRUE) |>
  interactive_tt(pagination = 10) |>
  save_tt("html")
expect_false(grepl('"labelRanks":', ties, fixed = TRUE))
expect_true(grepl('"ranks":[2,1,2,1,', ties, fixed = TRUE))
expect_false(grepl("0[.]049|0[.]051", ties))

# Let the browser parse rich content in the original table.
large$id <- paste0("<em>", large$id, "</em>")
html <- save_tt(interactive_tt(tt(large), pagination = 10), "html")
expect_false(grepl("<noscript>", html, fixed = TRUE))
expect_true(grepl("<em>250</em>", html, fixed = TRUE))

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
expect_equal(interactive_tt(base, height = 12.5)@html_interactive$height, "12.5em")
expect_equal(interactive_tt(base, height = "60vh")@html_interactive$height, "60vh")
for (h in list(-1, Inf, NA_real_, numeric(), c(1, 2))) {
  expect_error(interactive_tt(base, height = h))
}
expect_error(interactive_tt(base, select = "oops"))
expect_error(interactive_tt(base, export = "pdf"))
expect_error(save_tt(theme_html(tab, engine = "tabulator"), "html"), "standard")
expect_error(save_tt(style_tt(tab, i = 1, j = 1, rowspan = 2), "html"), "manual")
expect_error(save_tt(style_tt(tab, i = 1, j = 1, colspan = 2), "html"), "manual")
expect_error(save_tt(interactive_tt(base, filter = list(id = "range")), "html"), "interpret")

# Serialized tables created before interactive_tt() lack its slot.
legacy <- base
attr(legacy, "html_interactive") <- NULL
legacy <- unserialize(serialize(legacy, NULL))
expect_equal(strip_random(save_tt(legacy, "html")), strip_random(save_tt(base, "html")))
expect_true(grepl("tt-interactive", save_tt(interactive_tt(subset(legacy, select = "p")), "html")))

inserted <- group_tt(tt(head(iris)), i = 2, j = matrix(names(iris), nrow = 1)) |>
  interactive_tt()
expect_error(save_tt(style_tt(inserted, i = 2, j = 1, rowspan = 2), "html"), "manual")
expect_error(save_tt(style_tt(inserted, i = 2, j = 1, colspan = 2), "html"), "manual")

datetime_html <- function(value) {
  tt(data.frame(time = value)) |>
    interactive_tt(filter = list(time = "datetime")) |>
    save_tt("html")
}
expect_error(datetime_html("2026-01-01 9:30"), "interpret")
expect_true(grepl("09:30", datetime_html("2026-01-01 09:30")))
expect_error(interactive_tt(base, lazy = NA))

if (requireNamespace("xfun", quietly = TRUE) && capabilities("png")) {
  # A header plot or a custom plot with non-numeric data leaves body ranks intact.
  draw <- function(d, ...) function() graphics::plot.new()
  for (rows in list(0, 1:3)) {
    plotted <- tt(dat) |>
      plot_tt(i = rows, j = 2, data = as.list(letters[seq_along(rows)]), fun = draw) |>
      theme_html(portable = TRUE) |>
      interactive_tt()
    expect_true(grepl('"ranks":[2,1,3]', save_tt(plotted, "html"), fixed = TRUE))
  }
}

# A grouping dot in a displayed integer must not become a decimal point.
pop <- tt(data.frame(pop = c(999, 1234, 56789, 250))) |>
  format_tt(j = "pop", fn = function(x) c("999", "1.234", "56.789", "250"))
expect_true(grepl('"filter":"text"', save_tt(interactive_tt(pop, filter = TRUE), "html"), fixed = TRUE))
expect_error(save_tt(interactive_tt(pop, filter = list(pop = "range")), "html"), "Ambiguous")
expect_true(grepl('"filter":"range"', save_tt(interactive_tt(pop, filter = list(pop = "range"), raw = TRUE), "html"), fixed = TRUE))
# A custom change of units is valid at any display precision.
for (precision in 2:4) {
  scaled <- tt(data.frame(rate = c(.01234, .05678))) |>
    format_tt(j = 1, fn = function(x) sprintf("%.*f", precision, x * 100)) |>
    interactive_tt(filter = list(rate = "range"))
  expect_true(grepl('"filter":"range"', save_tt(scaled, "html"), fixed = TRUE))
}
rounded <- tt(data.frame(pop = c(1234.2, 5678.9))) |>
  format_tt(digits = 0, num_fmt = "decimal", num_mark_big = ".", num_mark_dec = ",")
expect_error(save_tt(interactive_tt(rounded, filter = list(pop = "range")), "html"), "Ambiguous")
lists <- data.frame(id = 1:2, values = I(list(3:4, 1:2)))
expect_true(grepl("tt-interactive", save_tt(interactive_tt(tt(lists)), "html")))

# Compare the actual PNGs when a local headless browser is configured.
if (nzchar(Sys.getenv("CHROMOTE_CHROME")) && requireNamespace("webshot2", quietly = TRUE)) {
  static <- theme_html(tt(head(iris, 15)), portable = TRUE)
  files <- c(tempfile(fileext = ".png"), tempfile(fileext = ".png"))
  save_tt(static, files[1])
  save_tt(interactive_tt(static, pagination = 3), files[2])
  expect_true(file.size(files[1]) > 0 && identical(readBin(files[1], "raw", file.size(files[1])),
                                                readBin(files[2], "raw", file.size(files[2]))))
  unlink(files)
}
