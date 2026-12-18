source("helpers.R")

# #737. A group label needs no span when it is the only cell.
one <- tt(data.frame(x = 1:3))
for (fmt in c("html", "markdown", "latex", "typst", "docx")) {
  tab <- group_tt(one, i = list(Label = 1))
  expect_true(grepl("Label", save_tt(tab, fmt), fixed = TRUE))
}
expect_error(build_tt(style_tt(one, colspan = 1), "html"), "colspan")

# #735. No loss of intentional spaces or markup to grid layout.
expect_identical(
  format_vector(c(" a ", "**b**"), output = "markdown"),
  c(" a ", "**b**")
)
expect_identical(
  format_vector(c("a", NA), output = "markdown", replace = "-"),
  c("a", "-")
)

# A one-column mask is still a matrix.
mask <- matrix(c(TRUE, FALSE, TRUE), 3, 1)
expect_error(
  build_tt(style_tt(tt(head(iris, 3)), i = mask, bold = TRUE), "html"),
  "dimensions"
)
expect_error(
  build_tt(style_tt(one, i = mask, j = 1, bold = TRUE), "html"),
  "must be NULL"
)
masked <- build_tt(style_tt(one, i = mask, bold = TRUE), "html")
expect_equal(masked@style$i[which(masked@style$bold)], c(1, 3))
masked <- build_tt(style_tt(one, i = !mask & mask, bold = TRUE), "html")
expect_equal(length(which(masked@style$bold)), 0L)

# #729. Expand repeated names in selection order before recycling.
dup <- tt(data.frame(est = 1, est = 2, lab = "L", check.names = FALSE))
styled <- style_tt(
  dup,
  j = c("lab", "est", "lab"),
  color = c("red", "blue", "green", "pink")
)
settings <- build_tt(styled, "html")@style
expect_equal(settings$j[!is.na(settings$color)], c(3, 1, 2, 3))

# #727. Bare selectors identify source columns. Strings select display labels.
tab <- tt(head(mtcars[, 1:2], 2))
colnames(tab) <- c("MPG", "CYL")
settings <- build_tt(style_tt(tab, j = c(cyl, mpg), bold = TRUE), "html")@style
expect_equal(settings$j[which(settings$bold)], c(2, 1))
expect_equal(
  build_tt(format_tt(tab, j = mpg, sprintf = "[%s]"), "html")@data_body[[1]],
  c("[21]", "[21]")
)
expect_equal(
  build_tt(style_tt(tab, j = "^CY", bold = TRUE), "html")@style$j[1],
  2
)
plotted <- plot_tt(tab, i = 1, j = cyl, images = "fake.png")
expect_true(grepl(
  "fake.png",
  build_tt(plotted, "html")@data_body[[2]][1],
  fixed = TRUE
))
selected_column <- 2
expect_equal(
  build_tt(style_tt(tab, j = selected_column, bold = TRUE), "html")@style$j[1],
  2
)

# #725. Numeric conversions use original values. String conversions compose.
nums <- tt(data.frame(x = c(.5, .25)))
scaled <- format_tt(nums, j = 1, sprintf = "%.3f%%") |>
  format_tt(j = 1, sprintf = "[%s]")
expect_identical(
  build_tt(scaled, "html")@data_body$x,
  c("[0.500%]", "[0.250%]")
)
expect_identical(
  build_tt(format_tt(nums, sprintf = "%.3f"), "html")@data_body$x,
  c("0.500", "0.250")
)
expect_equal(
  build_tt(format_tt(nums, i = "colnames", sprintf = "(%s)"), "html")@names,
  "(x)"
)

# #736. The last group is row zero when there are no column names.
for (hide_first in c(TRUE, FALSE)) {
  tab <- tt(data.frame(a = "A1", b = "B1", c = "C1"), colnames = !hide_first)
  tab <- group_tt(tab, j = list(G = 2:3))
  if (!hide_first) {
    colnames(tab) <- NULL
  }
  md <- save_tt(tab, "markdown")
  expect_true(regexpr("====", md)[1] < regexpr("A1", md)[1])
  tex <- save_tt(tab, "latex")
  expect_true(grepl("cell{1}{2}={c=2}", tex, fixed = TRUE))
  expect_true(grepl("hline{2}", tex, fixed = TRUE))
  tab <- group_tt(tab, j = list(Top = 1:3))
  expect_true(grepl("Top", save_tt(tab, "docx"), fixed = TRUE))
  expect_true(grepl(
    'data-row="0" data-col="2"',
    save_tt(tab, "html"),
    fixed = TRUE
  ))
}

# Covered cells transfer their classes to the visible anchor in static HTML.
merged <- tt(data.frame(a = 1:3, b = 4:6)) |>
  style_tt(i = 1, j = 1, rowspan = 2, colspan = 2, color = "red") |>
  style_tt(i = 2, j = 2, bold = TRUE, line = "b")
page <- save_tt(merged, "html")
expect_true(grepl(
  'class="tt-s[0-9]+ tinytable_css_[0-9]+" rowspan="2" colspan="2"',
  page
))
expect_false(grepl('data-row="2" data-col="2"', page, fixed = TRUE))
expect_false(grepl("cellsToStyle|spanCell|styleCell", page))
expect_true(grepl(
  'data-row="1" data-col="1">',
  save_tt(tt(head(iris)), "html"),
  fixed = TRUE
))

# Explicit FALSE must clear a style, and numeric patterns can be selective.
z <- style_tt(nums, j = 1, bold = TRUE) |> style_tt(i = 1, j = 1, bold = FALSE)
expect_false(build_tt(z, "html")@style_other$bold[2])
z <- build_tt(format_tt(nums, i = 2, j = 1, sprintf = "%.4f"), "html")
expect_identical(z@data_body$x, c(nums@data_body$x[1], "0.2500"))
expect_identical(
  format_vector(c("x", NA_character_), replace = FALSE, output = "markdown"),
  c("x", NA_character_)
)

# #719. Formatting uses sorted unique rows, while callbacks receive typed
# values in selection order, including repeated rows and columns.
seen <- new.env()
tab <- tt(data.frame(a = c(2L, 2L, 3L), b = 4:6)) |>
  group_tt(i = list(Section = 1)) |>
  format_tt(i = c(4, 2, 4), j = 1, fn = function(x) {
    seen$formatted <- x
    paste0("x", x)
  }) |>
  style_tt(i = c(4, 2, 4), j = c(2, 1, 2), bold = function(x) {
    seen$styled <- c(seen$styled, list(x))
    x > 2
  }) |>
  style_tt(j = 1, rowspan = "auto", italic = function(x) x == 2)
built <- build_tt(tab, "html")
expect_identical(seen$formatted, c(2L, 3L))
expect_identical(seen$styled, list(rep(c(6L, 4L, 6L), 2), c(3L, 2L, 3L)))
expect_equal(unname(built@style$i[which(built@style$rowspan == 2)]), 2)
expect_equal(unname(built@style$i[which(built@style$italic)]), 2:3)

# Omitted rows expand once for plots. Character vectors select in table order.
tab <- tt(data.frame(a = 1:2, b = 3:4))
images <- c("a1.png", "a2.png", "b1.png", "b2.png")
plotted <- plot_tt(tab, j = c("b", "a"), images = images)
body <- build_tt(plotted, "html")@data_body
expect_true(all(mapply(grepl, images, unlist(body), fixed = TRUE)))
expect_error(plot_tt(tab, j = "b", images = images[1]), "images")

# Formatting an absent group is a no-op, whereas styling requires a group.
unchanged <- format_tt(tab, i = "groupi", fn = function(x) paste0("x", x))
expect_identical(build_tt(unchanged, "html")@data_body, build_tt(tab, "html")@data_body)
expect_error(build_tt(style_tt(tab, i = "groupi", bold = TRUE), "html"), "No grouping")
