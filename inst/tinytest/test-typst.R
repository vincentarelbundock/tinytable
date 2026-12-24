source("helpers.R")
using("tinysnapshot")
options(tinytable_print_output = "typst")

# Use Typst's native table kind so captions inherit the document language and
# share counters and selectors with other tables.
tab <- tt(head(iris), caption = "A caption") |> save_tt("typst")
expect_true(grepl("kind: table", tab, fixed = TRUE))
expect_false(grepl("supplement:", tab, fixed = TRUE))

# Issue #700: a figure centers cells unless the horizontal axis is specified.
tab <- tt(data.frame(a = 1, b = 2, c = 3)) |>
  style_tt(i = 0, j = 2:3, align = "cr") |>
  style_tt(i = 0, alignv = "b") |>
  save_tt("typst")
for (align in c("left", "center", "right")) {
  expect_true(grepl(paste0("align: ", align, " + bottom"), tab, fixed = TRUE))
}

# semi complicated
tab <- tt(mtcars[1:4, 1:5], caption = "Hello World") |>
  group_tt(j = list("Group 1" = 4:5, "Group 2" = 2:3)) |>
  style_tt(j = 1:5, align = "lcccr") |>
  style_tt(
    i = 2,
    j = 1:3,
    strikeout = TRUE,
    bold = TRUE,
    background = "black",
    color = "white"
  ) |>
  style_tt(j = 1, color = "red", italic = TRUE)
expect_snapshot_print(tab, label = "typst-complicated.typ")

# issue #139
tab <- tt(mtcars[1:10, 1:5]) |>
  group_tt(i = list("Feta" = 2, "Brie" = 6)) |>
  group_tt(j = list("First" = 2:3, "Second" = 4:5)) |>
  style_tt(1:5, align = "c", background = "blue", color = "white")
expect_snapshot_print(
  tab,
  label = "typst-issue-139_misaligned_rule_with_group_tt.typ"
)

# Theme striped
x <- mtcars[1:4, 1:5]
tab <- tt(x, theme = "striped")
expect_snapshot_print(tab, label = "typst-striped.typ")

# Theme grid
tab <- tt(x, theme = "grid")
expect_snapshot_print(tab, label = "typst-grid.typ")

# Formatting
dat <- data.frame(
  w = c(143002.2092, 201399.181, 100188.3883),
  x = c(1.43402, 201.399, 0.134588),
  y = as.Date(c(897, 232, 198), origin = "1970-01-01"),
  z = c(TRUE, TRUE, FALSE)
)
dat <- tt(dat, digits = 2)
expect_snapshot_print(dat, label = "typst-formatting.typ")

# More formatting
dat <- data.frame(
  a = c("Burger", "Halloumi", "Tofu", "Beans"),
  b = c(1.43202, 201.399, 0.146188, 0.0031),
  c = c(98938272783457, 7288839482, 29111727, 93945)
)
tab <- tt(dat) |>
  format_tt(j = "a", sprintf = "Food: %s") |>
  format_tt(j = 2, digits = 1) |>
  format_tt(j = "c", digits = 2, num_suffix = TRUE)
expect_snapshot_print(tab, label = "typst-more_formatting.typ")

# Significant cell
dat <- data.frame(x = c(0.000123456789, 12.4356789))
tab <- tt(dat) |> format_tt(digits = 2, num_fmt = "significant_cell")
expect_snapshot_print(tab, label = "typst-significant_cell.typ")

# Missing value replacement
tab <- tt(data.frame(a = c(NA, 1, 2), b = c(3, NA, 5)))
tab <- format_tt(tab, replace = "-")
expect_snapshot_print(tab, label = "typst-missing_value_replacement.typ")

# Italic markdown
dat <- data.frame(markdown = c("This is _italic_ text."))
tab <- tt(dat) |>
  format_tt(j = 1, markdown = TRUE) |>
  style_tt(j = 1, align = "c")
expect_snapshot_print(tab, label = "typst-italic_markdown.typ")

# Font size
dat <- tt(x) |> style_tt(j = "mpg|hp|qsec", fontsize = 1.5)
expect_snapshot_print(dat, label = "typst-font_size.typ")

# No headers
k <- x
colnames(k) <- NULL
k <- tt(k)
expect_snapshot_print(k, label = "typst-no_headers.typ")

# Portable images
if (requiet("xfun")) {
  img <- tempfile(fileext = ".png")
  grDevices::png(img, width = 20, height = 20)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::rect(0, 0, 1, 1, col = "black", border = NA)
  grDevices::dev.off()

  tab <- tt(data.frame(x = "")) |>
    plot_tt(j = 1, images = img) |>
    theme_typst(portable = TRUE) |>
    save_tt("typst")

  expect_true(grepl("#image(bytes(", tab, fixed = TRUE))
  expect_true(grepl("data:image/png;base64,iVBOR", tab, fixed = TRUE))
  expect_false(grepl(img, tab, fixed = TRUE))

  unlink(img)
}

# Group rows
dat <- mtcars[1:9, 1:8]
dat <- tt(dat) |>
  group_tt(
    i = list(
      "I like (fake) hamburgers" = 3,
      "She prefers halloumi" = 4,
      "They love tofu" = 7
    )
  )
expect_snapshot_print(dat, label = "typst-group_rows.typ")

# Group columns
dat <- mtcars[1:9, 1:8]
tab <- tt(dat) |>
  group_tt(
    j = list(
      "Hamburgers" = 1:3,
      "Halloumi" = 4:5,
      "Tofu" = 7
    )
  )
expect_snapshot_print(tab, label = "typst-group_columns.typ")

# issue #323
dat <- mtcars[1:9, 1:8]
tab <- tt(dat) |>
  group_tt(
    i = list(
      "I like (fake) hamburgers" = 3,
      "She prefers halloumi" = 4,
      "They love tofu" = 7
    ),
    j = list("Hamburgers" = 1:3, "Halloumi" = 4:5, "Tofu" = 7)
  ) |>
  style_tt(
    i = c(3, 5, 9),
    align = "c",
    background = "black",
    color = "orange"
  ) |>
  style_tt(i = -1, color = "orange")
tab@output <- "typst"
expect_snapshot_print(tab, label = "typst-issue323_group_tt_style_tt.typ")

# Frame
tab <- tt(mtcars[1:5, 1:5]) |>
  style_tt(2:3, 2:3, line_color = "red", line = "tblr", line_width = .05)
tab@output <- "typst"
expect_snapshot_print(tab, label = "typst-tblr.typ")

# Issue #357
tab <- tt(head(iris), notes = "blah") |> save_tt("typst")
expect_true(grepl("blah", tab))

# Bug: Footnotes with cell coordinates #456
tab <- tt(
  mtcars[1:4, 1:5],
  notes = list(
    a = list(i = c(0:1), j = 1, text = "Blah."),
    b = "Blah blah."
  )
)
expect_snapshot_print(tab, label = "typst-issue456.typ")

# Single row colspan bug fix
df <- data.frame(
  column_a = c("No data"),
  column_b = c(NA),
  column_c = c(NA)
)
tab <- df |>
  tt() |>
  style_tt(i = 1, j = 1, colspan = ncol(df), align = "c") |>
  save_tt("typst")
expect_true(is.character(tab) && nchar(tab) > 0)


# Figure alignment is opt-in for Typst output
tab <- tt(mtcars[1:4, 1:5]) |>
  save_tt("typst")
expect_false(grepl("#align(", tab, fixed = TRUE))

tab <- tt(mtcars[1:4, 1:5]) |>
  theme_typst(align_figure = "c") |>
  save_tt("typst")
expect_true(grepl("#align(center,", tab, fixed = TRUE))

tab <- tt(mtcars[1:4, 1:5]) |>
  theme_typst(align_figure = "r") |>
  save_tt("typst")
expect_true(grepl("#align(right,", tab, fixed = TRUE))


# theme_typst(figure = FALSE) drops only the figure wrapper: the #block[]
# preamble defining get-style() must survive or the document cannot compile
tab <- tt(mtcars[1:4, 1:5]) |>
  theme_typst(figure = FALSE)
expect_snapshot_print(tab, label = "typst-figure_false.typ")


# Typst resizing follows theme_latex() API
tab <- tt(mtcars[1:4, 1:5]) |>
  theme_typst(resize_width = 0.8, resize_direction = "down") |>
  save_tt("typst")
expect_true(grepl("#layout(size => {", tab, fixed = TRUE))
expect_true(grepl("let target-width = size.width * 0.8", tab, fixed = TRUE))
expect_true(grepl("if body-size.width > target-width", tab, fixed = TRUE))
expect_true(grepl("scale(x: factor, y: factor, reflow: true, body)", tab, fixed = TRUE))

tab <- tt(mtcars[1:4, 1:5]) |>
  theme_typst(resize_height = 0.6, resize_direction = "up") |>
  save_tt("typst")
expect_true(grepl("let target-height = size.height * 0.6", tab, fixed = TRUE))
expect_true(grepl("if body-size.height < target-height", tab, fixed = TRUE))

expect_error(
  theme_typst(tt(mtcars[1:4, 1:5]), resize_direction = "sideways"),
  "resize_direction"
)


# Issue #592
table <- data.frame(
  stringsAsFactors = FALSE,
  check.names = FALSE,
  metric = c(
    "Adoption",
    "Adoption",
    "Adoption",
    "Adoption",
    "Adoption",
    "NPS",
    "NPS",
    "NPS",
    "NPS",
    "NPS",
    "Overall Satisfaction",
    "Overall Satisfaction",
    "Overall Satisfaction",
    "Overall Satisfaction",
    "Overall Satisfaction"),
  tier = c(
    "1",
    "2 ", "3 ", "3 ", "3 ", "1",
    "2 ", "3 ", "3 ", "3 ", "1",
    "2 ", "3 ", "3 ", "3"),
  role = c(
    "",
    "x", "x", "y", "z", "",
    "x", "x", "y", "z", "",
    "x", "x", "y", "z"),
  Overall = c(
    "90.9%", "87.9%", "90.6%", "90.6%", "100%", "19",
    "39.9", "47.2", "14.6", "100", "80.7%",
    "90.4%", "80.9%", "91.8%", "100%"),
  state1 = c(
    "90.5%", "91%", "91%", "92.3%", "100%", "24.2",
    "40.3", "51.4", "11.5", "100", "82.4%",
    "89.4%", "78.4%", "91.6%", "100%"),
  state2 = c(
    "95.7%", "75%", NA, NA, NA, "11.5", "45.7", NA,
    NA, NA, "79.7%", "94.4%", NA, NA, NA),
  state3 = c(
    "91.5%", "85.9%", "95.4%", "100%", NA, "23.8",
    "44.7", "70.8", "22.2", NA, "82.4%", "88.1%",
    "55.6%", "98.4%", NA)
)
tab <- tt(table) |>
  theme_empty() |>
  style_tt(i = c(3, 8, 13), j = 2, rowspan = 3, alignv = "m") |>
  style_tt(i = 0, line = "tblr") |>
  style_tt(j = 1, line = "l") |>
  style_tt(j = 2, i = 1:nrow(table), alignv = "m", line = "lt") |>
  style_tt(j = 3:length(table), i = 1:nrow(table), line = "r") |>
  style_tt(j = 4:length(table), i = 1:nrow(table), line = "t") |>
  style_tt(j = 3, i = c(1, 2, 3, 6, 7, 8, 11, 12, 13, 16), line = "t") |>
  style_tt(
    i = seq(1, nrow(table), by = 5),
    j = 1,
    rowspan = 5,
    align = "c",
    alignv = "m",
    line = "lt"
  ) |>
  style_tt(i = nrow(table), j = 1:length(table), line = "b") |>
  format_tt(linebreak = "\n", replace = "", output = "typst")
expect_snapshot_print(tab, label = "typst-issue592.typ")



options(tinytable_print_output = NULL)


# Column-group underlines must not merge into a single rule when two groups
# are adjacent. Typst `table.hline()` snaps to column boundaries and has no
# trim option, so the rules are drawn inside the group header cells with
# `place()`, which stops short of the column edges.
tab <- tt(head(mtcars, 4)) |>
  group_tt(j = list("Cyl" = 1:3, "Disp" = 4:6)) |>
  style_tt(i = 1, background = "pink")
out <- build_tt(tab, "typst")@table_string
expect_true(grepl(
  "table.cell(colspan: 3, align: center)[Cyl #place(bottom, dy: 0.4em, line(length: 100%, stroke: 0.03em))]",
  out,
  fixed = TRUE
))
expect_true(grepl(
  "table.cell(colspan: 3, align: center)[Disp #place(bottom, dy: 0.4em, line(length: 100%, stroke: 0.03em))]",
  out,
  fixed = TRUE
))
# the replaced hline is not also drawn at the table level
expect_false(grepl("table.hline(y: 1,", out, fixed = TRUE))
# other rules are untouched
expect_true(grepl("table.hline(y: 2,", out, fixed = TRUE))

# Single-column groups get the same treatment
tab <- tt(head(mtcars, 4)) |> group_tt(j = list("A" = 1, "B" = 2))
out <- build_tt(tab, "typst")@table_string
expect_true(grepl(
  "[A #place(bottom, dy: 0.4em, line(length: 100%, stroke: 0.03em))]",
  out,
  fixed = TRUE
))

# Issue #679: an unspecified `line_color` must not be hard-coded to black.
# Typst stroke folding then lets the document's own styling supply the paint.
tab <- tt(head(mtcars, 4)) |>
  style_tt(i = c(1, 3), line = "b", line_width = 0.05)
out <- build_tt(tab, "typst")@table_string
expect_false(grepl("black", out, fixed = TRUE))
expect_true(grepl("table.hline(y: 2, start: 0, end: 11, stroke: 0.05em),", out, fixed = TRUE))
# dashed rules omit `paint:` rather than the whole dictionary
tab <- tt(head(mtcars, 4)) |> style_tt(i = 1, line = "b", line_type = "dashed")
out <- build_tt(tab, "typst")@table_string
expect_true(grepl('stroke: (thickness: 0.1em, dash: "dashed")', out, fixed = TRUE))
# an explicit color is still honored
tab <- tt(head(mtcars, 4)) |> style_tt(i = 1, line = "b", line_color = "teal")
out <- build_tt(tab, "typst")@table_string
expect_true(grepl('stroke: 0.1em + rgb("#008080")', out, fixed = TRUE))

# Issue #669: notes must not stretch the table.
dat669 <- data.frame(
  Grp = c("I", "II"),
  ColA = c("2,000", "5,000"),
  ColB = c("10,000", "20,000"),
  Ratio = c("20%", "25%")
)
note669 <- "This is a table note that is moderately long and causes the table to stretch."
tab <- tt(dat669, notes = note669)
out <- build_tt(tab, "typst")@table_string
# proportional fr columns computed from measured natural widths
expect_true(grepl("tinytable-coldata", out, fixed = TRUE))
expect_true(grepl("columns: tinytable-naturals.map(w => w.pt() * 1fr),", out, fixed = TRUE))
# notes are capped at the table's natural width
expect_true(grepl("calc.min(tinytable-naturals.sum(), size.width)", out, fixed = TRUE))
# scalar width keeps equal fixed columns, consistent with other formats
tab <- tt(dat669, width = 0.8, notes = note669)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("columns: (20.00%, 20.00%, 20.00%, 20.00%),", out, fixed = TRUE))
expect_false(grepl("tinytable-coldata", out, fixed = TRUE))
# no notes and no width: plain auto columns, no measurement machinery
tab <- tt(dat669)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("columns: (auto, auto, auto, auto),", out, fixed = TRUE))
expect_false(grepl("tinytable-coldata", out, fixed = TRUE))
# per-column widths keep fixed percentages
tab <- tt(dat669, width = c(0.1, 0.2, 0.2, 0.3))
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("columns: (10.00%, 20.00%, 20.00%, 30.00%),", out, fixed = TRUE))

# Issue #695: with notes, column widths ignored indent and counted spanning
# group labels in every column.
dat695 <- data.frame(Yr = c(2025L, 2026L, 2024L), N = c(1L, 2L, 3L))
tab <- tt(dat695, notes = "n") |>
  group_tt(i = list("New rules" = 1, "Old" = 3)) |>
  style_tt(i = "~groupi", j = 1, indent = 2)
out <- build_tt(tab, "typst")@table_string
coldata <- sub("(?s).*#let tinytable-coldata = \\((.*?)\n  \\)\n.*", "\\1", out, perl = TRUE)
# spanning group labels are not measured as single-column content...
expect_false(grepl("[New rules]", coldata, fixed = TRUE))
expect_false(grepl("[Old]", coldata, fixed = TRUE))
# ...but as spans covering all columns
expect_true(grepl("#let tinytable-spans = ((0, 2, [New rules]), (0, 2, [Old]),)", out, fixed = TRUE))
# indented cells are measured with their indent
expect_true(grepl("([Yr], pad(left: 2em, [2025]), pad(left: 2em, [2026]), pad(left: 2em, [2024]),),", out, fixed = TRUE))
expect_true(grepl("([N], [1], [2], [3],),", out, fixed = TRUE))
# matrix-inserted group rows hold per-column content and are still measured
tab <- tt(dat695, notes = "n") |>
  group_tt(i = 2, j = matrix(c("wide-inserted-value", "q"), nrow = 1))
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("([Yr], [2025], [wide-inserted-value], [2026], [2024],),", out, fixed = TRUE))
expect_true(grepl("#let tinytable-spans = ()", out, fixed = TRUE))
# column-wide indent is measured; a later indent = 0 overrides an earlier one
tab <- tt(data.frame(a = c(1000, 2)), notes = "n") |> style_tt(j = 1, indent = 2)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("(pad(left: 2em, [a]), pad(left: 2em, [1000]), pad(left: 2em, [2]),),", out, fixed = TRUE))
tab <- tt(data.frame(a = c(1000, 2)), notes = "n") |>
  style_tt(i = 1, j = 1, indent = 20) |>
  style_tt(i = 1, j = 1, indent = 0)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("([a], [1000], [2],),", out, fixed = TRUE))
# empty theme (no styles at all) with notes does not error
out <- build_tt(tt(data.frame(a = 1, b = 2), theme = "empty", notes = "n"), "typst")@table_string
expect_true(grepl("([a], [1],),", out, fixed = TRUE))

# Issue #744: with notes, column widths assumed a 5pt inset and ignored styles.
dat744 <- data.frame(city = c("Oslo", "Trondheim"), count = c(12L, 401L))
tab <- tt(dat744, notes = "n")
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("inset: table.inset, cell", out, fixed = TRUE))
expect_true(grepl("inset: table.inset, ..col", out, fixed = TRUE))
expect_false(grepl("inset: 5pt", out, fixed = TRUE))
expect_true(grepl("([city], [Oslo], [Trondheim],),", out, fixed = TRUE))
# styles that change the width of text are measured, including in headers
tab <- tt(dat744, notes = "n") |>
  style_tt(i = 0, j = 1, italic = TRUE) |>
  style_tt(i = 1, j = 1, monospace = TRUE) |>
  style_tt(i = 2, j = 1, bold = TRUE, fontsize = 1.5, indent = 1) |>
  style_tt(i = 2, j = 2, smallcap = TRUE)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl(
  "(emph([city]), math.mono([Oslo]), strong(pad(left: 1em, text(size: 1.5em, [Trondheim]))),),",
  out,
  fixed = TRUE
))
expect_true(grepl("([count], [12], smallcaps([401]),),", out, fixed = TRUE))
# later calls win, and styles without effect on width are not measured
tab <- tt(dat744, notes = "n") |>
  style_tt(j = 1, bold = TRUE, color = "red") |>
  style_tt(j = 1, bold = FALSE)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("([city], [Oslo], [Trondheim],),", out, fixed = TRUE))
# styled spanning cells
tab <- tt(dat744, notes = "n") |>
  group_tt(i = list("Group" = 1)) |>
  style_tt(i = "groupi", bold = TRUE)
out <- build_tt(tab, "typst")@table_string
expect_true(grepl("((0, 2, strong([Group])),)", out, fixed = TRUE))
