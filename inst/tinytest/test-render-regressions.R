source("helpers.R")
options(tinytable_format_replace = FALSE, tinytable_format_bool = NULL)
d <- data.frame(a = 1:3, b = 4:6)
values <- function(x) save_tt(x, "dataframe")
html <- function(x) save_tt(x, "html")

# Inserts shift existing labels and generated spans, including ties.
x <- tt(d) |> group_tt(i = list(A = 1)) |> group_tt(i = list(B = 1))
expect_identical(values(x)[[1]], c("a", "B", "A", "1", "2", "3"))
expect_identical(values(x)[[2]], c("b", "", "", "4", "5", "6"))
expect_error(group_tt(tt(d), i = list(A = 1, B = 9)))
expect_error(group_tt(tt(d), i = 1:2, j = matrix(letters[1:6], 3)))
expect_error(group_tt(tt(d), i = c("A", "B")))
x <- tt(d) |> group_tt(j = list(Inner = 1:2)) |> group_tt(j = list(Outer = 1:2))
labels <- function(x, row) build_tt(format_tt(x, i = row, fn = toupper), "html")@group_data_j[[1]]
expect_identical(labels(x, -1), c("Outer", "INNER"))
expect_identical(labels(x, -2), c("OUTER", "Inner"))
names(x) <- NULL
expect_identical(labels(x, 0), c("Outer", "INNER"))
x <- group_tt(tt(data.frame(A.X.p = 1, B.X.q = 2)), j = ".")
expect_identical(unname(unlist(x@group_data_j[2, ])), c("X", "X"))

# Display labels come from their own source column even with duplicate keys.
labelled <- data.frame(a = factor("a"), b = 1)
attr(labelled[[1]], "label") <- "One"
attr(labelled[[2]], "label") <- "Two"
names(labelled) <- c("same", "same")
expect_identical(names(tt(labelled, colnames = "label")), c("One", "Two"))
expect_equal(tt(d, width = c(.3, .7), rownames = TRUE)@width, c(1/3, .2, .7*2/3))

# With row names, one width per displayed column is accepted as-is, the first
# applying to the row names, and reaches every backend.
dm <- head(mtcars[, 1:6])
w7 <- c(.22, .12, .14, .12, .12, .16, .12)
x <- tt(dm, rownames = TRUE, width = w7)
expect_equal(x@width, w7)
expect_true(grepl("X[0.22]X[0.12]X[0.14]", paste(capture.output(print(x, "latex")), collapse = "\n"), fixed = TRUE))
expect_true(grepl("columns: (22.00%, 12.00%, 14.00%", paste(capture.output(print(x, "typst")), collapse = "\n"), fixed = TRUE))
expect_error(tt(dm, rownames = TRUE, width = rep(.1, 5)), pattern = "length 1, 6.*or 7")
expect_error(tt(dm, width = w7), pattern = "length 1 or 6")
expect_identical(
  names(tt(dm, rownames = TRUE, width = w7, colnames = toupper)),
  toupper(c("rowname", names(dm)))
)

# A rectangular marker preserves each value, and removing a column never
# causes data.frame replacement to silently add a new column.
n <- list(s = list(i = 0:2, j = 1:2, text = "note"))
x <- tt(d, notes = n)
expect_identical(values(x)[[1]], c("a^s^", "1^s^", "2^s^", "3"))
expect_identical(values(x)[[2]], c("b^s^", "4^s^", "5^s^", "6"))
expect_warning(subset(x, select = a), "footnote")
expect_equal(ncol(values(suppressWarnings(subset(x, select = a)))), 1)
expect_identical(names(subset(x, select = TRUE)), names(d))
expect_error(subset(x, select = c(NA, TRUE)))
if (requireNamespace("data.table", quietly = TRUE)) {
  y <- tt(d[2:1], notes = list(s = list(i = 0:1, j = 1, text = "note")))
  expect_identical(values(rbind2(tt(d), y))[[2]][c(2, 5, 6)], c("4", "b^s^", "4^s^"))
  expect_identical(values(rbind2(tt(d), y, headers = FALSE))[[2]][c(1, 5)], c("b", "4^s^"))
  expect_identical(values(rbind2(tt(d), y, use_names = FALSE))[[1]][6], "4^s^")
}

# Matrix selectors follow the data through grouping and column selection.
mask <- as.matrix(d) > 3
x <- tt(d) |> format_tt(i = mask, fn = function(v) as.character(v * 10))
expect_identical(values(subset(x, select = b))[[1]], c("b", "40", "50", "60"))
expect_identical(values(group_tt(x, i = list(G = 1)))[[2]], c("b", "", "40", "50", "60"))
expect_error(values(format_tt(tt(d), i = matrix(TRUE, 2, 2), fn = toupper)), "dimensions")
expect_error(values(format_tt(tt(d), fn = function(v) stop("bad input"))), "column 1.*bad input")
expect_error(values(format_tt(tt(d), fn = function(v) v[1:2])), "column 1")
expect_identical(format_tt(as.Date("2020-01-01"), date = "%Y"), "2020")
expect_identical(format_tt(data.frame(f = factor("a")), fn = toupper)$f, "A")
expect_identical(format_tt(1:2, digits = 2, num_fmt = "decimal", num_zero = TRUE), c("1.00", "2.00"))
expect_true(grepl('data-qmd="say &quot;hi&quot; &amp; go"', html(
  format_tt(tt(data.frame(a = 'say "hi" & go')), quarto = TRUE)), fixed = TRUE))

# Plot calls hold payloads only. Clipping a plot clips matching column blocks.
p <- plot_tt(tt(d), j = 1:2, images = paste0(letters[1:6], ".png"))
expect_true(is.null(p@lazy_plot[[1]]$x))
expect_identical(subset(p, select = a)@lazy_plot[[1]]$images, paste0(letters[1:3], ".png"))
expect_equal(length(plot_vector(images = c("a.png", "b.png"), output = "markdown")), 2L)
if (capabilities("png")) local({
  dest <- tempfile()
  dir.create(dest)
  on.exit(unlink(dest, recursive = TRUE))
  p <- plot_tt(tt(d), j = 1, fun = "bar", data = as.list(1:3))
  for (ext in c("typ", "tex")) {
    path <- file.path(dest, paste0("table.", ext))
    save_tt(p, path)
    txt <- readLines(path)
    expect_true(any(grepl("tinytable_assets/tinytable_", txt, fixed = TRUE)))
    expect_false(any(grepl(dest, txt, fixed = TRUE)))
  }
  expect_equal(length(list.files(file.path(dest, "tinytable_assets"))), 6L)
})

# A finalize callback still sees the full grid and formatted table.
x <- style_tt(tt(d), finalize = function(x) {
  stopifnot(nrow(x@style_other) == 8L, nzchar(x@table_string))
  x
})
expect_identical(values(x), values(tt(d)))
for (fmt in c("html", "latex", "typst", "markdown", "ansi")) {
  expect_identical(style_vector(letters, output = fmt, bold = TRUE),
                   style_vector(letters, output = fmt, bold = rep(TRUE, 26)))
}

# Repeated and reordered markers are expanded in document order.
x <- tt(data.frame(a = 1))
attr(x, "docx_images") <- data.frame(id = c("rId3", "rId4"), height = 1,
                                    ratio = 1, target = c("a.jpg", "b.jpg"))
x@table_string <- paste(tinytable:::docx_image_marker(c(2, 1, 2)), collapse = "")
drawings <- tinytable:::docx_drawings(x, c(2L, 1L))
expect_true(grepl('embed="rId4".*embed="rId3".*embed="rId4"', drawings))
