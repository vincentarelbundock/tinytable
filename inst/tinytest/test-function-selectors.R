source("helpers.R")

dat <- data.frame(amount = c(1, NA, 3), label = letters[1:3])
z <- tt(dat)
names(z) <- c("Amount", "Name")
indices <- function(tab) {
  s <- build_tt(tab, "html")@style
  unname(s$j[which(s$bold)])
}
expect_equal(indices(style_tt(z, j = is.numeric, bold = TRUE)), 1)
expect_equal(indices(style_tt(z, j = label, bold = TRUE)), 2)
expect_equal(indices(style_tt(z, j = "^Am", bold = TRUE)), 1)
expect_equal(indices(style_tt(z, j = is.factor, bold = TRUE)), integer(0))
expect_equal(indices(style_tt(z, i = complete.cases, j = is.numeric, bold = TRUE)), c(1, 1))

# Callbacks see typed data and original names once, before lazy formatting.
calls <- 0L
pick <- function(x) {
  calls <<- calls + 1L
  is.numeric(x)
}
tab <- z |> format_tt(j = is.numeric, sprintf = "[%s]") |>
  style_tt(i = \(d) d$amount > 2, j = pick, bold = TRUE)
expect_equal(calls, 2L)
for (fmt in c("html", "markdown")) {
  s <- build_tt(group_tt(tab, i = list(Group = 2)), fmt)@style
  expect_equal(unname(s$i[which(s$bold)]), 4)
}
expect_equal(calls, 2L)

grouped <- group_tt(z, i = list(Group = 2))
fmt <- format_tt(grouped, i = complete.cases, j = is.character, sprintf = "[%s]")
body <- build_tt(fmt, "html")@data_body
expect_equal(body[[2]][c(1, 3, 4)], c("[a]", "b", "[c]"))
plotted <- plot_tt(grouped, i = \(d) d$amount > 2, j = is.character, images = "fake.png")
expect_equal(grep("fake.png", build_tt(plotted, "html")@data_body[[2]]), 4)
expect_equal(format_tt(dat, i = complete.cases, j = is.character, sprintf = "[%s]")$label,
             c("[a]", "b", "[c]"))

# Bare column names can collide with functions. A caller variable still wins.
collision <- tt(data.frame(mean = 1, c = "b", is.numeric = "c"))
expect_equal(indices(style_tt(collision, j = c(mean, c), bold = TRUE)), 1:2)
expect_equal(indices(style_tt(collision, j = is.numeric, bold = TRUE)), 3)
expect_equal(indices(style_tt(collision, j = base::is.numeric, bold = TRUE)), 1)
local({
  mean <- 2
  expect_equal(indices(style_tt(collision, j = mean, bold = TRUE)), 2)
})
expect_error(style_tt(collision, i = mean, bold = TRUE), "Ambiguous")
expect_error(style_tt(z, i = \(d) TRUE, bold = TRUE), "per row")
expect_error(style_tt(z, i = is.na, bold = TRUE), "per row")
expect_error(style_tt(z, j = \(v) NA, bold = TRUE), "per column")
expect_error(style_tt(z, j = is.na, bold = TRUE), "per column")
expect_error(style_tt(z, j = \(v) 1, bold = TRUE), "per column")
expect_error(build_tt(style_tt(z, i = is.na(dat), j = is.numeric, bold = TRUE), "html"), "must be NULL")

# Empty selections create no media and still check the requested length.
expect_identical(plot_tt(z, i = \(d) d$amount < 0, images = character()), z)
expect_identical(plot_tt(z, j = is.factor, images = character()), z)
expect_identical(plot_tt(z, i = integer(), images = character()), z)
expect_error(plot_tt(z, j = is.factor, images = "unused.png"), "length")

# Factor and character selectors must remain distinct after constructing a table.
mixed <- data.frame(f = factor(c("a", "b")), text = c("x", "y"))
ft <- tt(mixed)
expect_equal(indices(style_tt(ft, j = is.factor, bold = TRUE)), 1)
expect_equal(indices(style_tt(ft, j = is.character, bold = TRUE)), 2)
expect_equal(build_tt(format_tt(ft, j = is.factor, replace = list(A = "a")), "html")@data_body[[1]], c("A", "b"))

v <- c(1.123, 2.345)
expect_equal(format_tt(v, j = is.numeric, digits = 2), c("1.1", "2.3"))
expect_identical(format_tt(v, j = is.character, digits = 2), v)
expect_equal(format_tt(v, i = \(d) d$tinytable > 2, digits = 2), c("1.123", "2.3"))
expect_equal(format_tt(mixed$f, j = is.factor, fn = toupper), c("A", "B"))

# A mix of caller indices and functions is not a list of bare column names.
local({
  mean <- 3L
  expect_error(indices(style_tt(collision, j = c(mean, c), bold = TRUE)), "Cannot mix")
})
expect_identical(format_tt(mixed, j = is.factor, fn = toupper)$f, c("A", "B"))
expect_identical(format_tt(mixed, j = is.factor, replace = list(A = "a"))$f, c("A", "b"))

# Function names are resolved the same way for plain and wrapped data.
conflict <- data.frame(mean = 1, sum = 2, other = 3)
named <- format_tt(conflict, j = c(mean, sum), sprintf = "[%s]")
expect_equal(named$mean, "[1]")
expect_equal(named$sum, "[2]")
expect_identical(named$other, 3)
expect_identical(format_tt(mixed$f, i = \(d) rep(FALSE, nrow(d)), fn = toupper), mixed$f)

# A partial or empty column selector also limits header formatting.
tab <- tt(data.frame(a = 1, b = "x")) |> group_tt(j = list(num = 1, txt = 2))
headers <- function(select) {
  built <- tab |>
    format_tt(i = c("colnames", "groupj"), j = select, fn = toupper) |>
    build_tt("html")
  c(colnames(built), unname(unlist(built@group_data_j)))
}
expect_equal(headers(is.numeric), c("A", "b", "NUM", "txt"))
expect_equal(headers(is.factor), c("a", "b", "num", "txt"))

# A successful NULL lookup still means all columns, even with a name collision.
forward <- function(x, sel = NULL) format_tt(x, j = sel, sprintf = "[%s]")
input <- data.frame(sel = 1, b = 2)
expect_identical(forward(input)$b, "[2]")
expect_identical(build_tt(forward(tt(input)), "html")@data_body$b, "[2]")
local({
  mean <- 3L
  x <- tt(data.frame(mean = 1, amount = 2, other = 3))
  expect_error(style_tt(x, j = c(mean, amount), bold = TRUE), "Cannot mix")
})

grp <- format_tt(tab, i = "groupj", j = c(1, 1), sprintf = "[%s]")
expect_identical(build_tt(grp, "html")@group_data_j[[1]], "[num]")

unsafe <- data.frame(a = 1, b = TRUE, c = as.Date("2026-01-01"))
names(unsafe) <- c("<b>a</b>", "<b>b</b>", "<b>c</b>")
escaped <- build_tt(tt(unsafe, engine = "tabulator", escape = TRUE), "html")
expect_true(all(grepl("&lt;b&gt;", colnames(escaped), fixed = TRUE)))

expect_identical(format_tt(iris, digits = 2)$Species, iris$Species)
expect_identical(format_tt(mixed, j = is.factor, replace = list(C = "missing"))$f, mixed$f)
dots <- function(x, ...) format_tt(x, j = c(...), sprintf = "[%s]")
expect_identical(dots(input, 1, 2), forward(input))
expect_error(forward(input, stop("invalid selector")), "invalid selector")
both <- function(x, sel) format_tt(x, j = c(sel, b), digits = 2)
expect_error(both(input, stop("invalid selector")), "invalid selector")
once <- format_tt(tab, i = "colnames", j = c(1, 1), fn = make.unique)
expect_identical(colnames(build_tt(once, "html")), c("a", "b"))

local({
  probe <- new.env()
  sel <- bquote({
    assign("ran", TRUE, envir = .(probe))
    1L
  })
  expect_error(format_tt(input, j = c(sel), digits = 2))
  expect_null(probe$ran)
})
labels <- data.frame(f = factor(c("a", "b")))
for (rows in list(NULL, 2L)) {
  formatted <- format_tt(tt(labels), i = rows, other = identity)
  expect_identical(build_tt(formatted, "html")@data_body$f, c("a", "b"))
}
