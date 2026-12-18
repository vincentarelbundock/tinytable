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
