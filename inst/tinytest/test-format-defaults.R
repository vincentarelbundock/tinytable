source("helpers.R")

# #721. Implicit custom formatting only visits body values.
pct <- function(x) paste0(x * 100, "%")
values <- c(.1, .25)
expect_equal(format_tt(values, fn = pct), c("10%", "25%"))
expect_equal(format_tt(data.frame(a = values), fn = pct), data.frame(a = c("10%", "25%")))
seen <- list()
tab <- tt(data.frame(a = values), caption = "Cap", notes = "Note") |>
  group_tt(i = list(Group = 1)) |>
  format_tt(fn = function(x) {
    seen[[length(seen) + 1L]] <<- x
    pct(x)
  }) |>
  build_tt("markdown")
expect_equal(seen, list(values))
expect_equal(trimws(tab@data_body[[1]]), c("a", "Group", "10%", "25%"))
expect_equal(tab@caption, "Cap")
expect_equal(tab@notes[[1]], "Note")

# #722. Zero significant digits means rounding to whole numbers.
values <- c(-.4, .4, 1.5, 2.6, 1234.6)
for (fmt in c("significant", "significant_cell")) {
  expect_equal(
    format_vector(values, digits = 0, num_fmt = fmt, num_mark_big = ","),
    c("0", "0", "2", "3", "1,235")
  )
}
expect_equal(format_vector(c(1001, 1900), digits = 0, num_suffix = TRUE), c("1K", "2K"))
