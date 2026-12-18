source("helpers.R")

tab <- tt(data.frame(
  Country = factor(c("Canada", "Canada", "Canada", "France", "France", "Canada")),
  Year = 2018:2023
))
auto <- style_tt(tab, j = "Country", rowspan = "auto", alignv = "t")
manual <- style_tt(tab, j = 1, i = 1, rowspan = 3) |>
  style_tt(j = 1, i = 4, rowspan = 2) |>
  style_tt(j = 1, alignv = "t")
for (fmt in c("html", "latex", "typst", "markdown", "docx")) {
  expect_equal(
    strip_random(save_tt(auto, fmt)),
    strip_random(save_tt(manual, fmt))
  )
}

spans <- function(tab) {
  settings <- build_tt(tab, "html")@style
  out <- settings[!is.na(settings$rowspan), c("i", "j", "rowspan")]
  out$i <- unname(out$i)
  rownames(out) <- NULL
  out
}

# Gaps and inserted headings split runs, including with predicate selectors.
same <- tt(data.frame(x = rep("a", 6), y = seq_len(6)))
expected <- data.frame(i = c(1, 4), j = 1, rowspan = c(2, 3))
expect_equal(
  spans(style_tt(same, i = c(5, 6, 1, 2, 4, 2), j = 1, rowspan = "auto")),
  expected
)
grouped <- group_tt(same, i = list(Middle = 3))
expect_equal(
  spans(style_tt(grouped, i = y <= 5, j = 1, rowspan = "auto")),
  expected
)
expect_equal(nrow(spans(style_tt(same, i = integer(), rowspan = "auto"))), 0L)
expect_equal(nrow(spans(style_tt(same, i = 0, rowspan = "auto"))), 0L)

# Each column has its own runs. Missing values and rounded ties stay separate.
mixed <- tt(data.frame(a = c(NA, NA, 1.11, 1.12, 3, 3), b = c(1, 1, 2:5))) |>
  format_tt(digits = 1, num_fmt = "decimal")
expect_equal(
  spans(style_tt(mixed, rowspan = "auto")),
  data.frame(i = c(5, 1), j = 1:2, rowspan = 2)
)
mask <- matrix(TRUE, 6, 2)
mask[6, 1] <- FALSE
expect_equal(
  spans(style_tt(mixed, i = mask, rowspan = "auto")),
  data.frame(i = 1, j = 2, rowspan = 2)
)
expect_error(build_tt(style_tt(tab, rowspan = "auto", colspan = 2), "html"), "colspan")
expect_error(build_tt(style_tt(tab, rowspan = "other"), "html"), "rowspan")
