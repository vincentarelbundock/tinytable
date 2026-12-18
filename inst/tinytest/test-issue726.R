# Decimal and grouping commas require different siunitx options, even in
# adjacent columns. A formatter for another output must not override them.
tab <- tt(data.frame(
  a = c(0.82, -0.35, 12.5),
  b = c(1234.5, 0.25, 98765.125),
  c = c(1234.5, 0.25, 98765.125)
)) |>
  format_tt(j = "a", digits = 2, num_fmt = "decimal", num_zero = TRUE, num_mark_dec = ",") |>
  format_tt(j = 2, digits = 2, num_fmt = "decimal", num_zero = TRUE, num_mark_big = ",") |>
  format_tt(j = 3, digits = 2, num_fmt = "decimal", num_zero = TRUE,
            num_mark_dec = ",", num_mark_big = ".") |>
  format_tt(digits = 3, output = "html") |>
  style_tt(j = 1:3, align = "d")
tex <- save_tt(tab, "latex")
spec <- grep("si={", strsplit(tex, "\n")[[1]], fixed = TRUE, value = TRUE)
expect_true(grepl("table-format=-2.2,", spec[1], fixed = TRUE))
expect_true(grepl("input-decimal-markers={,},output-decimal-marker={,}", spec[1], fixed = TRUE))
expect_true(grepl("input-ignore={,},group-separator={,}", spec[2], fixed = TRUE))
expect_true(grepl("group-digits=integer,group-minimum-digits=4", spec[2], fixed = TRUE))
expect_true(grepl("table-format=-5.2,", spec[3], fixed = TRUE))
expect_true(grepl("input-ignore={.},group-separator={.}", spec[3], fixed = TRUE))
expect_true(grepl("0,82 & 1,234.50 & 1.234,50", tex, fixed = TRUE))
