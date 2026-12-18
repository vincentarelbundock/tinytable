# siunitx silently omits exponents when table-format only describes a mantissa.
tab <- tt(data.frame(x = c(0.000012, 12000))) |>
  format_tt(num_fmt = "scientific", digits = 2, num_zero = TRUE) |>
  style_tt(j = 1, align = "d")
tex <- save_tt(tab, "latex")
expect_true(grepl("table-format=-1.2e-2,", tex, fixed = TRUE))
expect_true(grepl("1.20e-05", tex, fixed = TRUE))
expect_true(grepl("1.20e+04", tex, fixed = TRUE))

# Take maxima independently for each component and each column.
tab <- tt(data.frame(
  x = c("12.3", "1.234E-123", "2e4"),
  y = c("0.5", "123.45", "-1")
)) |>
  style_tt(j = 1:2, align = "d")
tex <- save_tt(tab, "latex")
expect_true(grepl("column{1}={si={table-format=-2.3e-3,", tex, fixed = TRUE))
expect_true(grepl("column{2}={si={table-format=-3.2,", tex, fixed = TRUE))

# A user-supplied template still controls the exponent field.
old <- options(tinytable_siunitx_table_format = "table-format=-%d.%de-4")
tex <- tryCatch(save_tt(tab, "latex"), finally = options(old))
expect_true(grepl("table-format=-2.3e-4}", tex, fixed = TRUE))
