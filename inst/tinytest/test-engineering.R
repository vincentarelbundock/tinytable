source("helpers.R")

# Exercise the vector and lazy table paths with the same inputs.
check_engineering <- function(x, expected, digits = 2, num_zero = TRUE, ...) {
  actual <- format_vector(
    x, num_fmt = "engineering", digits = digits, num_zero = num_zero, ...
  )
  expect_identical(actual, expected)
  tab <- tt(data.frame(value = x)) |>
    format_tt(
      j = "value", num_fmt = "engineering", digits = digits,
      num_zero = num_zero, replace = FALSE, ...
    ) |>
    save_tt("dataframe")
  expect_identical(tab[[1]][-1], expected)
}

check_engineering(
  c(0.000012, 0.012, 12000, -12e9),
  c("12.00e-06", "12.00e-03", "12.00e+03", "-12.00e+09")
)
check_engineering(
  c(0L, 1L, -1000L, 1000000L),
  c("0.00e+00", "1.00e+00", "-1.00e+03", "1.00e+06")
)
check_engineering(
  c(999.51, 999.99, 999.999, -0.999999, 0.001),
  c("999.51e+00", "999.99e+00", "1.00e+03", "-1.00e+00", "1.00e-03")
)
check_engineering(c(999.9, -1001), c("1e+03", "-1e+03"), digits = 0)
check_engineering(
  c(0.0125, -12000), c("12,5e-03", "-12e+03"),
  num_zero = FALSE, num_mark_dec = ","
)
check_engineering(
  c(NA_real_, NaN, Inf, -Inf, -0), c("NA", "NaN", "Inf", "-Inf", "0.00e+00")
)
check_engineering(
  c(.Machine$double.xmin * .Machine$double.eps, .Machine$double.xmax),
  c("4.94e-324", "179.77e+306")
)
check_engineering(c(12000, 1e6), c("12K", "1M"), num_suffix = TRUE, num_zero = FALSE)

# Round ties before moving the decimal point.
check_engineering(c(1015, 6935, -1015), c("1.02e+03", "6.94e+03", "-1.02e+03"))
# Exact ties go to the even digit on every platform, including Windows.
check_engineering(
  c(2.5, 3.5, -2.5, 12.5, 2500, 3500),
  c("2e+00", "4e+00", "-2e+00", "12e+00", "2e+03", "4e+03"),
  digits = 0
)
check_engineering(c(1.125, 1.375, 1025), c("1.12e+00", "1.38e+00", "1.02e+03"))
# Values stored just beside a tie are left to sprintf().
near_tie <- c(0.15, 1.05, 0.0025, 0.0045)
expect_identical(tinytable:::round_decimal_ties(near_tie, c(1, 1, 3, 3)), near_tie)
check_engineering(c(9.999, 99.999), c("10.00e+00", "100.00e+00"))
check_engineering(c(1000, 12000, 1500000), c("1e+03", "12e+03", "1.5e+06"), num_zero = FALSE)
expect_identical(
  format_vector(0.5, digits = 2, num_suffix = TRUE, num_fmt = "scientific", num_zero_leading = FALSE),
  ".5"
)
