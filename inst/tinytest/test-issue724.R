# Drop trailing fractional zeros without changing the exponent.
x <- c(0, 1, -1.2, 1.23e-10, 1e10, 1e100)
expected <- c("0e+00", "1e+00", "-1.2e+00", "1.23e-10", "1e+10", "1e+100")
expect_identical(
  format_vector(x, digits = 3, num_fmt = "scientific", num_zero = FALSE),
  expected
)
expect_identical(
  format_tt(x, digits = 3, num_fmt = "scientific", num_zero = FALSE),
  expected
)
expect_identical(
  format_vector(c(1, 1.2), digits = 3, num_fmt = "scientific", num_zero = TRUE),
  c("1.000e+00", "1.200e+00")
)
expect_identical(
  format_vector(c(0, 10), digits = 0, num_fmt = "scientific", num_zero = FALSE),
  c("0e+00", "1e+01")
)
expect_identical(
  format_vector(c(1, 0.012), digits = 3, num_fmt = "scientific",
                num_zero = FALSE, num_mark_dec = ",", num_mark_big = "."),
  c("1e+00", "1,2e-02")
)
