source("helpers.R")

if (requireNamespace("bit64", quietly = TRUE)) {
  # #732. Both the vector and data frame paths must use numeric values,
  # even when the original bits would look like subnormal doubles.
  x <- bit64::as.integer64(c(0, 1, 1000, 123456789))
  expected <- c("0e+00", "1e+00", "1e+03", "1.23e+08")
  expect_identical(format_vector(x, num_fmt = "scientific", digits = 2), expected)
  dat <- data.frame(x = x)
  out <- format_tt(dat, num_fmt = "scientific", digits = 2)
  expect_identical(out$x, expected)
  out <- format_tt(dat, i = 3, digits = 2, num_mark_big = ",")
  expect_identical(out$x, c("0", "1", "1,000", "123456789"))
  expect_identical(dat$x, x)

  x <- bit64::as.integer64(c("1000", "9007199254740993", "-9223372036854775807", NA))
  expect_identical(
    format_vector(x, digits = 2, num_mark_big = ".", num_mark_dec = ",", replace = "-"),
    c("1.000", "9.007.199.254.740.993", "-9.223.372.036.854.775.807", "-")
  )
  for (fmt in c("scientific", "engineering")) {
    expect_identical(
      format_vector(x, digits = 2, num_fmt = fmt, replace = "-"),
      c("1e+03", "9007199254740993", "-9223372036854775807", "-")
    )
  }
  expect_identical(
    format_vector(x, digits = 2, num_suffix = TRUE, replace = "-"),
    c("1K", "9007199254740993", "-9223372036854775807", "-")
  )
}
