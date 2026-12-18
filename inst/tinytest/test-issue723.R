# Promote a suffix only when the displayed value rounds to 1000.
for (digits in c(2, 3)) {
  x <- c(999.9, 999999, 999999999, 999999999999, -999999)
  expect_equivalent(
    format_vector(x, digits = digits, num_suffix = TRUE),
    c("1K", "1M", "1B", "1T", "-1M")
  )
}

expect_equivalent(
  format_vector(c(995, 999.49, 999.5, 1000, 999.9e12, NA, Inf),
                digits = 2, num_suffix = TRUE, num_mark_big = ","),
  c("995", "999", "1K", "1K", "1,000T", "NA", "Inf")
)
expect_equivalent(
  format_vector(c(999.9, 999.999), digits = 4, num_suffix = TRUE,
                num_zero = TRUE, num_mark_dec = ",", num_mark_big = "."),
  c("999,9", "1K")
)
