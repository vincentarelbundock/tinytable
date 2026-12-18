source("helpers.R")

# date
dates <- as.Date(c("2023-01-01", "2023-12-31"))
formatted_dates <- format_vector(dates, date = "%Y")
expect_equivalent(formatted_dates, c("2023", "2023"))
formatted_dates_full <- format_vector(dates, date = "%B %d, %Y")
expect_equivalent(formatted_dates_full, c("January 01, 2023", "December 31, 2023"))
formatted_vector <- format_vector(dates, date = "%Y")
expect_equivalent(formatted_vector, c("2023", "2023"))
d <- data.frame(dates = dates)
tab <- tt(d) |> format_tt(j = 1, date = "%Y")
formatted_table <- save_tt(tab, "dataframe")
expect_equivalent(formatted_table[[1]], c("dates", "2023", "2023"))


# markdown
input <- c(
  "This is **bold** text",
  "This is *italic* text",
  "This is `code` text")
output <- c(
  "This is <strong>bold</strong> text",
  "This is <em>italic</em> text",
  "This is <code>code</code> text")
expect_equivalent(format_vector(input, markdown = TRUE), output)

# Drop leading zeros only for nonzero fractions after rounding.
x <- c(0.82, -0.35, 0.5, 0.01, 0, -0.0001, 0.9999, -1.25, NA, NaN, Inf, -Inf)
out <- format_vector(
  x, digits = 2, num_fmt = "decimal", num_zero = TRUE,
  num_zero_leading = FALSE
)
expect_identical(out, c(
  ".82", "-.35", ".50", ".01", "0.00", "0.00", "1.00", "-1.25",
  "NA", "NaN", "Inf", "-Inf"
))
expect_identical(format_vector(0.35, digits = 2), "0.35")
expect_identical(
  format_vector(x, digits = 2, num_fmt = "scientific", num_zero_leading = FALSE),
  format_vector(x, digits = 2, num_fmt = "scientific")
)
expect_identical(
  format_vector(c(-0.35, 0.5), digits = 2, num_mark_dec = ",", num_zero_leading = FALSE),
  c("-,35", ",5")
)
expect_error(format_vector(x, num_zero_leading = "no"), "num_zero_leading")

# Select only one column and leave replacement strings intact.
dat <- data.frame(a = c(0.25, NA), b = c(0.25, 0.75))
tab <- tt(dat) |>
  format_tt(j = "a", digits = 2, num_zero_leading = FALSE, replace = "0.99") |>
  save_tt("dataframe")
expect_identical(tab[[1]], c("a", ".25", "0.99"))
expect_identical(tab[[2]], c("b", "0.25", "0.75"))

# Typst only converts a hyphen automatically when a digit follows it.
out <- tt(data.frame(a = c(-0.35, -1.25))) |>
  format_tt(digits = 2, num_fmt = "decimal", num_zero_leading = FALSE) |>
  save_tt("typst")
expect_true(grepl("[\u2212.35]", out, fixed = TRUE))
