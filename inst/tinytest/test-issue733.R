source("helpers.R")

# Typst treats unquoted multi-letter names in math as variables.
values <- c(1.5, NA_real_)
tab <- tt(data.frame(x = values)) |> format_tt(math = TRUE, replace = FALSE) |> save_tt("typst")
expect_true(grepl("[$1.5$]", tab, fixed = TRUE))
expect_true(grepl("[NA]", tab, fixed = TRUE))
expect_false(grepl("$NA$", tab, fixed = TRUE))

expect_identical(
  format_vector(values, math = TRUE, output = "typst", replace = "missing"),
  c("$1.5$", "missing")
)
expect_identical(
  format_vector(c("x", NA_character_), math = TRUE, output = "typst"),
  c("$x$", "NA")
)
expect_identical(
  format_vector(values, math = TRUE, output = "latex"),
  c("$1.5$", "$NA$")
)
