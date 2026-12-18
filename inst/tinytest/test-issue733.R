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

# Empty and blank cells stay outside math mode in every format.
dat <- data.frame(Term = c("\\alpha", "", " "), Est = 1:3)
tab <- tt(dat) |> format_tt(j = 1, math = TRUE)
expect_identical(
  format_vector(c("x", "", " "), math = TRUE, output = "latex"),
  c("$x$", "", "")
)
docx <- save_tt(tab, "docx")
expect_true(grepl("<m:oMath", docx, fixed = TRUE))
expect_false(grepl("$$", docx, fixed = TRUE))
html <- save_tt(tab, "html")
expect_true(grepl(">$\\alpha$<", html, fixed = TRUE))
expect_false(grepl("$$", html, fixed = TRUE))
expect_false(grepl("$ $", html, fixed = TRUE))
latex <- save_tt(tab, "latex")
expect_true(grepl("$\\alpha$ &", latex, fixed = TRUE))
expect_false(grepl("$$", latex, fixed = TRUE))
expect_false(grepl("$ $", latex, fixed = TRUE))
for (fmt in c("typst", "markdown")) {
  out <- save_tt(tab, fmt)
  expect_false(grepl("$$", out, fixed = TRUE))
  expect_false(grepl("$ $", out, fixed = TRUE))
}
