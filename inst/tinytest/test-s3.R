source("helpers.R")

tt.lm <- function(x, ...) {
  estimates <- coef(summary(x))
  results <- data.frame(term = rownames(estimates), estimates, row.names = NULL)
  tt(results, ...)
}

tab <- lm(mpg ~ hp, data = mtcars) |> tt()
expect_inherits(tab, "tinytable")
expect_equal(nrow(tab), 2)
expect_equal(ncol(tab), 5)

tab <- lm(mpg ~ hp + factor(cyl), data = mtcars) |> tt()
expect_equal(nrow(tab), 4)
expect_equal(ncol(tab), 5)

rm("tt.lm")
