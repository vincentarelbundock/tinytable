source("helpers.R")

# Large plain columns must keep the same formatting and precision as format().
large <- data.frame(
  id = 1:600,
  group = rep(c("  East", "", "Montréal", "West ", NA), 120),
  score = c(rep(c(NA, NaN, 0, Inf, -Inf, 2.1), 99), pi, 1e-12, 1e12, -1, 4, 5)
)
reference <- data.frame(lapply(large, function(v) trimws(format(v))))
expect_equal(tt(large)@data_body, reference)
large$day <- as.Date("2025-01-01") + large$id
expect_equal(tt(large)@data_body$day, trimws(format(large$day)))

# Issue #414
df1 = df2 = data.frame(a = c(1, 2, 3), b = c(4, 5, 6))
colnames(df1) = NULL
expect_equal(length(colnames(tt(df1, rownames = TRUE))), 0)
expect_equal(length(colnames(tt(df1))), 0)

tab1 = save_tt(tt(df1), "markdown")
tab2 = save_tt(tt(df2, colnames = FALSE), "markdown")
expect_equal(tab1, tab2)


# colnames="label"
dat <- mtcars[1:5, c("cyl", "mpg", "hp")]
attr(dat$cyl, "label") <- "Cylinders"
attr(dat$mpg, "label") <- "Miles per Gallon"
attr(dat$hp, "label") <- "Horse Power"
tab <- tt(dat, colnames = "label") |> save_tt("dataframe")
expect_equal(unlist(tab[1, ]), c("Cylinders", "Miles per Gallon", "Horse Power"))


# Issue #710: transform the full header once, leaving data names unchanged.
dat <- data.frame(sample_size = 100, mean_age = 42)
calls <- 0L
tab <- tt(dat, colnames = function(x) {
  calls <<- calls + 1L
  tools::toTitleCase(gsub("_", " ", x))
})
expect_identical(names(tab), c("Sample Size", "Mean Age"))
expect_identical(names(dat), c("sample_size", "mean_age"))
expect_identical(names(tab@data), names(dat))
expect_identical(save_tt(tab, "dataframe")[[2]], c("Mean Age", "42"))
expect_identical(names(subset(tab, select = 2:1)), c("Mean Age", "Sample Size"))
expect_identical(calls, 1L)
expect_identical(names(tt(dat, rownames = TRUE, colnames = toupper)),
                 c("ROWNAME", "SAMPLE_SIZE", "MEAN_AGE"))
expect_error(tt(dat, colnames = nchar), "character vector")
expect_error(tt(dat, colnames = function(x) x[1]), "one label per column")

labs <- c(sample_size = "N")
expect_error(tt(dat, colnames = function(x) labs[x]), "missing values")
labs["mean_age"] <- "Age"
expect_identical(names(tt(dat, colnames = function(x) labs[x])), c("N", "Age"))

# Regression: colnames = FALSE must not create a phantom header row (i = 0)
# or duplicate body row 1 in @style_other
x <- build_tt(tt(mtcars[1:3, 1:3], colnames = FALSE), "html")
expect_equal(nrow(x@style_other), 9)
expect_equal(sort(unique(x@style_other$i)), c(1, 2, 3))
expect_false(any(duplicated(x@style_other[, c("i", "j")])))

# header index sequences unchanged for nhead = 1 and nhead = 2
x1 <- build_tt(tt(mtcars[1:3, 1:3]), "html")
expect_equal(sort(unique(x1@style_other$i)), c(0, 1, 2, 3))
x2 <- build_tt(tt(mtcars[1:3, 1:3]) |> group_tt(j = list("G" = 1:2)), "html")
expect_equal(sort(unique(x2@style_other$i)), c(-1, 0, 1, 2, 3))

# Regression: as.character() errored on fresh tables because @output was
# still "tinytable"
out <- as.character(tt(mtcars[1:2, 1:2]))
expect_inherits(out, "character")
expect_true(grepl("mpg", out))

# Regression: colnames<- errored on tables created with colnames = FALSE,
# and did not restore the header row
y <- tt(mtcars[1:3, 1:3], colnames = FALSE)
colnames(y) <- c("a", "b", "c")
expect_equal(colnames(y), c("a", "b", "c"))
expect_equal(y@nhead, 1)
expect_true(grepl("a", save_tt(y, "markdown")))
y <- tt(mtcars[1:3, 1:3], colnames = FALSE)
names(y) <- c("a", "b", "c")
expect_equal(names(y), c("a", "b", "c"))
expect_equal(y@nhead, 1)
# wrong length still errors
y <- tt(mtcars[1:3, 1:3], colnames = FALSE)
expect_error(colnames(y) <- c("a", "b"))
