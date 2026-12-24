source("helpers.R")

# #705. Use unrounded source values, keeping previous styles on NA.
tab <- tt(data.frame(p = c(.0499, .05, .25))) |>
  format_tt(digits = 2, num_fmt = "decimal") |>
  style_tt(color = "blue") |>
  style_tt(
    bold = function(p) p < .05,
    color = function(p) ifelse(p < .05, "red", NA_character_),
    fontsize = function(p) 1.2
  )
s <- build_tt(tab, "html")@style_other
expect_equal(s$bold[s$i > 0], c(TRUE, FALSE, FALSE))
expect_equal(s$color[s$i > 0], c("red", "blue", "blue"))
expect_equal(s$fontsize[s$i > 0], rep(1.2, 3))
expect_true(is.na(s$bold[s$i == 0]))

# Preserve types, selected order, duplicate indices and literal recycling.
# Unlikely name: `i = callback_num > 1` below finds a global variable before the column.
dat <- data.frame(callback_num = 1:3, b = as.Date("2026-01-01") + 1:3)
seen <- new.env()
record <- function(x) {
  seen$values <- c(seen$values, list(x))
  TRUE
}
tab <- tt(dat) |>
  style_tt(i = c(3, 1, 3), j = c(2, 1), italic = record, color = letters[1:6])
expect_true(is.null(seen$values))
s <- build_tt(tab, "html")@style
expect_identical(seen$values, list(dat$b[c(3, 1, 3)], dat$callback_num[c(3, 1, 3)]))
expect_equal(s$color[!is.na(s$color)], letters[1:6])

seen$values <- NULL
mask <- matrix(c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE), 3)
tab <- style_tt(tt(dat), i = mask, underline = record)
s <- build_tt(tab, "html")@style
expect_identical(seen$values, list(dat$callback_num[c(1, 3)], dat$b[2]))
expect_equal(s$i[which(s$underline)], c(1, 3, 2))

seen$values <- NULL
tab <- tt(dat, caption = "Title", notes = "Note") |>
  group_tt(i = list(A = 1, B = 3)) |>
  style_tt(i = c(5, 4, 2, 0), j = 1, strikeout = record) |>
  style_tt(i = callback_num > 1, j = 1, smallcap = record) |>
  style_tt(i = "caption", bold = record) |>
  style_tt(i = "notes", italic = record) |>
  style_tt(i = "groupi", color = record) |>
  style_tt(i = "colnames", background = record) |>
  style_tt(i = integer(), bold = record)
s <- build_tt(tab, "html")@style
expect_identical(seen$values, list(c(3L, 1L), 2:3))
expect_equal(unname(s$i[which(s$strikeout)]), c(5, 2))
expect_equal(unname(s$i[which(s$smallcap)]), c(3, 5))

expect_error(build_tt(style_tt(tt(dat), bold = function(x) 1), "html"), "bold.*column 1")
expect_error(build_tt(style_tt(tt(dat), j = 2, color = function(x) c("red", "blue")), "html"), "color.*column 2")
expect_error(build_tt(style_tt(tt(dat), fontsize = function(x) matrix(1)), "html"), "fontsize.*column 1")
