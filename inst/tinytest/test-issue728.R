source("helpers.R")
using("data.table")

x <- tt(data.frame(a = 1, b = 2))
colnames(x) <- c("First", "Second")
d <- data.frame(b = 3, c = 4, a = 5)
attr(d$b, "label") <- "Bee"
attr(d$c, "label") <- "See"
attr(d$a, "label") <- "Ay"
y <- tt(d, colnames = "label")

# Labels follow the underlying data names, including new columns.
z <- rbind2(x, y)
expect_identical(names(z@data), c("a", "b", "c"))
expect_identical(colnames(z), c("First", "Second", "See"))
expect_identical(unname(unlist(z@data_body[2, ])), c("Ay", "Bee", "See"))
expect_identical(unname(unlist(z@data_body[3, ])), c("5", "3", "4"))

pos <- rbind2(x, y, use_names = FALSE)
expect_identical(colnames(pos), c("First", "Second", "Ay"))
expect_identical(unname(unlist(pos@data_body[2, ])), colnames(y))

no_insert <- rbind2(x, y, headers = FALSE)
expect_identical(colnames(no_insert), colnames(z))
expect_equal(nrow(no_insert), 2)

hidden <- tt(d, colnames = FALSE)
top <- rbind2(hidden, x)
expect_equal(length(colnames(top)), 0)
expect_equal(top@nhead, 0)
expect_equal(nrow(top), 3)
bottom <- rbind2(x, hidden)
expect_identical(colnames(bottom), c("First", "Second", ""))
expect_equal(nrow(bottom), 2)

dup <- tt(data.frame(a = 6, a = 7, check.names = FALSE))
colnames(dup) <- c("One", "Two")
expect_identical(colnames(rbind2(x, dup)), c("First", "Second", "Two"))
