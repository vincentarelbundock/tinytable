# Reuse the installed package and output directory from fixtures.R.
dir <- out
write_table <- function(x, name) {
  html <- save_tt(theme_html(x, portable = TRUE), "html")
  writeLines(html, file.path(dir, paste0(name, ".html")))
}

dat <- data.frame(
  id = LETTERS[1:6], p = c(.051, .049, .2, NA, .2, .49),
  team = factor(c("X", "X", "Y", "Y", "Y", "X"), levels = c("Y", "X")),
  day = as.Date("2025-12-29") + 0:5,
  flag = c(TRUE, FALSE, TRUE, NA, TRUE, FALSE)
)
base <- tt(dat, caption = "Results", notes = "Source") |>
  format_tt(j = "p", digits = 2, num_fmt = "decimal", num_zero = TRUE) |>
  format_tt(j = "day", date = "%b %Y") |>
  style_tt(j = "p", bold = function(x) x < .05)
write_table(base |>
  theme_striped() |>
  style_tt(i = 2, j = 3, background = "teal") |>
  style_tt(i = 2, j = 1, line = "b", line_color = "red") |>
  interactive_tt(filter = TRUE), "display")
full <- base |>
  group_tt(j = list(Results = 1:2, Details = 3:5)) |>
  interactive_tt(filter = list(p = "range", team = "select", id = "text",
    day = "date", flag = "boolean"), pagination = c(2, 4), export = TRUE,
    resize = TRUE, reorder = TRUE, hide = TRUE, select = TRUE, sticky = TRUE,
    height = "500px", persist = "results", raw = c("p", "day", "flag"))
write_table(full, "full")
grouped <- base |>
  group_tt(i = list(First = 1, Second = 4)) |>
  style_tt(j = 3, rowspan = "auto") |>
  interactive_tt(pagination = 2, select = "single", hide = TRUE)
write_table(grouped, "grouped")
large <- data.frame(
  id = 1:250, label = sprintf("Car %03d", 1:250), price = (1:250) / 10,
  category = factor(rep(c("A", "Z", NA, "Z", "A"), 50), levels = c("Z", "A"))
)
write_table(tt(large) |>
  format_tt(j = "price", digits = 2, num_fmt = "decimal", num_zero = TRUE) |>
  style_tt(i = 250, j = "label", bold = TRUE) |>
  interactive_tt(pagination = 10, filter = list(id = "range", label = "select"), select = TRUE,
    reorder = TRUE, hide = TRUE, export = "csv"), "paged")
write_table(tt(large) |> interactive_tt(pagination = 10, lazy = FALSE), "blocked")
write_table(tt(dat[1:3, 1:2]) |>
  group_tt(i = c(1, 1, 4), j = cbind(c("First", "Second", "Total"), c("", "", "3"))) |>
  interactive_tt(pagination = 2), "inserted")
options(knitr.in.progress = TRUE)
writeLines(c("<!doctype html>",
  save_tt(theme_html(full, portable = TRUE), "html"),
  save_tt(theme_html(grouped, portable = TRUE), "html")), file.path(dir, "both.html"))

# Pass a lazy table through Quarto's HTML serializer without requiring knitr.
labels <- rep(c(rep("a > b", 10), rep("longer\u00a0label", 10)), 6)
encoded <- tt(data.frame(id = 1:120, label = labels)) |>
  theme_html(portable = TRUE) |>
  interactive_tt(pagination = 10)
writeLines(c(
  "---", "format:", "  html:", "    embed-resources: true", "---", "",
  "```{=html}", save_tt(encoded, "html"), "```"
), file.path(out, "encoded.qmd"))
