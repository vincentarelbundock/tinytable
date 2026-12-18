pkgload::load_all(quiet = TRUE)
options(knitr.in.progress = TRUE)
pages <- lapply(1:4, function(i) {
  x <- tt(
    head(iris),
    caption = "Unicode Δ",
    notes = "Note",
    width = c(.2, .2, .2, .2, .2)
  ) |>
    style_tt(i = 1, j = 1, rowspan = 2, colspan = 2, background = "red") |>
    style_tt(i = 1, j = 3, colspan = 2, bold = TRUE) |>
    style_tt(
      i = 2,
      j = 2,
      color = "green",
      line = "tr",
      line_type = "dashed"
    ) |>
    style_tt(i = 3, j = 2, html_css = "color: purple") |>
    theme_html(portable = TRUE)
  save_tt(x, "html")
})
writeLines(
  c('<!DOCTYPE html><meta charset="UTF-8">', unlist(pages)),
  file.path(commandArgs(TRUE)[1], "page-multi.html")
)
