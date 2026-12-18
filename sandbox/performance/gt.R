pkgload::load_all(quiet = TRUE)
dest <- commandArgs(TRUE)[1]
if (requireNamespace("gt", quietly = TRUE)) {
  for (dense in c(FALSE, TRUE)) {
    for (inline in c(FALSE, TRUE)) {
      render <- function() {
        tab <- gt::gt(as.data.frame(matrix(1:10000, 1000)))
        if (dense) {
          tab <- gt::tab_style(
            tab,
            list(
              gt::cell_text(weight = "bold"),
              gt::cell_fill(color = "#ffcccc")
            ),
            gt::cells_body()
          )
        }
        gt::as_raw_html(tab, inline_css = inline)
      }
      page <- render()
      key <- paste(
        "gt",
        if (dense) "dense" else "plain",
        if (inline) "inline" else "shared",
        sep = "-"
      )
      writeLines(page, file.path(dest, paste0("page-", key, ".html")))
      for (i in 1:5) {
        cat(key, system.time(render())[3] * 1000, "\n")
      }
    }
  }
}
