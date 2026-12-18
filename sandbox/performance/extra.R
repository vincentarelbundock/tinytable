pkgload::load_all(quiet = TRUE)
dest <- commandArgs(TRUE)[1]
dir.create(dest, showWarnings = FALSE)
x <- tt(as.data.frame(matrix(1:10000, 1000)))
alt <- x
for (k in 1:1000) {
  alt <- style_tt(alt, i = k, j = 1, bold = k %% 2 == 0)
}
cases <- list(
  borders = style_tt(x, i = 1:1000, j = 1:10, line = "b", line_type = "dashed"),
  alternating = alt,
  colors = style_tt(x, i = 1:1000, j = 1:10, color = sprintf("#%06x", 1:10000)),
  dense = style_tt(x, bold = TRUE, background = "#ffcccc")
)
for (nm in names(cases)) {
  z <- cases[[nm]]
  fmt <- if (nm == "alternating") "typst" else "html"
  for (i in 0:5) {
    start <- proc.time()[3]
    result <- build_tt(z, fmt)
    if (i) cat(nm, (proc.time()[3] - start) * 1000, "\n")
  }
  writeLines(result@table_string, file.path(dest, paste0(nm, ".txt")))
}
