pkgload::load_all(quiet = TRUE)
dest <- commandArgs(TRUE)[1]
dir.create(dest, showWarnings = FALSE, recursive = TRUE)
for (sparse in c(TRUE, FALSE)) {
  z <- tt(as.data.frame(matrix(1:10000, 1000)))
  z <- if (sparse) {
    style_tt(z, i = 1:100, j = 1, bold = TRUE)
  } else {
    style_tt(z, bold = TRUE, background = "#ffcccc")
  }
  tmp <- build_tt(z, "html")
  file <- file.path(dest, paste0("profile", sparse))
  Rprof(file, interval = .01)
  for (idx in seq_len(if (sparse) 15 else 3)) {
    tmp <- build_tt(z, "html")
  }
  Rprof(NULL)
  print(head(summaryRprof(file)$by.total, 20))
}
