pkgload::load_all(quiet = TRUE)
dest <- commandArgs(TRUE)[1]
dir.create(dest, showWarnings = FALSE, recursive = TRUE)
for (count in c(1, 100, 2000)) {
  z <- tt(as.data.frame(matrix(1:2000, 200)))
  z <- style_tt(
    z,
    i = 1:200,
    j = 1:10,
    fontsize = 1 + rep(seq_len(count), length.out = 2000) / 5000
  )
  tab <- build_tt(z, "latex")
  Rprof(file.path(dest, paste0("latex", count)))
  for (k in 1:5) {
    start <- proc.time()[3]
    tab <- build_tt(z, "latex")
    cat(count, proc.time()[3] - start, "\n")
  }
  Rprof(NULL)
  print(head(
    summaryRprof(file.path(dest, paste0("latex", count)))$by.total,
    10
  ))
  writeLines(tab@table_string, file.path(dest, paste0(count, ".tex")))
}
