pkgload::load_all(quiet = TRUE)
args <- commandArgs(TRUE)
n <- as.integer(args[1])
x <- tt(as.data.frame(matrix(seq_len(n * 10), n)))
if (args[2] == "sparse") {
  x <- style_tt(x, i = 1:100, j = 1, bold = TRUE)
}
if (args[2] == "dense") {
  x <- style_tt(x, bold = TRUE)
}
file <- tempfile()
gc()
Rprofmem(file)
out <- build_tt(x, "typst")
Rprofmem(NULL)
cat(
  args,
  object.size(out@style_other),
  grep("VmHWM", readLines("/proc/self/status"), value = TRUE),
  sum(
    suppressWarnings(as.numeric(sub(" .*", "", readLines(file)))),
    na.rm = TRUE
  ),
  "\n"
)
