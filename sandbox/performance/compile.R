pkgload::load_all(quiet = TRUE)
dest <- commandArgs(TRUE)[1]
dir.create(dest, showWarnings = FALSE, recursive = TRUE)
tab <- tt(as.data.frame(matrix(1:60, 12))) |>
  style_tt(bold = TRUE, background = "#ffcccc") |>
  style_tt(i = seq(1, 12, 2), j = 1:3, italic = TRUE) |>
  group_tt(j = list(Left = 1:2, Right = 3:5)) |>
  group_tt(i = list(First = 1, Second = 7))
writeLines(
  sprintf(latex_standalone, save_tt(tab, "latex")),
  file.path(dest, "table.tex")
)
writeLines(save_tt(tab, "typst"), file.path(dest, "table.typ"))
z <- build_tt(tab, "docx")
for (k in 1:5) {
  cat(
    "packaging",
    system.time(docx_save(z, file.path(dest, paste0("table", k, ".docx"))))[3],
    "\n"
  )
}
setwd(dest)
for (k in 1:3) {
  run <- function(cmd, args) {
    timing <- system.time(
      status <- system2(
        cmd,
        args,
        stdout = paste0(cmd, ".log"),
        stderr = paste0(cmd, ".log")
      )
    )
    stopifnot(status == 0)
    cat(cmd, timing[3], "\n")
  }
  run("pdflatex", c("-halt-on-error", "-interaction=nonstopmode", "table.tex"))
  run("typst", c("compile", "table.typ", "typst.pdf"))
}
