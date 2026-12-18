# Run against the installed package. Only the generated pages are sent to browsers.
library(tinytable)
out <- commandArgs(trailingOnly = TRUE)[1]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
writeLines(get("asset_sha", asNamespace("tinytable")), file.path(out, "revision"))

x <- tt(data.frame(Label = c("North", "", "South"), Value = 1:3)) |>
  theme_striped() |>
  style_tt(i = 0, j = 1, color = "red") |>
  style_tt(i = 1, j = 1, rowspan = 2, color = "white", background = "#123456", bold = TRUE) |>
  style_tt(i = 3, j = 2, line = "b", line_width = 0.15, line_color = "#2255bb")
save_tt(x, file.path(out, "linked.html"), overwrite = TRUE)
save_tt(theme_html(x, portable = TRUE), file.path(out, "portable.html"), overwrite = TRUE)

save_tt(theme_html(x, engine = "bootstrap", portable = TRUE), file.path(out, "bootstrap.html"), overwrite = TRUE)
grid <- tt(data.frame(Active = c(TRUE, FALSE), Date = as.Date(c("2025-01-02", "2025-01-03"))))
save_tt(theme_html(grid, engine = "tabulator", portable = TRUE), file.path(out, "tabulator.html"), overwrite = TRUE)

# Exercise two fragments in a real Quarto document without requiring knitr.
options(knitr.in.progress = TRUE)
for (theme in c("flatly", "darkly")) {
  writeLines(c(
    "---", "format:", "  html:", paste("    theme:", theme), "---", "",
    "Host text", "",
    "```{=html}", save_tt(x, "html"), "```", "",
    "```{=html}", save_tt(tt(data.frame(Other = "Second table")), "html"), "```"
  ), file.path(out, paste0(theme, ".qmd")))
}

# Exercise Quarto's live theme switch and the variant-only class shortcut.
variant <- tt(data.frame(Name = "Default", Value = "Orange")) |>
  theme_html(class = "tinytable-striped") |>
  style_tt(i = 1, j = 2, color = "orange")
writeLines(c(
  "---", "format:", "  html:", "    theme:", "      light: flatly", "      dark: darkly", "---", "",
  "```{=html}", save_tt(x, "html"), "```", "",
  "```{=html}", save_tt(variant, "html"), "```"
), file.path(out, "toggle.qmd"))
