tabulator_stylesheet <- function(theme, portable) {
  themes <- c(
    "simple", "midnight", "modern", "site", "site_dark",
    "bootstrap3", "bootstrap4", "bootstrap5", "semanticui", "bulma", "materialize"
  )
  base <- html_dependency("tabulator.min.css", portable)
  if (theme == "tabulator") return(base)

  if (startsWith(theme, "http")) {
    extra <- sprintf('<link href="%s" rel="stylesheet">', theme)
  } else if (theme %in% themes) {
    extra <- html_dependency(paste0("tabulator_", theme, ".min.css"), portable)
  } else {
    if (!theme %in% c("", "default", "tinytable")) {
      warning("Invalid theme '", theme, "'. Using the default tinytable theme.", call. = FALSE)
    }
    file <- "tabulator_tinytable.min.css"
    extra <- if (isTRUE(portable)) {
      paste0("<style>\n", asset_text(file), "\n</style>")
    } else {
      sprintf('<link href="%s" rel="stylesheet">', asset_url(file))
    }
  }
  paste(base, extra, sep = "\n")
}
