# Updated by make assets-update. The commit must contain the entire bundle.
asset_sha <- "d3f5e324b89323bdacfb3f02ac46bdd66a3ec3c9"

asset_url <- function(file) {
  sprintf(
    "https://cdn.jsdelivr.net/gh/vincentarelbundock/tinytable@%s/inst/assets/%s",
    asset_sha, file
  )
}

asset_path <- function(file) {
  system.file("assets", file, package = "tinytable", mustWork = TRUE)
}

asset_text <- function(file) {
  paste(readLines(asset_path(file), warn = FALSE), collapse = "\n")
}

html_asset_script <- function(portable) {
  if (isTRUE(portable)) {
    paste0("<script>\n", asset_text("tinytable.js"), "\n</script>")
  } else {
    sprintf('<script src="%s"></script>', asset_url("tinytable.js"))
  }
}
