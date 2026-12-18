# Maintainer check, run from the repository root. Never run during R CMD check.
source("R/assets.R")
args <- commandArgs(trailingOnly = TRUE)
update <- identical(args, "update")
ref <- Sys.getenv("ASSET_REF", "origin/main")
if (update) {
  asset_sha <- system2("git", c("log", "-1", "--format=%H", shQuote(ref), "--", "inst/assets"), stdout = TRUE)
}
if (length(asset_sha) != 1L || !grepl("^[0-9a-f]{40}$", asset_sha)) {
  stop("Expected a full Git commit for inst/assets. Fetch origin/main first.")
}
if (system2("git", c("merge-base", "--is-ancestor", asset_sha, shQuote(ref))) != 0L) {
  stop("Asset commit is not in ", ref, ". Fetch the branch or run make assets-update.")
}

files <- c("tinytable.css", "tinytable_dark.css", "tinytable.js", "tabulator_tinytable.min.css")
bytes <- function(path) readBin(path, "raw", n = file.size(path))
for (file in files) {
  local <- file.path("inst", "assets", file)
  remote <- tempfile()
  status <- system2("curl", c(
    "-fsSL", "--max-time", "30", "--retry", "2",
    "-o", shQuote(remote), shQuote(asset_url(file))
  ))
  if (status != 0L || !identical(bytes(local), bytes(remote))) {
    stop("Local asset differs from the CDN or could not be retrieved: ", asset_url(file))
  }
  message("Verified ", asset_url(file))
}

# Write only after every CDN response matches the local bundle.
if (update) {
  path <- "R/assets.R"
  code <- readLines(path)
  pin <- grep("^asset_sha <- ", code)
  stopifnot(length(pin) == 1L)
  code[pin] <- sprintf('asset_sha <- "%s"', asset_sha)
  writeLines(code, path)
}
