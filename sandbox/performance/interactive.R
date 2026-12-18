# Run from each checkout with Rscript sandbox/performance/interactive.R
# Measure HTML generation for a Quarto fragment, excluding file I/O.
pkgload::load_all(quiet = TRUE)
options(knitr.in.progress = TRUE)
set.seed(1729)
n <- 10000L
cases <- list(
  small = head(iris, 100),
  medium = iris[rep_len(1:150, 1000), ],
  repeated = iris[rep_len(1:150, n), ],
  unique = data.frame(
    id = sprintf("record-%08x", sample.int(1e8, n)),
    a = runif(n), b = rnorm(n), c = runif(n), d = rnorm(n)
  ),
  categories = data.frame(
    id = seq_len(n), a = sample(state.name, n, TRUE),
    b = sample(month.name, n, TRUE), c = sample(letters, n, TRUE),
    d = sample(1:8, n, TRUE)
  )
)
render <- function(d) save_tt(interactive_tt(tt(d), pagination = 10), "html")
invisible(render(iris))
invisible(render(cases$repeated))
times <- matrix(0, 7, length(cases), dimnames = list(NULL, names(cases)))
bytes <- numeric(length(cases))
names(bytes) <- names(cases)
assets <- file.size(file.path("inst/assets", c("tinytable.js", "tinytable.css")))
for (i in seq_len(nrow(times))) {
  for (key in sample(names(cases))) {
    d <- cases[[key]]
    gc()
    start <- proc.time()[3]
    html <- render(d)
    times[i, key] <- (proc.time()[3] - start) * 1000
    bytes[key] <- nchar(html, type = "bytes") + sum(assets)
  }
}
print(data.frame(
  rows = vapply(cases, nrow, integer(1)),
  median_ms = apply(times, 2, median),
  total_kB = round(bytes / 1000, 1)
))
