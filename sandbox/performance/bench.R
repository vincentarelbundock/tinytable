# Run from the checkout being measured. Arguments: output directory, repetitions, regex
pkgload::load_all(quiet = TRUE)
args <- commandArgs(TRUE)
dest <- args[1]
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
reps <- as.integer(args[2])
pattern <- if (length(args) > 2) args[3] else "."
measure <- function(name, fn, batch = 1L) {
  if (!grepl(pattern, name)) {
    return()
  }
  invisible(fn())
  invisible(fn())
  gc()
  for (k in seq_len(reps)) {
    start <- proc.time()[3]
    for (b in seq_len(batch)) {
      ans <- fn()
    }
    ms <- (proc.time()[3] - start) * 1000 / batch
    cat(name, ms, file = file.path(dest, "times"), sep = " ", append = TRUE)
    cat("\n", file = file.path(dest, "times"), append = TRUE)
  }
  if (is.character(ans) && length(ans) == 1L) {
    writeLines(ans, file.path(dest, paste0(name, ".html")))
  }
  if (inherits(ans, "tinytable")) {
    writeLines(ans@table_string, file.path(dest, paste0(name, ".txt")))
  }
  message(name)
}
fixture <- function(n, type, m = 10) {
  d <- as.data.frame(matrix(seq_len(n * m), n))
  z <- tt(d)
  if (type == "sparse") {
    return(style_tt(
      z,
      i = seq(1, n, length.out = min(n, 100)) %/% 1,
      j = 1,
      bold = TRUE
    ))
  }
  if (type == "plain") {
    return(z)
  }
  if (type == "merged") {
    return(
      z |>
        group_tt(i = list("Group" = 5)) |>
        group_tt(j = list("Top" = 1:3)) |>
        group_tt(j = list("More" = 2:4)) |>
        style_tt(
          i = 1,
          j = 1,
          rowspan = 2,
          colspan = 2,
          color = "blue",
          line = "tb"
        ) |>
        style_tt(i = 2, j = 2, color = "red", bold = TRUE, line = "r") |>
        style_tt(i = 3, j = 3, colspan = 2, background = "pink")
    )
  }
  z <- style_tt(z, bold = TRUE, background = "#ffcccc")
  if (type == "mixed") {
    z <- style_tt(z, i = seq(1, n, 2), j = 1:5, italic = TRUE)
  }
  z
}
for (n in c(10, 100, 1000, 2000, 5000)) {
  for (type in if (n > 2000) {
    "dense"
  } else {
    c("plain", "sparse", "merged", "dense", "mixed")
  }) {
    key <- paste(n, type, sep = "-")
    m <- if (n == 10) 5 else 10
    z <- fixture(n, type, m)
    measure(paste0("construct-", key), function() fixture(n, type, m), 5)
    for (fmt in if (n == 1000) {
      c("html", "markdown", "latex", "typst", "docx")
    } else {
      "html"
    }) {
      measure(
        paste0(fmt, "-", key),
        function() build_tt(z, fmt),
        if (n < 100) 5 else 1
      )
    }
    for (portable in c(TRUE, FALSE)) {
      nm <- paste0(if (portable) "page-" else "linked-", key)
      measure(nm, function() {
        save_tt(theme_html(fixture(n, type, m), portable = portable), "html")
      })
    }
  }
}
for (n in c(10000, 20000)) {
  rect <- expand.grid(i = seq_len(n / 10), j = 1:10)
  for (k in STYLE_PROPS) {
    rect[[k]] <- NA
  }
  settings <- rect
  settings$bold <- rep(c(TRUE, FALSE), n / 2)
  settings$color <- sprintf("#%06x", seq_len(n))
  settings$line <- NA_character_
  measure(
    paste0("resolver-", n),
    function() resolve_styles_batch(rect, settings),
    as.integer(Sys.getenv("RESOLVER_BATCH", "1"))
  )
}
for (k in c(1, 100, 10000)) {
  z <- style_tt(
    fixture(1000, "plain"),
    i = 1:1000,
    j = 1:10,
    fontsize = rep(1 + seq_len(k) / 10000, 10000 / k)
  )
  measure(paste0("sizes-", k), function() build_tt(z, "typst"))
}
for (k in c(1, 10, 100, 1000)) {
  queue <- function() {
    z <- fixture(1000, "plain")
    for (r in seq_len(k)) {
      z <- style_tt(z, i = r, j = 1, bold = TRUE)
    }
    z
  }
  if (
    !grepl(pattern, paste0("queue-", k)) && !grepl(pattern, paste0("calls-", k))
  ) {
    next
  }
  measure(paste0("queue-", k), queue)
  z <- queue()
  measure(paste0("calls-", k), function() build_tt(z, "typst"))
  measure(paste0("calls-html-", k), function() build_tt(z, "html"))
}
if (grepl(pattern, "vector")) {
  z <- style_tt(fixture(1000, "plain"), i = 1:1000, j = 1, bold = TRUE)
  measure("vector", function() build_tt(z, "typst"))
}

invisible(measure(
  "format-vector",
  function() format_vector(seq_len(10000), digits = 2),
  1
))
