# Run with Rscript --vanilla, loading exactly the selected installation.
args <- commandArgs(TRUE)
library(tinytable, lib.loc = args[1])
out <- args[2]
dir.create(out, recursive = TRUE)
pick <- function(x) x[sample.int(length(x), 1)]
make <- function(s) {
  set.seed(s)
  n <- sample(4:10, 1)
  m <- sample(3:7, 1)
  x <- as.data.frame(matrix(
    sample(
      c("A", "B", "é", "東", "long words", NA, "α", "7", "-2.31"),
      m * n,
      TRUE
    ),
    n
  ))
  # Generate every rule before calling package code. Older builds can consume RNG.
  rules <- lapply(seq_len(6), function(k) {
    a <- list()
    if (runif(1) < .8) {
      a$i <- sample(0:n, sample(1:n, 1))
    }
    if (runif(1) < .8) {
      a$j <- sample(1:m, sample(1:m, 1))
    }
    a[[pick(c(
      'bold',
      'italic',
      'monospace',
      'underline',
      'strikeout'
    ))]] <- pick(c(TRUE, FALSE))
    if (runif(1) < .55) {
      a$background <- pick(c("pink", "gray90", "#ffffff"))
    }
    if (runif(1) < .5) {
      a$color <- pick(c("red", "navy", "black"))
    }
    if (runif(1) < .3) {
      a$align <- pick(c('l', 'c', 'r'))
    }
    if (runif(1) < .5) {
      a$line <- pick(c('t', 'br', 'l', 'tblr'))
      a$line_type <- pick(c('dashed', 'solid', 'dotted'))
      a$line_color <- pick(c("red", "navy"))
    }
    if (runif(1) < .3) {
      a$fontsize <- pick(c(.8, 1.2))
    }
    a
  })
  z <- tt(
    x,
    caption = if (s %% 5 == 0) "Caption α",
    notes = if (s %% 7 == 0) "Note 1",
    width = if (s %% 8 == 0) rep(1 / m, m)
  )
  if (s %% 3 == 0) {
    z <- group_tt(z, j = list("Header" = 1:2))
  }
  if (s %% 11 == 0) {
    z <- group_tt(z, j = list("Outer" = 1:m))
  }
  if (s %% 4 == 0) {
    z <- group_tt(z, i = list("Group" = 3))
  }
  if (s %% 2 == 0) {
    z <- style_tt(
      z,
      i = 1,
      j = 1,
      colspan = 2,
      rowspan = if (s %% 6 == 0) 2 else NULL
    )
  }
  if (s %% 13 == 0) {
    z <- style_tt(z, i = n - 1, j = m, rowspan = 2)
  }
  for (rule in rules) {
    z <- do.call(style_tt, c(list(x = z), rule))
  }
  if (s %% 9 == 0) {
    z <- theme_html(z, engine = "bootstrap", portable = TRUE)
  }
  z
}

# Use public functions to exercise the installed version, including old releases.
cases <- list(
  plain = function() tt(head(iris)),
  spans = function() {
    tt(head(mtcars[, 1:5]), caption = "Caption", notes = "Footer") |>
      group_tt(j = list("Top" = 1:3)) |>
      group_tt(i = list("First" = 3)) |>
      style_tt(i = 1, j = 1, rowspan = 2, colspan = 2, background = "pink") |>
      style_tt(i = 2, j = 2, bold = TRUE, line = "br")
  },
  portable = function() theme_html(cases$spans(), portable = TRUE),
  striped = function() theme_striped(tt(head(iris)))
)

generate <- function(name, fun, formats) {
  for (fmt in formats) {
    path <- file.path(out, paste0(name, ".", fmt))
    log <- paste0(path, ".messages")
    record <- function(e) {
      cat(class(e)[1], conditionMessage(e), "\n", file = log, append = TRUE)
    }
    withCallingHandlers(
      tryCatch(
        {
          set.seed(719)
          z <- fun()
          if (fmt == "ansi") {
            z <- theme_markdown(z, ansi = TRUE)
          }
          if (fmt == "docx") {
            save_tt(z, path, overwrite = TRUE)
          } else {
            writeLines(save_tt(z, if (fmt == "ansi") "markdown" else fmt), path)
          }
        },
        error = record
      ),
      warning = function(w) {
        record(w)
        invokeRestart("muffleWarning")
      }
    )
  }
}
formats <- c("html", "markdown", "ansi", "latex", "typst", "docx")
for (name in names(cases)) {
  generate(name, cases[[name]], formats)
}
for (s in seq_len(as.integer(args[3]))) {
  generate(
    paste0("seed-", s),
    function() make(s),
    if (s <= 120) formats else "html"
  )
}
