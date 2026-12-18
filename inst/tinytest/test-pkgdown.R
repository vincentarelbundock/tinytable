source("helpers.R")

if (requiet("pkgdown") && "pkgdown_print" %in% getNamespaceExports("pkgdown")) {
  # Issue #624: pkgdown must find the method even without attaching tinytable.
  method <- getS3method("pkgdown_print", "tinytable", envir = asNamespace("pkgdown"))
  expect_identical(method, pkgdown_print.tinytable)

  tab <- style_tt(tt(data.frame(x = "example")), i = 1, background = "#123456")
  expect_null(pkgdown::pkgdown_print(tab, visible = FALSE))
  for (x in list(tab, theme_html(tab, portable = TRUE))) {
    out <- pkgdown::pkgdown_print(x)
    expect_true(isTRUE(attr(out, "browsable_html")))
    expect_true(grepl("<table", out, fixed = TRUE))
    expect_true(grepl("#123456", out, fixed = TRUE))
    expect_false(grepl("<!DOCTYPE|<html|<head>|<body>|<title>|jsdelivr.*bootstrap", out))
  }
}
