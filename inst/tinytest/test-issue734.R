source("helpers.R")

# A replacement stylesheet may provide neither the pseudo-elements nor
# the default border color. Test the scoped CSS emitted with the table.
tab <- tt(data.frame(x = 1:3)) |>
  style_tt(i = 2, line = "tblr", line_type = "dashed") |>
  style_tt(i = 1, line = "b", line_type = "dotted", line_color = "red")

for (x in list(theme_html(tab, css_rule = ""), theme_revealjs(tab))) {
  html <- save_tt(x, "html")
  for (pseudo in c("before", "after")) {
    expect_true(grepl(paste0("::", pseudo, ' { content: ""; position: absolute;'), html, fixed = TRUE))
  }
  for (side in c("top", "bottom", "left", "right")) {
    expect_true(grepl(sprintf("var(--line-color-%s, currentColor)", side), html, fixed = TRUE))
  }
  expect_true(grepl("--line-type-bottom: dotted", html, fixed = TRUE))
  expect_true(grepl("--line-color-bottom: #ff0000", tolower(html), fixed = TRUE))
}
