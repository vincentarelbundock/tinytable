source("helpers.R")
options(tinytable_html_engine = "tabulator")
options(tinytable_tt_theme = theme_html)

# Basic tabulator table
dat <- head(iris)
tab <- tt(dat)
out <- save_tt(tab, "html")
expect_true(is.character(out))
expect_true(grepl("tabulator", out))
expect_true(grepl("Sepal.Length", out))

# Special characters in column names: field is sanitized to [A-Za-z0-9_],
# title keeps the original name (JSON-escaped)
special_dat <- data.frame(`hello\\?` = 1, check.names = FALSE)
tab <- tt(special_dat)
out <- save_tt(tab, "html")
expect_true(grepl('"field":"hello__"', out, fixed = TRUE))
expect_true(grepl('"title":"hello\\\\?"', out, fixed = TRUE))

# Transformed headers must still point to the original JSON data fields.
out <- tt(data.frame(mean_age = 42), colnames = toupper) |> save_tt("html")
expect_true(grepl('"title":"MEAN_AGE","field":"mean_age"', out, fixed = TRUE))
expect_true(grepl('"mean_age":42', out, fixed = TRUE))

# #730: display labels never identify data, formatting, alignment, or search types.
duplicates <- data.frame(est = 1.25, est = 2.75, flag = TRUE, check.names = FALSE)
for (labels in list(names(duplicates), rep("", 3), rep("Estimate", 3))) {
  out <- tt(duplicates, colnames = function(x) labels) |>
    format_tt(j = 2, digits = 4) |>
    style_tt(j = 2, align = "r") |>
    theme_html(engine = "tabulator", tabulator_search = "column") |>
    save_tt("html")
  expect_true(grepl('"est":1.25,"est_1":2.75', out, fixed = TRUE))
  expect_true(grepl('"field":"est".*"precision":2,.*"field":"est_1".*"precision":4,.*"hozAlign":"right"', out))
  expect_true(grepl('"field":"est_1".*"headerFilter":"number".*"field":"flag".*"headerFilter":"tickCross"', out))
  expect_equal(length(gregexpr('"field":', out, fixed = TRUE)[[1]]), 3L)
  expect_equal(length(gregexpr('"hozAlign":', out, fixed = TRUE)[[1]]), 1L)
}

empty <- data.frame(a = "x", column = "y", check.names = FALSE)
names(empty)[1] <- ""
out <- tt(empty) |> save_tt("html")
expect_true(grepl('"column":"x","column_1":"y"', out, fixed = TRUE))
expect_true(grepl('"title":"","field":"column"', out, fixed = TRUE))

# Hidden plot ranks share the field namespace with user data.
plots <- data.frame(`Trend Line` = "", rank_Trend_Line = 42, check.names = FALSE)
for (kind in c("line", "density", "histogram")) {
  values <- if (kind == "line") data.frame(x = 1:3, y = c(1, 3, 2)) else 1:10
  out <- tt(plots, colnames = toupper) |>
    plot_tt(j = 1, fun = kind, data = list(values)) |>
    save_tt("html")
  expect_true(grepl('"Trend_Line":[', out, fixed = TRUE))
  expect_true(grepl('"rank_Trend_Line":42,"rank_Trend_Line_1":', out, fixed = TRUE))
  expect_true(grepl('"rankField":"rank_Trend_Line_1"', out, fixed = TRUE))
}

# Data with multiple types
dat <- data.frame(
  city = c("Montréal", "Toronto", "Vancouver"),
  salary = c(14002.22, 201399.11, 80188.38),
  random = c(1.43402, 201.399, 0.134588),
  date = as.Date(sample(1:1000, 3), origin = "1970-01-01"),
  best = c(TRUE, FALSE, FALSE)
)

tab <- tt(dat)
out <- save_tt(tab, "html")
expect_true(is.character(out))
expect_true(grepl("Montréal", out))
expect_true(grepl("true", out, ignore.case = TRUE))

# Pagination and filtering
tab <- tt(iris) |> theme_html(
  tabulator_pagination = c(5, 10, 50),
  tabulator_search = "top"
)
out <- save_tt(tab, "html")
expect_true(grepl("pagination", out))
expect_true(grepl("search", out))
expect_true(grepl("paginationSize.*5", out))

# Format numeric columns
tab <- tt(dat) |>
  format_tt(j = "salary", digits = 2, num_mark_big = ",") |>
  format_tt(j = "random", digits = 4)
out <- save_tt(tab, "html")
expect_true(grepl("decimal", out))
expect_true(grepl("salary.*decimal", out))

# Format date columns
tab <- tt(dat) |> format_tt(j = "date", date = "M/d/yyyy")
out <- save_tt(tab, "html")
expect_true(grepl("M/d/yyyy", out))
expect_true(grepl("datetime", out))

# Simple data table for remaining tests
simple_dat <- data.frame(
  name = c("Alice", "Bob", "Charlie"),
  value = c(100, 200, 300)
)

tab <- tt(simple_dat)
out <- save_tt(tab, "html")
expect_true(grepl("Alice", out))

# Style alignment
tab <- tt(simple_dat) |> style_tt(align = "r")
out <- save_tt(tab, "html")
expect_true(grepl("right", out))

# Custom CSS rules
css_rule <- "
$TINYTABLE_ID .tabulator-header .tabulator-col {
  background-color: black;
  color: white;
}
"
tab <- tt(simple_dat) |> theme_html(tabulator_css_rule = css_rule)
out <- save_tt(tab, "html")
expect_true(grepl("background-color.*black", out))
expect_true(grepl("color.*white", out))

# Custom columns
dat_custom <- data.frame(
  city = c("Toronto", "Montreal", "Vancouver"),
  salary = c(75000, 68000, 82000),
  best = c(FALSE, TRUE, FALSE)
)

custom_columns <- '[
  {
    "title": "City",
    "field": "city"
  },
  {
    "title": "Best city",
    "field": "best",
    "formatter": "tickCross"
  },
  {
    "title": "Salary",
    "field": "salary",
    "formatter": "money",
    "formatterParams": {"precision": 0, "symbol": "$"}
  }
]'

tab <- tt(dat_custom) |> theme_html(tabulator_columns = custom_columns)
out <- save_tt(tab, "html")
expect_true(grepl("tickCross", out))
expect_true(grepl("money", out))
expect_true(grepl("Best city", out))

# Custom options
opts <- "
  layout: 'fitColumns',
  height: '200px'
"

tab <- tt(dat_custom) |> theme_html(tabulator_options = opts)
out <- save_tt(tab, "html")
expect_true(grepl("fitColumns", out))
expect_true(grepl("200px", out))

# Single styled cell builds without error and emits the color
tab <- tt(mtcars[1:3, 1:2]) |>
  theme_html(engine = "tabulator") |>
  style_tt(i = 2, j = 1, color = "red")
out <- save_tt(tab, "html")
expect_true(grepl("color: #FF0000", out, fixed = TRUE))

# Reset global option
options(tinytable_html_engine = NULL)

# Synthetic rows must not undo character formatting or HTML escaping.
tab <- tt(data.frame(a = "</script>"), engine = "tabulator", escape = TRUE) |>
  group_tt(i = list(G = 1))
expect_warning(save_tt(tab, "html"), "omits row groups")
out <- suppressWarnings(save_tt(tab, "html"))
expect_true(grepl('"a":"&lt;/script&gt;"', out, fixed = TRUE))
tab <- tt(data.frame(a = "private"), engine = "tabulator") |>
  format_tt(fn = function(v) rep("hidden", length(v))) |>
  group_tt(i = list(G = 1))
expect_false(grepl("private", suppressWarnings(save_tt(tab, "html")), fixed = TRUE))

# Template fragments in user data are literal, including during column search.
v <- c("columns: [example]", "$tinytable_TABULATOR_COLUMNS", "$tinytable_SCRIPT")
out <- tt(data.frame(a = v)) |>
  theme_html(engine = "tabulator", tabulator_search = "column") |> save_tt("html")
for (item in v) expect_true(grepl(paste0('"a":"', item, '"'), out, fixed = TRUE))
expect_true(grepl('"headerFilter":"input"', out, fixed = TRUE))
expect_identical(df_to_json(data.frame(x = "</script>\001")), '[{"x":"\\u003c/script>\\u0001"}]')

x <- tt(data.frame(a = c(100, 200)), engine = "tabulator")
out <- format_tt(x, i = 1, digits = 3, output = "latex") |> save_tt("html")
expect_false(grepl('"precision":3', out, fixed = TRUE))
expect_error(save_tt(style_tt(x, i = 1, align = "r"), "html"), "row-specific")
out <- plot_tt(x, j = 1, fun = "bar", data = list(5, 9)) |> save_tt("html")
expect_true(grepl('"a":5,"rank_a":5', out, fixed = TRUE))
expect_true(grepl('"a":9,"rank_a":9', out, fixed = TRUE))
out <- style_tt(x, i = 1, j = 1, bold = TRUE, smallcap = TRUE) |>
  style_tt(i = 2, j = 1, bold = TRUE) |> save_tt("html")
expect_true(grepl("font-weight: bold; font-variant: small-caps", out, fixed = TRUE))
expect_true(grepl("font-weight: bold }", out, fixed = TRUE))

# A raw array must originate in a plot, never in ordinary bracketed text.
x <- tt(data.frame(a = c("", "[text]")), engine = "tabulator")
out <- plot_tt(x, i = 1, j = 1, fun = "line", data = list(c(1.5, NA))) |> save_tt("html")
expect_true(grepl('"a":[1.5,null]', out, fixed = TRUE))
expect_true(grepl('"a":"[text]"', out, fixed = TRUE))
