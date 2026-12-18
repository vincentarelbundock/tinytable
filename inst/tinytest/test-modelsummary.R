source("helpers.R")
requiet("modelsummary")

# modelsummary Issue #711: stars and d-columns
training <- 'https://vincentarelbundock.github.io/Rdatasets/csv/Ecdat/Treatment.csv'
training <- read.csv(training, na.strings = "")
training <- transform(
  training,
  `Earnings Before` = re75 / 1000,
  `Earnings After` = re78 / 1000,
  Treatment = ifelse(treat == TRUE, 'Treatment', 'Control'),
  Married = ifelse(married == TRUE, 'Yes', 'No')
)
cols <- c(
  "Earnings Before",
  "Earnings After",
  "Treatment",
  "ethn",
  "age",
  "educ",
  "Married"
)
names <- c(
  "Earnings Before",
  "Earnings After",
  "Treatment",
  "Ethnicity",
  "Age",
  "Education",
  "Married"
)
training <- training[, cols]
training <- setNames(training, names)
tab <- datasummary_balance(
  ~Treatment,
  training,
  fmt = 3,
  dinm = FALSE,
  output = "data.frame"
)
# Supply a starred estimate explicitly. modelsummary only adds difference
# columns automatically when its optional estimatr dependency is installed.
tab$Difference <- rep_len(c("0.123***", "-0.42*", "1.1"), nrow(tab))
p <- tt(tab) |> style_tt(j = "Difference", align = "d") |> save_tt("latex")
expect_true(grepl("0.123***", p, fixed = TRUE))
expect_inherits(p, "character")
expect_true(grepl("table-format=-1.3,", p, fixed = TRUE))
