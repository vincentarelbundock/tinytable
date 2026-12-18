usepackage_latex <- function(name, options = NULL, extra_lines = NULL) {
  assert_dependency("rmarkdown")
  invisible(
    knitr::knit_meta_add(
      list(rmarkdown::latex_dependency(name, options, extra_lines))
    )
  )
}

sanity_align <- function(align, i) {
  if (any(grepl("d", align)) && !is.null(i)) {
    msg <- "d column alignment can only be applied to entire columns. `i` must be `NULL`."
    stop(msg, call. = FALSE)
  }
}

sanitize_output <- function(x, output) {
  if (is.null(x)) {
    stop("'x' cannot be NULL", call. = FALSE)
  }
  if (is.null(output)) {
    return(x)
  }
  
  assert_choice(
    output,
    choice = c(
      "latex",
      "html",
      "typst",
      "docx",
      "dataframe",
      "markdown",
      "knitr",
      "raster"
    )
  )
  
  x@output <- output
  return(x)
}


insert_latex_preamble <- function(x) {
  if (isTRUE(check_dependency("knitr"))) {
    pandoc_to <- knitr::pandoc_to()
    if (isTRUE(pandoc_to %in% c("latex", "beamer"))) {
      if (isTRUE(x@latex_preamble)) {
        usepackage_latex("float")
        usepackage_latex(
          "tabularray",
          extra_lines = c(
            "\\usepackage[normalem]{ulem}",
            "\\usepackage{graphicx}",
            "\\usepackage{rotating}",
            "\\UseTblrLibrary{siunitx}",
            "\\NewTableCommand{\\tinytableDefineColor}[3]{\\definecolor{#1}{#2}{#3}}",
            "\\newcommand{\\tinytableTabularrayUnderline}[1]{\\underline{#1}}",
            "\\newcommand{\\tinytableTabularrayStrikeout}[1]{\\sout{#1}}"
          )
        )
      }
    }
  }
}


infer_output <- function(x) {
  output <- x@output

  insert_latex_preamble(x)
  
  # If output is already set to a specific format, respect it
  if (!is.null(output) && !identical(output, "tinytable")) {
    return(output)
  } else {
    # Only do inference when output is NULL or "tinytable"
    has_viewer <- interactive() && !is.null(getOption("viewer"))
    out <- if (has_viewer) "html" else "markdown"
  }

  # Environmental overrides only apply when we're doing inference (not explicit output)
  if (!is.null(getOption("calepin", default = NULL))) {
    return("typst")
  }

  if (isTRUE(check_dependency("litedown"))) {
    fmt <- tryCatch(litedown::get_context("format"), error = function(e) NULL)
    if (identical(fmt, "latex")) {
      return("latex")
    } else if (identical(fmt, "markdown")) {
      return("markdown")
    } else if (identical(fmt, "commonmark")) {
      return("markdown")
    } else if (identical(fmt, "html")) {
      return("html")
    }
  }

  if (isTRUE(check_dependency("knitr"))) {

    pandoc_to <- knitr::pandoc_to()
    if (isTRUE(pandoc_to %in% c("latex", "beamer"))) {
      out <- "latex"
    } else if (isTRUE(pandoc_to %in% c("html", "revealjs"))) {
      out <- "html"
    } else if (isTRUE(pandoc_to == "typst")) {
      out <- "typst"
    } else if (isTRUE(pandoc_to == "docx")) {
      out <- "docx"
    } else if (!is.null(pandoc_to)) {
      out <- "markdown"
    }
  }
  
  return(out)
}

#' check if dependency is installed
#'
#' @noRd
check_dependency <- function(library_name) {
  flag <- requireNamespace(library_name, quietly = TRUE)
  if (isFALSE(flag)) {
    msg <- sprintf("Please install the `%s` package.", library_name)
    return(msg)
  } else {
    return(TRUE)
  }
}

assert_dependency <- function(library_name) {
  flag <- check_dependency(library_name)
  if (!isTRUE(flag)) {
    stop(flag, call. = FALSE)
  }
  return(invisible())
}

# shared core for assert_choice() and assert_subset()
assert_membership <- function(x, choice, all, null.ok, name, template) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(TRUE)
  }
  ok <- if (isTRUE(all)) {
    is.character(x) && length(x) >= 1 && all(x %in% choice)
  } else {
    is.character(x) && length(x) == 1 && x %in% choice
  }
  if (ok) {
    return(TRUE)
  }
  msg <- sprintf(template, name, paste(choice, collapse = ", "))
  stop(msg, call. = FALSE)
}

assert_choice <- function(
  x,
  choice,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  assert_membership(
    x,
    choice,
    all = FALSE,
    null.ok = null.ok,
    name = name,
    template = "`%s` must be one of: %s"
  )
}


assert_subset <- function(
  x,
  choice,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  assert_membership(
    x,
    choice,
    all = TRUE,
    null.ok = null.ok,
    name = name,
    template = "`%s` must be a subset of: %s"
  )
}

check_string <- function(x, null.ok = FALSE) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(invisible(TRUE))
  }
  if (is.character(x) && length(x) == 1 && !is.na(x)) {
    return(invisible(TRUE))
  }
  return(FALSE)
}

assert_string <- function(
  x,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")) {
  if (!isTRUE(check_string(x, null.ok = null.ok))) {
    msg <- sprintf("`%s` must be a string.", name)
    stop(msg, call. = FALSE)
  }
}

check_flag <- function(x, null.ok = FALSE) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(TRUE)
  }
  if (is.logical(x) && length(x) == 1 && !is.na(x)) {
    return(TRUE)
  }
  return(FALSE)
}

assert_flag <- function(
  x,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  msg <- sprintf("`%s` must be a logical flag.", name)
  if (!isTRUE(check_flag(x, null.ok = null.ok))) {
    stop(msg, call. = FALSE)
  }
}

check_function <- function(x, null.ok = FALSE) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(TRUE)
  }
  if (is.function(x)) {
    return(TRUE)
  }
  return(FALSE)
}

assert_length <- function(
  x,
  len = 1,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(invisible(TRUE))
  }
  msg <- sprintf(
    "`%s` must be one of these lengths: %s",
    name,
    paste(unique(len), collapse = ", ")
  )
  if (!length(x) %in% len) {
    stop(msg, call. = FALSE)
  }
}

assert_logical <- function(
  x,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(invisible(TRUE))
  }
  msg <- sprintf("`%s` must be a logical vector", name)
  if (!is.logical(x)) stop(msg, call. = FALSE)
}

# shared core for check_numeric() and check_integerish()
# NA policy: NA values are tolerated; bounds and integer checks ignore them
# (na.rm = TRUE) instead of crashing with "missing value where TRUE/FALSE
# needed". Indices are rejected explicitly in sanitize_i()/sanitize_j().
check_numeric_core <- function(x, len, lower, upper, null.ok, integerish) {
  if (is.null(x)) {
    return(isTRUE(null.ok))
  }
  if (!is.numeric(x)) {
    return(FALSE)
  }
  if (integerish) {
    x <- stats::na.omit(x)
  }
  if (!is.null(len) && length(x) != len) {
    return(FALSE)
  }
  if (!is.null(lower) && isTRUE(any(x < lower, na.rm = TRUE))) {
    return(FALSE)
  }
  if (!is.null(upper) && isTRUE(any(x > upper, na.rm = TRUE))) {
    return(FALSE)
  }
  if (
    integerish &&
      isTRUE(any(abs(x - round(x)) > (.Machine$double.eps)^0.5, na.rm = TRUE))
  ) {
    return(FALSE)
  }
  return(TRUE)
}

check_integerish <- function(
  x,
  len = NULL,
  lower = NULL,
  upper = NULL,
  null.ok = TRUE
) {
  check_numeric_core(
    x,
    len = len,
    lower = lower,
    upper = upper,
    null.ok = null.ok,
    integerish = TRUE
  )
}

check_numeric <- function(
  x,
  len = NULL,
  lower = NULL,
  upper = NULL,
  null.ok = TRUE
) {
  check_numeric_core(
    x,
    len = len,
    lower = lower,
    upper = upper,
    null.ok = null.ok,
    integerish = FALSE
  )
}

# shared core for assert_numeric() and assert_integerish()
# builds the failure message in a single pass (each condition evaluated once)
assert_numeric_core <- function(x, len, lower, upper, null.ok, integerish, name) {
  what <- if (integerish) "integer-ish" else "numeric"
  if (is.null(x)) {
    if (isTRUE(null.ok)) {
      return(invisible())
    }
    if (integerish) {
      stop(sprintf("%s should not be NULL.", name), call. = FALSE)
    }
    stop(sprintf("`%s` must be %s", name, what), call. = FALSE)
  }
  msg <- sprintf("`%s` must be %s", name, what)
  if (!is.numeric(x)) {
    if (integerish) {
      msg <- paste0(msg, "; it is not numeric")
    }
    stop(msg, call. = FALSE)
  }
  xcheck <- if (integerish) stats::na.omit(x) else x
  problems <- character()
  if (!is.null(len) && length(xcheck) != len) {
    problems <- c(problems, sprintf("; its length must be %s", len))
  }
  if (!is.null(lower) && isTRUE(any(x < lower, na.rm = TRUE))) {
    problems <- c(
      problems,
      sprintf("; all values must be greater than or equal to %s", lower)
    )
  }
  if (!is.null(upper) && isTRUE(any(x > upper, na.rm = TRUE))) {
    problems <- c(
      problems,
      sprintf("; all values must be less than or equal to %s", upper)
    )
  }
  if (
    integerish &&
      isTRUE(any(abs(x - round(x)) > (.Machine$double.eps)^0.5, na.rm = TRUE))
  ) {
    problems <- c(problems, "; all values must be close to integers")
  }
  if (length(problems) > 0) {
    stop(paste0(msg, paste(problems, collapse = "")), call. = FALSE)
  }
  return(invisible())
}

assert_integerish <- function(
  x,
  len = NULL,
  lower = NULL,
  upper = NULL,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  assert_numeric_core(
    x,
    len = len,
    lower = lower,
    upper = upper,
    null.ok = null.ok,
    integerish = TRUE,
    name = name
  )
}

assert_numeric <- function(
  x,
  len = NULL,
  lower = NULL,
  upper = NULL,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  assert_numeric_core(
    x,
    len = len,
    lower = lower,
    upper = upper,
    null.ok = null.ok,
    integerish = FALSE,
    name = name
  )
}

assert_data_frame <- function(
  x,
  min_rows = 0,
  min_cols = 0,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  msg <- sprintf("`%s` must be a data.frame.", name)
  if (!is.data.frame(x)) {
    stop(msg, call. = FALSE)
  }
  msg <- sprintf("Number of rows in `%s` must be at least `%s`", name, min_rows)
  if (nrow(x) < min_rows) {
    stop(msg, call. = FALSE)
  }
  msg <- sprintf(
    "Number of columns in `%s` must be at least `%s`",
    name,
    min_cols
  )
  if (ncol(x) < min_cols) stop(msg, call. = FALSE)
}

check_matrix <- function(
  x,
  min_rows = 0,
  min_cols = 0,
  null.ok = FALSE
) {
  if (is.null(x) && isTRUE(null.ok)) {
    return(TRUE)
  }
  if (!is.matrix(x)) {
    return(FALSE)
  }
  if (nrow(x) < min_rows) {
    return(FALSE)
  }
  if (ncol(x) < min_cols) {
    return(FALSE)
  }
  return(TRUE)
}

check_character <- function(
  x,
  len = NULL,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (isTRUE(null.ok) && is.null(x)) {
    return(TRUE)
  } else if (!is.character(x)) {
    msg <- sprintf("`%s` must be character.", name)
    return(msg)
  } else if (!is.null(len) && length(x) != len) {
    msg <- sprintf("`%s` must have length %s.", name, len)
    return(msg)
  }
  return(TRUE)
}

assert_character <- function(
  x,
  len = NULL,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  flag <- check_character(x, len = len, null.ok = null.ok, name = name)
  if (!isTRUE(flag)) {
    stop(flag, call. = FALSE)
  } else {
    return(invisible(TRUE))
  }
}

assert_list <- function(
  x,
  named = FALSE,
  len = NULL,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (isTRUE(null.ok) && is.null(x)) {
    return(invisible(TRUE))
  }
  if (!is.list(x)) {
    stop("Input is not a list.", call. = FALSE)
  }
  if (isTRUE(named)) {
    if (is.null(names(x))) {
      stop(sprintf("`%s` should be named list.", name), call. = FALSE)
    }
  }
  if (!is.null(len)) {
    if (length(x) != len) {
      stop(sprintf("`%s` must be of length %s.", name, len), call. = FALSE)
    }
  }
}

assert_function <- function(
  x,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (isTRUE(null.ok) && is.null(x)) {
    return(invisible(TRUE))
  }
  if (!is.function(x)) {
    msg <- sprintf("`%s` must be a function.", name)
    stop(msg, call. = FALSE)
  }
}

check_atomic_vector <- function(
  x,
  null.ok = FALSE,
  name = paste(deparse(substitute(x)), collapse = " ")
) {
  if (isTRUE(null.ok) && is.null(x)) {
    return(invisible(TRUE))
  }
  # doesn't work on glue::glue() output
  # flag <- is.atomic(x) && is.vector(x) && !is.list(x)
  flag <- is.atomic(x) && is.null(dim(x)) && length(x) > 0 && !is.list(x)
  if (flag) {
    out <- TRUE
  } else if (is.factor(x) && is.null(dim(x))) {
    out <- TRUE
  } else {
    out <- sprintf("`%s` must be an atomic vector.", name)
  }
  return(out)
}

assert_atomic_vector <- function(x, 
                                 null.ok = FALSE, 
                                 name = paste(deparse(substitute(x)), collapse = " ")) {
  flag <- check_atomic_vector(x, null.ok = null.ok, name = name)
  if (!isTRUE(flag)) {
    stop(flag, call. = FALSE)
  } else {
    return(invisible(TRUE))
  }
}

assert_class <- function(x, classname) {
  if (!inherits(x, classname)) {
    msg <- sprintf("`x` must be of class `%s`.", classname)
    stop(msg, call. = FALSE)
  }
}

sanitize_notes <- function(notes) {
  if (is.character(notes) && length(notes) > 0) {
    notes <- as.list(notes)
  }
  assert_list(notes, null.ok = TRUE)
  for (idx in seq_along(notes)) {
    n <- notes[[idx]]
    bad <- FALSE
    if (is.list(n)) {
      if (is.null(names(notes)[idx])) {
        bad <- TRUE
      }
      if (!all(c("i", "j", "text") %in% names(n))) {
        bad <- TRUE
      }
    } else if (!is.character(n) || length(n) != 1) {
      bad <- TRUE
    }
    if (isTRUE(bad)) {
      stop(
        "`notes` includes invalid elements. Please refer to the documentation for details.",
        call. = FALSE
      )
    }
  }
  return(notes)
}

sanitize_replace <- function(replace) {
  if (isTRUE(replace)) {
    # only target real NA/NaN values: format_vector_replace() also matches
    # against the original (pre-formatting) data, so formatted missing values
    # are caught without blanking literal "NA"/"NaN" strings (e.g. the
    # country code "NA" for Namibia)
    replace <- list(" " = c(NA, NaN))
  } else if (isFALSE(replace)) {
    replace <- list(NULL)
  } else if (isTRUE(check_string(replace))) {
    if (identical(replace, "")) {
      replace <- " "
    }
    replace <- stats::setNames(list(NA, NaN), c(replace, replace))
  } else if (!is.list(replace) || is.null(names(replace))) {
    stop(
      "`replace` should be TRUE/FALSE, a single string, or a named list.",
      call. = FALSE
    )
  }
  return(replace)
}

sanity_num_mark <- function(digits, num_mark_big, num_mark_dec) {
  # commented out because doesn't work with french decimals
  if (identical(getOption("OutDec"), ".")) {
    if (is.null(digits)) {
      if (num_mark_big != "") {
        stop("`num_mark_big` requires a `digits` value.", call. = FALSE)
      }
      if (num_mark_dec != ".") {
        stop("`num_mark_dec` requires a `digits` value.", call. = FALSE)
      }
    }
  }
}

