setMethod(
  f = "finalize",
  signature = "tinytable_tabulator",
  definition = function(x, ...) {
    if (is.null(x@tabulator_columns$json_string) &&
        !isTRUE(attr(x@tabulator_columns, "user_defined"))) {
      x <- tabulator_apply_columns(x)
    }

    # Apply options
    x <- tabulator_apply_options(x)

    # Apply search functionality
    x <- tabulator_apply_search(x)

    # Apply custom CSS
    x <- tabulator_apply_css(x)

    # Apply post-initialization JavaScript (placeholder is removed when empty)
    x@table_string <- gsub(
      "$tinytable_TABULATOR_POST_INIT",
      x@tabulator_post_init,
      x@table_string,
      fixed = TRUE
    )

    # Handle custom script inclusion
    if (!is.null(x@html_script)) {
      x@table_string <- gsub(
        "$tinytable_SCRIPT",
        x@html_script,
        x@table_string,
        fixed = TRUE
      )
    } else {
      # Remove placeholder if no script is provided
      x@table_string <- lines_drop(
        x@table_string,
        "\\$tinytable_SCRIPT",
        fixed = FALSE,
        unique = FALSE
      )
    }

    scripts <- paste(
      html_dependency_notice(x@html_portable),
      html_dependency("luxon.min.js", x@html_portable),
      html_dependency("tabulator.min.js", x@html_portable),
      html_asset_script(x@html_portable),
      sep = "\n"
    )
    styles <- tabulator_stylesheet(x@tabulator_stylesheet, x@html_portable)
    x@table_string <- sub("$tinytable_TABULATOR_STYLES", styles, x@table_string, fixed = TRUE)
    x@table_string <- sub("$tinytable_TABULATOR_SCRIPTS", scripts, x@table_string, fixed = TRUE)
    # Insert data and headers together, after all template edits. Values
    # may themselves contain a placeholder or a string like "columns: [".
    columns <- x@tabulator_columns$json_string %||% df_to_json(x@tabulator_columns)
    values <- c(DATA = df_to_json(tabulator_clean_data(x)), COLUMNS = columns)
    tokens <- gregexpr("[$]tinytable_TABULATOR_(DATA|COLUMNS)", x@table_string)
    keys <- sub("^[$]tinytable_TABULATOR_", "", regmatches(x@table_string, tokens)[[1]])
    regmatches(x@table_string, tokens) <- list(unname(values[keys]))
    return(x)
  })
