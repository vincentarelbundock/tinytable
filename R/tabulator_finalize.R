setMethod(
  f = "finalize",
  signature = "tinytable_tabulator",
  definition = function(x, ...) {
    # Inject column definitions
    if (is.list(x@tabulator_columns) && !is.null(x@tabulator_columns$json_string)) {
      # User-supplied JSON string: inject verbatim
      x@table_string <- tabulator_replace_columns_json(x@table_string, x@tabulator_columns$json_string)
    } else if (isTRUE(attr(x@tabulator_columns, "user_defined"))) {
      # User-supplied list of column definitions: serialize and inject as-is
      x@table_string <- tabulator_replace_columns_json(x@table_string, df_to_json(x@tabulator_columns))
    } else {
      # Process columns (formatting, styling, conversion) only for basic columns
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

    # Clean up JS markers (formatters are now in inst/assets/tinytable.js)
    x@tabulator_options <- gsub("\n// NEEDS_HISTOGRAM_JS", "", x@tabulator_options, fixed = TRUE)
    x@tabulator_options <- gsub("\n// NEEDS_SPARKLINE_JS", "", x@tabulator_options, fixed = TRUE)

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
    return(x)
  })
