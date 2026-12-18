#' Clean column names for JavaScript field identifiers
#'
#' Sanitizes every character outside `[A-Za-z0-9_]` to `_` and de-duplicates
#' the results with `make.unique()`. Always call this on the full vector of
#' column names so that de-duplication is consistent across call sites.
#'
#' @param name Character vector of column names to clean
#' @return Cleaned column names
#' @keywords internal
#' @noRd
tabulator_clean_column_name <- function(name) {
    fields <- gsub("[^A-Za-z0-9_]", "_", name)
    fields[is.na(fields) | !nzchar(fields)] <- "column"
    # Reserve the hidden row key used by the style lookup.
    make.unique(c("_tinytable_row_index", fields), sep = "_")[-1L]
}


#' Clean data for Tabulator
#' @param x tinytable object
#' @return Cleaned data frame
#' @keywords internal
#' @noRd
tabulator_clean_data <- function(x) {
    # Process data based on column types
    fields <- tabulator_clean_column_name(names(x@data))
    data_clean <- list()

    for (i in seq_along(x@data)) {
        col_name <- fields[i]
        original_col <- x@data[[i]]
        col_type <- class(original_col)[1]

        spec <- x@tabulator_column_formatters[[col_name]]
        if (!is.null(spec$values)) {
            data_clean[[col_name]] <- I(spec$values[x@index_body])
        } else if (identical(spec$formatter, "html")) {
            data_clean[[col_name]] <- x@data_body[[i]][x@index_body]
        } else if (col_type %in% TAB_NUM) {
            # Use raw data for numeric columns (Tabulator formatters will handle display)
            data_clean[[col_name]] <- original_col
        } else if (col_type == "Date") {
            # Convert Date to ISO string for Tabulator datetime parsing
            data_clean[[col_name]] <- format(original_col, "%Y-%m-%d")
        } else if (col_type %in% c("POSIXct", "POSIXlt")) {
            # Convert POSIXct/POSIXlt to ISO string for Tabulator datetime parsing
            data_clean[[col_name]] <- format(original_col, "%Y-%m-%dT%H:%M:%S")
        } else if (col_type == "logical" && !isTRUE(x@tabulator_format_bool)) {
            data_clean[[col_name]] <- original_col
        } else {
            data_clean[[col_name]] <- as.character(x@data_body[[i]][x@index_body])
        }
    }

    for (i in setdiff(seq_along(x@data_body), seq_along(x@data))) {
        data_clean[[names(x@data_body)[i]]] <- x@data_body[[i]][x@index_body]
    }

    data_clean <- as.data.frame(
        data_clean,
        stringsAsFactors = FALSE,
        check.names = FALSE
    )

    # Add stable row index for styling (1-based, matching R's row numbering)
    data_clean$`_tinytable_row_index` <- seq_len(nrow(data_clean))

    return(data_clean)
}
