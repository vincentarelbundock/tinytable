setMethod(
  f = "build_eval",
  signature = "tinytable_html",
  definition = function(x, ...) {
    template <- readLines(
      system.file("templates/html.html", package = "tinytable")
    )

    mathjax <- get_option("tinytable_html_mathjax", default = FALSE)
    assert_flag(mathjax, name = "tinytable_html_mathjax")
    if (isFALSE(mathjax)) {
      template <- paste(template, collapse = "\n")
      sta <- "    <!-- tinytable mathjax start -->"
      end <- "    <!-- tinytable mathjax end -->"
      template <- lines_drop_between(template, sta, end, fixed = TRUE)
      template <- strsplit(template, "\n")[[1]]
    } else if (isTRUE(x@html_portable)) {
      warning("MathJax requires network access even in portable HTML.", call. = FALSE)
    }

    quartoprocessing <- get_option(
      "tinytable_quarto_disable_processing",
      default = TRUE
    )
    assert_flag(quartoprocessing, name = "tinytable_quarto_disable_processing")
    if (isFALSE(quartoprocessing)) {
      template <- sub(
        "data-quarto-disable-processing='true'",
        "data-quarto-disable-processing='false'",
        template,
        fixed = TRUE
      )
    }

    # caption
    if (length(x@caption) != 1) {
      template <- sub(
        "$tinytable_HTML_CAPTION",
        "",
        template,
        fixed = TRUE
      )
    } else {
      template <- sub(
        "$tinytable_HTML_CAPTION",
        sprintf("<caption>%s</caption>", x@caption),
        template,
        fixed = TRUE
      )
    }

    # note
    if (length(x@notes) == 0) {
      template <- sub(
        "$tinytable_HTML_NOTE",
        "",
        template,
        fixed = TRUE
      )
    } else {
      notes_tmp <- NULL
      for (k in seq_along(x@notes)) {
        if (!is.null(names(x@notes))) {
          if (is.list(x@notes[[k]])) {
            tmp <- sprintf(
              "<tr><td colspan='%s'><sup>%s</sup> %s</td></tr>",
              ncol(x),
              names(x@notes)[k],
              x@notes[[k]]$text
            )
            # note is a string
          } else {
            tmp <- sprintf(
              "<tr><td colspan='%s'><sup>%s</sup> %s</td></tr>",
              ncol(x),
              names(x@notes)[k],
              x@notes[k]
            )
          }
        } else {
          tmp <- sprintf(
            "<tr><td colspan='%s'>%s</td></tr>",
            ncol(x),
            x@notes[[k]]
          )
        }
        notes_tmp <- c(notes_tmp, tmp)
      }
      notes <- paste(notes_tmp, collapse = "\n")
      notes <- paste0("<tfoot>", notes, "</tfoot>")
      template <- sub(
        "$tinytable_HTML_NOTE",
        notes,
        template,
        fixed = TRUE
      )
    }

    # width
    if (length(x@width) == 1) {
      template <- sub(
        "width: auto;",
        sprintf(
          "table-layout: fixed; width: %s !important;",
          format_markup_unit(round(x@width * 100), "%")
        ),
        template,
        fixed = TRUE
      )
    } else if (length(x@width) > 1) {
      template <- sub(
        "width: auto;",
        sprintf(
          "table-layout: fixed; width: %s;",
          format_markup_unit(round(sum(x@width) * 100), "%")
        ),
        template,
        fixed = TRUE
      )
    }

    # class
    cl <- x@html_class
    if (!grepl("(^|[[:space:]])tinytable([[:space:]]|$)", cl)) {
      cl <- paste("tinytable", cl)
    }

    template <- sub(
      "$tinytable_HTML_CLASS",
      cl,
      template,
      fixed = TRUE
    )

    # (pseudo-)unique table IDs
    id <- get_id("")
    x@id <- id

    template <- gsub(
      "$tinytable_TABLE_ID",
      paste0("tinytable_", id),
      template,
      fixed = TRUE
    )
    if (length(x@html_interactive)) {
      cells <- x@style_other
      label <- cells$i %in% x@group_index_i & cells$j == 1 & cells$colspan == ncol(x)
      manual <- cells$rowspan > 1 | (cells$colspan > 1 & !label)
      if (any(manual & cells$i >= 0, na.rm = TRUE)) {
        stop("Interactive tables do not support manual cell spans. Use automatic row spans or group_tt().", call. = FALSE)
      }
    }
    styles <- html_cell_styles(x)
    template[grep("tinytable css entries after", template)] <- paste(styles$rules, collapse = "\n")

    # header
    idx <- grep("$tinytable_HTML_HEADER", template, fixed = TRUE)

    if (length(colnames(x)) > 0) {
      # Generate all header cells at once
      col_indices <- seq_along(colnames(x))
      header_cells <- sprintf(
        '    <th scope="col" data-row="0" data-col="%d"%s>%s</th>',
        col_indices,
        styles$attrs[x@nhead, ],
        colnames(x)
      )
      header <- c("  <tr>", header_cells[!is.na(styles$attrs[x@nhead, ])], "  </tr>")
      header <- paste(strrep(" ", 11), header)
    } else {
      header <- NULL
    }
    template <- c(
      template[1:(idx - 1)],
      html_groupj(x, styles$attrs),
      header,
      template[(idx + 1):length(template)]
    )

    # Calculate row indices with vectorized operations
    # All rows in table_dataframe should get consecutive indices starting from 1
    # Group rows have already been inserted by rbind_**()

    i_idx <- seq_len(nrow(x@data_body))

    attrs <- as.vector(t(styles$attrs[x@nhead + i_idx, , drop = FALSE]))
    idx <- grep("$tinytable_HTML_BODY", template, fixed = TRUE)

    # A browser with scripts enabled reads noscript as text, skipping DOM
    # construction for the full static fallback. Only the header and footer
    # are repeated in the live template. Rich content still uses the browser's
    # HTML parser to handle entities, plots, math, and row groups.
    opt <- x@html_interactive
    if (isTRUE(opt$allow_lazy) && !isFALSE(opt$pagination) && length(i_idx) >= 100L &&
        min(opt$pagination) < length(i_idx) && !length(x@group_index_i) &&
        !mathjax && quartoprocessing &&
        all(vapply(x@data_body, function(v) is.character(v) && !any(grepl("[<&\r]", v)), logical(1))) &&
        !anyNA(attrs) && !any(grepl("span=", attrs, fixed = TRUE)) &&
        !any(grepl("</?(noscript|template)", template, ignore.case = TRUE))) {
      start <- grep("^      <table class=", template)
      end <- which(template == "      </table>")
      shell <- c(
        "      </noscript>",
        sprintf('      <template id="lazy_tinytable_%s">', id),
        template[setdiff(start:end, idx)],
        "      </template>"
      )
      template <- append(template, shell, after = end)
      template <- append(template, "      <noscript>", after = start - 1L)
      idx <- idx + 1L
      x@html_interactive$lazy <- TRUE
      # Plain text and generated classes are the only fields read by table.js.
      # HTML permits omitting td and tr end tags before the next cell or row.
      # Pandoc parses tables even when Quarto processing is disabled. Its
      # HTML reader needs explicit end tags in knitted documents.
      knit <- isTRUE(getOption("knitr.in.progress"))
      td <- if (knit) "</td>" else ""
      tr <- if (knit) "</tr>" else ""
      if (!any(nzchar(attrs))) {
        # Join columns directly, without allocating one string per cell.
        columns <- unname(as.list(x@data_body))
        body <- do.call(paste, c(columns, list(sep = paste0(td, "<td>"))))
        body <- paste0("<tr><td>", body, td, tr, collapse = "")
      } else {
        cells <- paste0("<td", attrs, ">", as.vector(t(x@data_body)), td)
        cells <- matrix(cells, ncol = ncol(x), byrow = TRUE)
        body <- paste0("<tr>", do.call(paste0, unname(as.data.frame(cells))), tr, collapse = "")
      }
      template[idx] <- if (knit) body else paste0(body, "</tr>")
    } else {
      cells <- sprintf(
        '<td data-row="%d" data-col="%d"%s>%s</td>',
        rep(i_idx, each = ncol(x@data_body)),
        rep(seq_len(ncol(x@data_body)), times = nrow(x@data_body)),
        attrs, as.vector(t(x@data_body))
      )
      # Keep row boundaries even if all cells of a row are covered.
      cells[is.na(attrs)] <- ""
      cells <- matrix(cells, ncol = ncol(x), byrow = TRUE)
      body <- paste0("  <tr>", do.call(paste0, unname(as.data.frame(cells))), "</tr>")
      template[idx] <- paste(paste(strrep(" ", 13), body), collapse = "\n")
    }

    x@table_string <- paste(template, collapse = "\n")

    if (length(x@html_class) == 0) {
      if (
        length(x@theme) == 0 ||
          is.null(x@theme[[1]]) ||
          is.function(x@theme[[1]]) ||
          isTRUE("default" %in% x@theme[[1]])
      ) {
        x <- theme_tinytable(x)
      }
    }

    return(x)
  })
