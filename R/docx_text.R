docx_run <- function(text, style, vertical = "") {
  props <- docx_run_properties(style)
  if (nzchar(vertical)) {
    props <- paste0(props, sprintf('<w:vertAlign w:val="%s"/>', vertical))
  }
  text <- docx_escape(text)
  text <- gsub("\r\n?|\n", '</w:t><w:br/><w:t xml:space="preserve">', text)
  text <- gsub("\t", '</w:t><w:tab/><w:t xml:space="preserve">', text, fixed = TRUE)
  paste0("<w:r>", if (nzchar(props)) paste0("<w:rPr>", props, "</w:rPr>"),
         '<w:t xml:space="preserve">', text, "</w:t></w:r>")
}

# Code and scripts contain literal text, but a plot_tt placeholder is a
# separate drawing. Preserve it between the surrounding formatted runs.
docx_literal <- function(text, style, image, vertical = "") {
  if (is.null(image) || !grepl(image, text, fixed = TRUE)) {
    return(docx_run(text, style, vertical))
  }
  chunks <- regmatches(text, gregexpr(image, text, fixed = TRUE), invert = TRUE)[[1L]]
  runs <- vapply(chunks, function(chunk) {
    if (nzchar(chunk)) docx_run(chunk, style, vertical) else ""
  }, character(1))
  paste(runs, collapse = image)
}

# Pandoc citations and Quarto cross-references: bracketed, such as
# `[see @smith2020, p. 3]`, or bare, such as `@smith2020` and `@tbl-cars`.
# The word boundary before a bare key excludes e-mail addresses.
DOCX_CITATION <- paste0(
  r"(\[[^][]*(?<![\w@])-?@\w[^][]*\](?![(\[])|)",
  r"((?<![\w@\\])@\w(?:[\w:.#$%&+?<>~/-]*\w)?)"
)

# Pandoc resolves a citation only when it parses the paragraph as
# Markdown. Keep a literal run for standalone files, followed by the
# Markdown token that docx_knit() hands to Pandoc.
docx_citation <- function(token, style) {
  token <- gsub("[\001-\037]", "", token)
  paste0("\020", docx_run(token, style), "\022", token, "\021")
}

docx_literal_citations <- function(xml) {
  gsub("\020(.*?)\022.*?\021", "\\1", xml, perl = TRUE)
}

# Split text into runs without allowing user input to supply raw XML.
# The control characters are internal delimiters for footnotes, images
# and inline Markdown. They are invalid in XML and stripped by docx_escape.
docx_runs <- function(text, style, image = NULL, markdown = FALSE) {
  if (is.na(text)) return(NA_character_)
  pattern <- c(
    "\016[^\017]*\017|\001[^\002]*\002|\003[0-9]+\004|\005[^\006]*\006",
    r"([$][$][^$\n]+[$][$]|[$](?!\s)[^$\n]+(?<!\s)[$](?![0-9]))"
  )
  if (markdown) {
    # Emphasis must touch its contents. Scripts cannot span whitespace.
    pattern <- c(pattern,
      r"([*][*](?!\s).+?(?<!\s)[*][*])",
      r"((?<!\w)__(?!\s).+?(?<!\s)__(?!\w))",
      r"((?<!\w)_(?![\s_])[^_]+(?<!\s)_(?!\w))",
      r"((?<![*])[*](?![\s*])[^*]+(?<!\s)[*](?![*]))",
      r"(~~(?!\s).+?(?<!\s)~~)",
      r"(`[^`]+`)",
      r"(\^[^^\s]+\^)",
      r"((?<!~)~[^~\s]+~(?!~))",
      r"(\[[^]]+\]\(https?://[^\s\"()]+\))",
      DOCX_CITATION
    )
  }
  pattern <- paste(pattern, collapse = "|")
  match <- gregexpr(pattern, text, perl = TRUE)
  if (match[[1]][1] == -1) return(docx_run(text, style))
  parts <- regmatches(text, match, invert = NA)[[1]]
  runs <- character(length(parts))
  for (k in seq_along(parts)) {
    token <- parts[k]
    if (!nzchar(token)) next
    if (k %% 2L == 1L) {
      runs[k] <- docx_run(token, style)
      next
    }
    inner <- substr(token, 2, nchar(token) - 1L)
    runs[k] <- switch(substr(token, 1, 1),
      "\016" = docx_run(inner, style),
      "\001" = docx_run(inner, style, "superscript"),
      "\003" = if (identical(token, image)) token else docx_run(token, style),
      "\005" = docx_runs(inner, style, image, markdown = TRUE),
      "$" = docx_math(token, style),
      "^" = docx_literal(inner, style, image, "superscript"),
      "@" = docx_citation(token, style),
      "[" = if (!endsWith(token, ")")) docx_citation(token, style) else {
        label <- sub("\\]\\(.*$", "", inner)
        url <- sub("^.*\\]\\(", "", inner)
        url <- gsub('"', "&quot;", docx_escape(url), fixed = TRUE)
        paste0('<w:fldSimple w:instr="HYPERLINK &quot;', url, '&quot;">',
               docx_runs(label, style, image, markdown = TRUE), "</w:fldSimple>")
      },
      {
        s <- style
        if (startsWith(token, "**") || startsWith(token, "__")) {
          s$bold <- TRUE
          inner <- substr(inner, 2, nchar(inner) - 1L)
        } else if (startsWith(token, "~~")) {
          s$strikeout <- TRUE
          inner <- substr(inner, 2, nchar(inner) - 1L)
        } else if (startsWith(token, "*") || startsWith(token, "_")) {
          s$italic <- TRUE
        } else if (startsWith(token, "`")) {
          # Inline code is literal, including any dollar-delimited text.
          s$monospace <- TRUE
          runs[k] <- docx_literal(inner, s, image)
          next
        } else {
          runs[k] <- docx_literal(inner, s, image, "subscript")
          next
        }
        # Emphasis can enclose an image or an equation. Tokenize these
        # again before XML escaping removes the image delimiters.
        docx_runs(inner, s, image, markdown = TRUE)
      }
    )
  }
  paste(runs, collapse = "")
}

docx_paragraph <- function(text, s, image = NULL, keep = FALSE, number = FALSE) {
  if (length(text) == 1L && is.na(text)) return(NA_character_)
  # Only the table builder supplies vectors, pre-screened for rich content.
  runs <- if (length(text) > 1L) docx_run(text, s) else docx_runs(text, s, image, markdown = !is.null(image))
  if (!is.null(image) && grepl(image, text, fixed = TRUE) && !grepl(image, runs, fixed = TRUE)) {
    stop("Unsupported Word markup around a plot_tt() image.", call. = FALSE)
  }
  paste0(
    "<w:p><w:pPr>",
    if (keep) "<w:keepNext/>",
    '<w:spacing w:before="0" w:after="0"/>',
    if (length(s$indent) && !is.na(s$indent)) sprintf('<w:ind w:left="%d"/>', round(20 * DOCX_EM * s$indent)),
    if (length(s$align) && !is.na(s$align)) sprintf('<w:jc w:val="%s"/>', s$align),
    "</w:pPr>",
    if (number) paste0(docx_run("Table ", s), '<w:fldSimple w:instr="SEQ Table">',
                       docx_run("1", s), '</w:fldSimple>', docx_run(". ", s)),
    runs, "</w:p>"
  )
}
