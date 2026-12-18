source("helpers.R")

has <- function(xml, pattern) grepl(pattern, xml, fixed = TRUE)
tab <- tt(data.frame(A = c("A & B", "<tag>"), B = 1:2, C = 3:4),
          caption = "A caption", notes = list(a = list(i = 1, j = 2, text = "A note")),
          width = c(.2, .3, .5), height = 1.5) |>
  group_tt(j = list("Two" = 2:3)) |>
  theme_striped() |>
  style_tt(i = -1:0, color = "white", background = "#236789", bold = TRUE) |>
  style_tt(i = 0, line = "b", line_color = "red", line_type = "dashed") |>
  style_tt(i = 1, j = 1, indent = 1, align = "r", alignv = "m",
           italic = TRUE, underline = TRUE, fontsize = 1.5, monospace = TRUE,
           strikeout = TRUE, smallcap = TRUE, output = "docx") |>
  style_tt(i = "notes", color = "navy") |>
  style_tt(i = "caption", color = "#cc3300")
xml <- save_tt(tab, "docx")
for (pat in c(
  '<w:tbl>', '<w:tblHeader/>', '<w:gridSpan w:val="2"/>', 'A &amp; B', '&lt;tag&gt;',
  'w:fill="236789"', 'w:fill="EDEDED"', 'w:val="FFFFFF"', '<w:b/>',
  '<w:bottom w:val="dashed" w:sz="9" w:color="FF0000"/>',
  '<w:ind w:left="220"/>', '<w:jc w:val="right"/>', '<w:vAlign w:val="center"/>',
  '<w:i/>', '<w:u w:val="single"/>', '<w:sz w:val="33"/>', 'Courier New',
  '<w:strike/>', '<w:smallCaps/>', '<w:trHeight w:val="330"', '<w:tcW w:w="1500"',
  'A caption', 'A note', 'w:val="000080"', 'w:val="CC3300"', 'w:val="superscript"'
)) expect_true(has(xml, pat), info = pat)

alt <- tab |> theme_docx(FALSE, TRUE, "TableGrid", TRUE) |> save_tt("docx")
expect_false(has(alt, "<w:tblHeader/>"))
expect_false(has(alt, "<w:cantSplit/>"))
expect_true(has(alt, "TableGrid"))
expect_true(has(alt, "SEQ Table"))
expect_true(has(save_tt(tt(data.frame(a = 1), theme = "grid"), "docx"), "<w:left "))
expect_false(has(save_tt(tt(data.frame(a = 1), theme = "empty"), "docx"), "<w:tcBorders>"))
expect_true(has(save_tt(tt(data.frame(a = 1), width = .5), "docx"), 'w:w="2500"'))
expect_true(has(save_tt(tt(head(iris), colnames = FALSE) |>
                          group_tt(j = list(X = 1:3)), "docx"), '<w:gridSpan w:val="3"/>'))

span <- tt(data.frame(a = c("start", "hidden"), b = c("hidden", "hidden")), colnames = FALSE) |>
  style_tt(i = 1, j = 1, colspan = 2, rowspan = 2) |> save_tt("docx")
expect_true(has(span, 'w:val="restart"'))
expect_true(has(span, 'w:val="continue"'))
expect_false(has(span, "hidden"))
expect_false(has(span, "tblHeader"))
expect_error(save_tt(tt(data.frame(a = 1)) |> style_tt(i = 1, rowspan = 2), "docx"), "span")
grouped <- tt(data.frame(A = 1, B = 2)) |> group_tt(i = list("Label" = 1)) |>
  style_tt(i = "groupi", background = "navy") |> save_tt("docx")
expect_true(has(grouped, 'w:fill="000080"'))
expect_true(has(grouped, '<w:gridSpan w:val="2"/>'))

rich <- tt(data.frame(x = "**strong**|_italic_ [site](https://example.org)")) |>
  format_tt(markdown = TRUE, linebreak = "|", output = "docx") |> save_tt("docx")
for (pat in c("<w:b/>", "<w:i/>", "HYPERLINK", "<w:br/>")) expect_true(has(rich, pat))
# Citations and cross-references stay literal in standalone files and
# reach Pandoc as Markdown when knitting. E-mail addresses are not keys.
cited <- tt(data.frame(x = c("see [@smith2020, p. 3].", "a@b.org", "cf. @tbl-cars")),
            caption = "Data from @smith2020") |>
  style_tt(i = 1, color = "red") |>
  format_tt(markdown = TRUE)
cited_xml <- save_tt(cited, "docx")
expect_true(has(cited_xml, "[@smith2020, p. 3]"))
expect_false(grepl("[\020-\022]", cited_xml, useBytes = TRUE))
expect_true(has(save_tt(tt(data.frame(x = "[@a]")), "docx"), "[@a]"))
if (requireNamespace("knitr", quietly = TRUE)) {
  md <- knitr::knit_print(cited, output = "docx")
  expect_true(has(md, "`{=openxml}[@smith2020, p. 3]`"))
  expect_true(has(md, "`{=openxml}@tbl-cars"))
  expect_true(has(md, "`{=openxml}@smith2020"))
  expect_true(has(md, "a@b.org</w:t>"))
  expect_false(grepl("[\020-\022]", md, useBytes = TRUE))
  # Literal markup outside format_tt(markdown = TRUE) never reaches Pandoc.
  expect_false(has(knitr::knit_print(tt(data.frame(x = "[@a]")), output = "docx"), "<!--"))
  if (nzchar(Sys.which("pandoc"))) {
    bib <- tempfile(fileext = ".bib")
    source <- tempfile(fileext = ".md")
    out <- tempfile(fileext = ".docx")
    writeLines("@article{smith2020, author = {Smith, Jane}, title = {T}, journal = {J}, year = {2020}}", bib)
    writeLines(md, source)
    status <- system2("pandoc", c(shQuote(source), "--citeproc", "--bibliography", shQuote(bib),
                                  "-o", shQuote(out)), stderr = FALSE)
    expect_equal(status, 0L)
    doc <- paste(readLines(unz(out, "word/document.xml"), warn = FALSE), collapse = "")
    expect_true(has(doc, "(Smith 2020, 3)"))
    expect_true(has(doc, ">Smith (2020)<"))
    expect_false(has(doc, "[@smith2020"))
    # The cell keeps its own paragraph properties and red text.
    doc <- gsub("(?s)<!--.*?-->", "", doc, perl = TRUE)
    p <- grep("Smith 2020, 3", regmatches(doc, gregexpr("<w:p>.*?</w:p>", doc, perl = TRUE))[[1]], value = TRUE)
    expect_equal(length(p), 1L)
    expect_true(has(p, '<w:spacing w:before="0" w:after="0"/>'))
    expect_true(has(p, 'w:val="FF0000"'))
    unlink(c(bib, source, out))
  }
}
expect_true(has(format_vector("\\frac{x_i}{2}", output = "docx", math = TRUE), "<m:f>"))
expect_true(has(format_vector("$\\unknown$", output = "docx"), "$\\unknown$"))
expect_true(has(style_vector("x", output = "docx", color = "red"), "FF0000"))
expect_true(has(save_tt(tt(data.frame(x = "a\017b\tc")), "docx"), 'ab</w:t><w:tab/>'))

if (requireNamespace("knitr", quietly = TRUE)) {
  knitted <- knitr::knit_print(tab, output = "docx")
  expect_true(has(knitted, "```{=openxml}"))
  expect_true(has(knitted, xml))
}

# Inspect the actual archive with R's internal unzip on both code paths.
check_archive <- function(tab) {
  file <- tempfile("tiny table ", fileext = ".docx")
  on.exit(unlink(file))
  wd <- getwd()
  save_tt(tab, file)
  expect_identical(getwd(), wd)
  expect_error(save_tt(tab, file), "already exists")
  parts <- utils::unzip(file, list = TRUE)
  expect_true(all(c("[Content_Types].xml", "_rels/.rels", "docProps/core.xml", "word/document.xml",
                    "word/_rels/document.xml.rels", "word/styles.xml", "word/settings.xml") %in% parts$Name))
  read_part <- function(name) {
    con <- unz(file, name, open = "rb")
    on.exit(close(con))
    rawToChar(readBin(con, "raw", parts$Length[match(name, parts$Name)]))
  }
  expect_true(has(read_part("word/document.xml"), xml))
  expect_true(has(read_part("word/settings.xml"), "<w:settings"))
  expect_true(has(read_part("[Content_Types].xml"), 'PartName="/word/settings.xml"'))
  rels <- read_part("word/_rels/document.xml.rels")
  expect_true(has(rels, 'Target="settings.xml"'))
  expect_true(has(rels, 'Id="rId2"'))
  if (capabilities("png")) {
    png <- tempfile(fileext = ".png")
    on.exit(unlink(png), add = TRUE)
    grDevices::png(png, width = 300, height = 300)
    graphics::plot.new()
    grDevices::dev.off()
    img <- tt(data.frame(x = "")) |>
      plot_tt(j = 1, images = png, sprintf = "**Before** %s $x^2$")
    if (requireNamespace("knitr", quietly = TRUE)) {
      md <- knitr::knit_print(img, output = "docx")
      line <- grep("data:image/png", strsplit(md, "\n")[[1]], value = TRUE)
      expect_equal(length(line), 1L)
      expect_true(has(line, "<w:b/>"))
      expect_true(has(line, "<m:sSup>"))
      expect_false(has(line, "<w:p>"))
    }
    save_tt(img, file, overwrite = TRUE)
    parts <- utils::unzip(file, list = TRUE)
    expect_true("word/media/image1.png" %in% parts$Name)
    content <- read_part("word/document.xml")
    expect_true(has(content, 'r:embed="rId3"'))
    expect_true(has(content, "<m:sSup>"))
    expect_true(has(content, "<w:b/>"))
    expect_true(has(read_part("word/_rels/document.xml.rels"), 'Target="media/image1.png"'))
    # build_tt evaluates all lazy_format calls before lazy_plot, even
    # when escape is requested after insertion in the user's pipeline.
    escaped <- img |> format_tt(escape = TRUE)
    save_tt(escaped, file, overwrite = TRUE)
    parts <- utils::unzip(file, list = TRUE)
    expect_true("word/media/image1.png" %in% parts$Name)
    expect_true(has(read_part("word/document.xml"), "<w:drawing>"))
    expect_true(has(read_part("word/_rels/document.xml.rels"), 'Target="media/image1.png"'))

    # Image 1 is replaced, image 2 is covered, only image 3 may be shipped.
    # Untrusted text in a visible column cannot select either hidden image.
    visible <- tt(data.frame(x = "", y = "", z = "\0031\004 \0032\004")) |>
      plot_tt(j = 1:2, images = c(png, png)) |>
      plot_tt(j = 1, images = png, sprintf = "**%s**") |>
      style_tt(i = 1, j = 1, colspan = 2, align = "r", indent = 1)
    save_tt(visible, file, overwrite = TRUE)
    parts <- utils::unzip(file, list = TRUE)
    expect_identical(grep("^word/media/", parts$Name, value = TRUE), "word/media/image3.png")
    rels <- read_part("word/_rels/document.xml.rels")
    expect_false(grepl("image[12]", rels))
    expect_true(has(rels, "media/image3.png"))
    expect_true(has(read_part("word/document.xml"), 'r:embed="rId5"'))

    if (requireNamespace("knitr", quietly = TRUE) && nzchar(Sys.which("pandoc"))) {
      source <- tempfile(fileext = ".md")
      on.exit(unlink(source), add = TRUE)
      writeLines(knitr::knit_print(visible, output = "docx"), source)
      status <- system2("pandoc", c(shQuote(source), "-o", shQuote(file)))
      expect_equal(status, 0L)
      parts <- utils::unzip(file, list = TRUE)
      doc <- gsub("(?s)<!--.*?-->", "", read_part("word/document.xml"), perl = TRUE)
      paras <- regmatches(doc, gregexpr("(?s)<w:p>.*?</w:p>", doc, perl = TRUE))[[1]]
      p <- grep("<w:drawing>", paras, value = TRUE, fixed = TRUE)
      expect_equal(length(p), 1L)
      expect_true(has(p, '<w:jc w:val="right"/>'))
      expect_true(has(p, '<w:ind w:left="220"/>'))
      expect_true(has(p, '<w:spacing w:before="0" w:after="0"/>'))
      expect_equal(length(gregexpr("<w:pPr>", p, fixed = TRUE)[[1]]), 1L)
    }
    # An image inside an inline link, code span or script must survive
    # both Word writers. Include a header in the registered image cells.
    wrapped <- tt(data.frame(x = rep("", 3))) |>
      plot_tt(i = 0:3, j = 1, images = rep(png, 4),
              sprintf = c("[%s](https://example.org)", "^%s^", "~%s~", "`%s`"))
    save_tt(wrapped, file, overwrite = TRUE)
    parts <- utils::unzip(file, list = TRUE)
    drawing_count <- function(doc) length(regmatches(doc, gregexpr("<w:drawing>", doc, fixed = TRUE))[[1]])
    doc <- read_part("word/document.xml")
    expect_equal(drawing_count(doc), 4L)
    expect_true(has(doc, 'HYPERLINK &quot;https://example.org&quot;'))
    if (requireNamespace("knitr", quietly = TRUE) && nzchar(Sys.which("pandoc"))) {
      writeLines(knitr::knit_print(wrapped, output = "docx"), source)
      expect_equal(system2("pandoc", c(shQuote(source), "-o", shQuote(file))), 0L)
      parts <- utils::unzip(file, list = TRUE)
      doc <- read_part("word/document.xml")
      expect_equal(drawing_count(doc), 4L)
      expect_true(has(doc, 'HYPERLINK &quot;https://example.org&quot;'))
    }

    # A relative path belongs to the saved file, even with a different
    # same-named image in the working directory.
    folder <- tempfile()
    dir.create(folder)
    on.exit(unlink(folder, recursive = TRUE), add = TRUE)
    dir.create(file.path(folder, "reports"))
    file.copy(png, file.path(folder, "reports", "logo.png"))
    writeBin(as.raw(1:8), file.path(folder, "logo.png"))
    relative <- tt(data.frame(x = "")) |> plot_tt(j = 1, images = "logo.png")
    setwd(folder)
    tryCatch(save_tt(relative, "reports/example.docx"), finally = setwd(wd))
    assets <- utils::unzip(file.path(folder, "reports", "example.docx"), list = TRUE)
    expect_equal(assets$Length[assets$Name == "word/media/image1.png"], file.size(png))
    save_tt(tab, file, overwrite = TRUE)
    expect_false("word/media/image1.png" %in% utils::unzip(file, list = TRUE)$Name)
  }
}
if (nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip")))) check_archive(tab)
fallback <- function() {
  old <- Sys.getenv("R_ZIPCMD", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("R_ZIPCMD") else Sys.setenv(R_ZIPCMD = old))
  Sys.setenv(R_ZIPCMD = "tinytable-missing-zip")
  if (requireNamespace("zip", quietly = TRUE)) {
    check_archive(tab)
  } else {
    expect_error(save_tt(tab, tempfile(fileext = ".docx")), "install.packages")
  }
}
fallback()

# Regression cases from RoboRev 1356. Check content order independently
# of the Word property tags and whitespace between rows.
values <- function(x) {
  xml <- save_tt(x, "docx")
  regmatches(xml, gregexpr('(?<=<w:t xml:space="preserve">)[^<]+', xml, perl = TRUE))[[1]]
}
d <- data.frame(a = c("A1", "A2"), b = c("B1", "B2"), c = c("C1", "C2"))
nohead <- subset(tt(d, colnames = FALSE), select = c(3, 1))
expect_identical(values(nohead), c("C1", "A1", "C2", "A2"))
expect_identical(values(tt(data.frame(x = "first", deparse.level = "second"))),
                 c("x", "deparse.level", "first", "second"))
labelled <- tt(d)
colnames(labelled) <- c("One", "Two", "Three")
expect_identical(values(subset(labelled, select = 2))[1], "Two")

widths <- tt(d, width = c(.2, .3, .5))
narrow <- save_tt(subset(widths, select = 2:3), "docx")
expect_true(has(narrow, '<w:tblW w:w="4000"'))
expect_true(has(narrow, '<w:tcW w:w="1875"'))
check_grid <- function(x, n) {
  xml <- save_tt(x, "docx")
  expect_false(has(xml, 'w:w="NA"'))
  expect_equal(length(gregexpr("<w:gridCol", xml, fixed = TRUE)[[1]]), n)
}
check_grid(tt(d, width = c(.2, .3, .5), rownames = TRUE), 4L)
check_grid(subset(widths, select = 1:2), 2L)
if (requireNamespace("data.table", quietly = TRUE)) {
  check_grid(methods::rbind2(widths, tt(data.frame(d = "D1"))), 4L)
}
# Autofit tables still need grid widths: LibreOffice places vMerge
# continuations by grid position, so adjacent merged columns otherwise
# collapse and shading and bottom rules land under the first row.
merged <- tt(data.frame(a = c("x", "x", "y"), b = c("p", "p", "q"), c = 1:3)) |>
  style_tt(j = 1:2, rowspan = "auto", background = "pink") |>
  style_tt(i = 2, line = "b")
xml <- save_tt(merged, "docx")
expect_false(has(xml, "<w:gridCol/>"))
expect_equal(length(gregexpr('<w:gridCol w:w="3120"/>', xml, fixed = TRUE)[[1]]), 3L)
rows <- strsplit(xml, "<w:tr>", fixed = TRUE)[[1]][-1]
first <- function(row) regmatches(row, regexpr("<w:tc>.*?</w:tc>", row, perl = TRUE))
expect_true(has(first(rows[2]), 'w:val="restart"'))
expect_false(has(first(rows[2]), "<w:bottom"))
expect_true(has(first(rows[3]), 'w:val="continue"'))
expect_true(has(first(rows[3]), "<w:bottom"))
expect_true(has(first(rows[3]), 'w:fill="FFC0CB"'))
crossing <- tt(d) |> style_tt(i = 1, j = 2, rowspan = 2) |>
  style_tt(i = 2, j = 1, colspan = 2)
covered <- tt(d) |> style_tt(i = 1, j = 1, colspan = 2) |>
  style_tt(i = 1, j = 2, rowspan = 2)
expect_error(save_tt(crossing, "docx"), "Overlapping")
expect_error(save_tt(covered, "docx"), "Overlapping")

literal <- tt(data.frame(a = c("$x$ **bold** <&", "$x$"))) |>
  format_tt(markdown = TRUE, escape = TRUE, i = 1, j = 1) |> save_tt("docx")
expect_true(has(literal, "$x$ **bold** &lt;&amp;"))
expect_equal(length(gregexpr("<m:oMath ", literal, fixed = TRUE)[[1]]), 1L)
expect_true(has(save_tt(tt(data.frame(x = "$x$"), escape = TRUE), "docx"), "$x$"))
expect_true(has(format_vector("$\\sqrt[3]{x}$", output = "docx"), "$\\sqrt[3]{x}$"))
expect_true(has(format_vector("$\\sqrt{x}$", output = "docx"), "<m:rad>"))
expect_identical(is.na(style_vector(c("x", NA), output = "docx")), c(FALSE, TRUE))
expect_identical(is.na(format_vector(c("x", NA), output = "docx")), c(FALSE, TRUE))
expect_true(has(format_vector(NA_character_, replace = "missing", output = "docx"), "missing"))

# Markdown code protects dollar signs, adjacent equations still render.
inline <- format_vector("`$x$` and $y$", markdown = TRUE, output = "docx")
expect_true(has(inline, "Courier New"))
expect_true(has(inline, ">$x$</w:t>"))
expect_true(has(inline, "<m:t>y</m:t>"))
expect_equal(length(gregexpr("<m:oMath ", inline, fixed = TRUE)[[1]]), 1L)
nested <- format_vector("**`$x$`**", markdown = TRUE, output = "docx")
expect_true(has(nested, "<w:b/>"))
expect_true(has(nested, "Courier New"))
expect_true(has(nested, ">$x$</w:t>"))
expect_false(has(nested, "<m:oMath"))

special <- format_vector(c(NA_real_, NaN), output = "docx")
expect_true(is.na(special[1]))
expect_true(has(special[2], ">NaN</w:t>"))
repeated <- subset(tt(d, width = c(.8, .1, .1)), select = c(1, 1))
expect_equal(repeated@width, c(.5, .5))
expect_true(has(save_tt(repeated, "docx"), '<w:tblW w:w="5000"'))

# A merged cell's perimeter uses the last applicable style, whether the
# rule targets the anchor or another cell along the physical edge.
vertical <- tt(data.frame(a = 1:2)) |>
  style_tt(i = 1, j = 1, rowspan = 2, line = "b", line_color = "red")
expect_true(has(save_tt(vertical, "docx"), '<w:bottom w:val="single" w:sz="9" w:color="FF0000"/>'))
horizontal <- tt(data.frame(a = 1, b = 2), theme = "grid") |>
  style_tt(i = 1, j = 1, colspan = 2) |>
  style_tt(i = 1, j = 2, line = "r", line_color = "red")
expect_true(has(save_tt(horizontal, "docx"), '<w:right w:val="single" w:sz="9" w:color="FF0000"/>'))
override <- horizontal |> style_tt(i = 1, j = 1, line = "r", line_color = "blue")
expect_true(has(save_tt(override, "docx"), '<w:right w:val="single" w:sz="9" w:color="0000FF"/>'))
expect_false(has(save_tt(override, "docx"), 'w:color="FF0000"'))

# Unset formatting inherits the reference document's table style. Explicit
# FALSE disables that property only, leaving unrelated formatting alone.
inherit <- tt(data.frame(x = "value")) |> theme_docx(table_style = "Emphasis")
expect_false(has(save_tt(inherit, "docx"), "<w:rPr>"))
off <- inherit |> style_tt(i = 1, bold = FALSE, italic = FALSE, smallcap = FALSE,
                            strikeout = FALSE, underline = FALSE, monospace = FALSE)
off_xml <- save_tt(off, "docx")
for (tag in c("b", "i", "smallCaps", "strike")) {
  expect_true(has(off_xml, sprintf('<w:%s w:val="0"/>', tag)))
}
expect_true(has(off_xml, '<w:u w:val="none"/>'))
expect_true(has(off_xml, 'w:asciiTheme="minorHAnsi"'))
expect_false(has(style_vector("x", output = "docx"), "<w:rPr>"))
expect_true(has(style_vector("x", output = "docx", bold = FALSE), '<w:b w:val="0"/>'))

# Successive theme calls preserve prior settings, including FALSE.
combined <- tab |>
  theme_docx(repeat_header = FALSE, split = TRUE, table_style = "TableGrid") |>
  theme_docx(number_caption = TRUE) |>
  save_tt("docx")
expect_identical(combined, alt)
expect_false(has(combined, "w:dirty"))
expect_true(has(save_tt(tt(data.frame(a = 1)), "docx"), 'w:type="auto"'))

operators <- c("2 * 3 * 4", "~5 and ~10", "x^2 + y^2", "** a **", "~~ a ~~")
expect_identical(format_vector(operators, markdown = TRUE, output = "docx"),
                 format_vector(operators, output = "docx"))
markup <- format_vector("**b** *i* ~~s~~ ^sup^ ~sub~", markdown = TRUE, output = "docx")
for (tag in c("<w:b/>", "<w:i/>", "<w:strike/>", "superscript", "subscript")) {
  expect_true(has(markup, tag))
}
equations <- format_vector(c("$\\hat{\\beta}_1$", "$\\text{Adj. } R^2$", "$$x^2$$"), output = "docx")
expect_true(has(equations[1], "<m:acc>"))
expect_true(has(equations[1], "<m:sSub>"))
expect_true(has(equations[2], "<m:t>Adj. </m:t>"))
expect_true(has(equations[3], "<m:sSup>"))
expect_false(has(equations[3], "$"))

if (requireNamespace("knitr", quietly = TRUE)) {
  check_print <- function() {
    old <- options(knitr.in.progress = TRUE)
    on.exit(options(old))
    lines <- capture.output(for (k in 1:2) print(tab, output = "docx"))
    expect_equal(sum(lines == "```{=openxml}"), 2L)
    expect_equal(sum(lines == "```"), 2L)
  }
  check_print()
  url <- "https://example.org/a%20b.svg"
  remote <- tt(data.frame(x = "")) |> plot_tt(j = 1, images = url)
  expect_true(has(knitr::knit_print(remote, output = "docx"), url))
  expect_error(save_tt(remote, tempfile(fileext = ".docx")), "local PNG")
}

if (requireNamespace("knitr", quietly = TRUE)) {
  svg <- tempfile(fileext = ".svg")
  writeLines('<svg xmlns="http://www.w3.org/2000/svg" width="20" height="20"/>', svg)
  vector_image <- tt(data.frame(x = "")) |> plot_tt(j = 1, images = svg)
  expect_true(has(knitr::knit_print(vector_image, output = "docx"), "data:image/svg+xml"))
  unlink(svg)
}
