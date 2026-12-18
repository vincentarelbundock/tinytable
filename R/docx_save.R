# A DOCX is an Open Packaging Conventions archive. Always start with an
# empty archive: updating a previous download could retain obsolete media.
docx_zip <- function(root, archive) {
  old <- setwd(root)
  on.exit(setwd(old))
  files <- list.files(recursive = TRUE, all.files = TRUE, no.. = TRUE)
  cmd <- Sys.getenv("R_ZIPCMD", "zip")
  if (nzchar(Sys.which(cmd))) {
    status <- tryCatch(
      utils::zip(archive, files, flags = "-qX", zip = cmd),
      error = function(e) 1L
    )
    if (isTRUE(status == 0L) && file.exists(archive)) return(invisible())
    unlink(archive)
  }
  if (!requireNamespace("zip", quietly = TRUE)) {
    stop("Could not create the Word archive. Install a working zip command or run install.packages('zip').", call. = FALSE)
  }
  # Mirror mode keeps the paths relative to the root, including _rels/.rels.
  zip::zipr(archive, files, mode = "mirror")
}

docx_save <- function(x, output) {
  root <- tempfile("tinytable-docx-")
  archive <- tempfile(tmpdir = dirname(output), fileext = ".zip")
  on.exit(unlink(c(root, archive), recursive = TRUE))
  dir.create(file.path(root, "_rels"), recursive = TRUE)
  dir.create(file.path(root, "word", "_rels"), recursive = TRUE)
  dir.create(file.path(root, "docProps"))

  write_part <- function(path, ...) {
    xml <- paste0('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>', ...)
    writeBin(charToRaw(enc2utf8(xml)), file.path(root, path))
  }
  package <- "http://schemas.openxmlformats.org/package/2006"
  office <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  word <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
  rels <- function(...) {
    paste0('<Relationships xmlns="', package, '/relationships">', ..., '</Relationships>')
  }
  relationship <- function(id, type, target, namespace = office) {
    paste0('<Relationship Id="', id, '" Type="', namespace, '/', type,
           '" Target="', target, '"/>')
  }
  indices <- docx_image_indices(x)
  media <- ""
  if (length(indices)) {
    images <- attr(x, "docx_images")[indices, , drop = FALSE]
    if (!all(grepl("[.](png|jpeg|gif)$", images$target)) || !all(file.exists(images$path))) {
      stop("Standalone Word images must be local PNG, JPEG, or GIF files.", call. = FALSE)
    }
    dir.create(file.path(root, "word", "media"))
    if (!all(file.copy(images$path, file.path(root, "word", images$target)))) {
      stop("Could not copy images into the Word document.", call. = FALSE)
    }
    media <- paste(relationship(images$id, "image", images$target), collapse = "")
  }

  write_part("[Content_Types].xml",
    '<Types xmlns="', package, '/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/>',
    '<Default Extension="png" ContentType="image/png"/>',
    '<Default Extension="jpeg" ContentType="image/jpeg"/>',
    '<Default Extension="gif" ContentType="image/gif"/>',
    '<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>',
    '<Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>',
    '<Override PartName="/word/settings.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml"/>',
    '<Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>',
    '</Types>')
  write_part("_rels/.rels",
    rels(relationship("rId1", "officeDocument", "word/document.xml"),
         relationship("rId2", "metadata/core-properties", "docProps/core.xml",
                      paste0(package, "/relationships"))))
  write_part("docProps/core.xml", '<cp:coreProperties xmlns:cp="', package, '/metadata/core-properties"/>')
  write_part("word/_rels/document.xml.rels",
    rels(relationship("rId1", "styles", "styles.xml"),
         relationship("rId2", "settings", "settings.xml"), media))
  # officer reads this part even when there are no custom settings.
  write_part("word/settings.xml", '<w:settings xmlns:w="', word, '"/>')
  write_part("word/styles.xml",
    '<w:styles xmlns:w="', word, '">',
    '<w:style w:type="paragraph" w:default="1" w:styleId="Normal">',
    '<w:name w:val="Normal"/><w:rPr><w:sz w:val="22"/></w:rPr></w:style>',
    '</w:styles>')
  write_part("word/document.xml",
    '<w:document xmlns:w="', word, '" xmlns:r="', office, '"><w:body>',
    docx_drawings(x, indices),
    '<w:p/><w:sectPr><w:pgSz w:w="12240" w:h="15840"/>',
    '<w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720" w:gutter="0"/>',
    '</w:sectPr></w:body></w:document>')
  docx_zip(root, archive)
  if (!file.copy(archive, output, overwrite = TRUE)) {
    stop("Could not write Word document to ", output, call. = FALSE)
  }
}
