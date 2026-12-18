# Small, deliberately bounded subset of TeX for editable Office equations.
# Preserve the original source verbatim when an expression is unsupported.
docx_math <- function(token, style) {
  delimiter <- if (startsWith(token, "$$")) 2L else 1L
  expr <- substr(token, delimiter + 1L, nchar(token) - delimiter)
  symbols <- c(
    alpha = "\u03b1", beta = "\u03b2", gamma = "\u03b3", delta = "\u03b4",
    epsilon = "\u03b5", zeta = "\u03b6", eta = "\u03b7", theta = "\u03b8",
    iota = "\u03b9", kappa = "\u03ba", lambda = "\u03bb", mu = "\u03bc",
    nu = "\u03bd", xi = "\u03be", pi = "\u03c0", rho = "\u03c1",
    sigma = "\u03c3", tau = "\u03c4", upsilon = "\u03c5", phi = "\u03c6",
    chi = "\u03c7", psi = "\u03c8", omega = "\u03c9", Delta = "\u0394",
    Sigma = "\u03a3", Omega = "\u03a9", Gamma = "\u0393", Phi = "\u03a6",
    pm = "\u00b1", times = "\u00d7", cdot = "\u22c5", le = "\u2264",
    ge = "\u2265", leq = "\u2264", geq = "\u2265", neq = "\u2260",
    approx = "\u2248", infty = "\u221e", sum = "\u2211", to = "\u2192"
  )
  tokens <- regmatches(expr, gregexpr(r"(\\text\{[^{}\\]*\}|\\[A-Za-z]+|\S)", expr, perl = TRUE))[[1]]
  pos <- 1L
  props <- docx_run_properties(style)
  run <- function(value, normal = FALSE) {
    paste0("<m:r>", if (normal) "<m:rPr><m:nor/></m:rPr>",
           if (nzchar(props)) paste0("<w:rPr>", props, "</w:rPr>"),
           "<m:t>", docx_escape(value), "</m:t></m:r>")
  }
  atom <- function(depth) {
    if (depth > 32L || pos > length(tokens)) stop("Missing operand")
    z <- tokens[pos]
    pos <<- pos + 1L
    if (z == "{") {
      value <- sequence_xml(depth + 1L)
      if (!isTRUE(tokens[pos] == "}")) stop("Unclosed group")
      pos <<- pos + 1L
      return(value)
    }
    if (startsWith(z, "\\text{")) {
      return(run(substr(z, 7L, nchar(z) - 1L), normal = TRUE))
    }
    accents <- c(hat = "\u0302", bar = "\u0305", tilde = "\u0303",
                 dot = "\u0307", ddot = "\u0308", vec = "\u20d7")
    if (startsWith(z, "\\") && substring(z, 2L) %in% names(accents)) {
      return(paste0('<m:acc><m:accPr><m:chr m:val="', accents[[substring(z, 2L)]],
                    '"/></m:accPr><m:e>', atom(depth + 1L), '</m:e></m:acc>'))
    }
    if (z == "\\frac") {
      numerator <- atom(depth + 1L)
      denominator <- atom(depth + 1L)
      return(paste0("<m:f><m:num>", numerator, "</m:num><m:den>", denominator, "</m:den></m:f>"))
    }
    if (z == "\\sqrt") {
      # An optional index changes the root. Preserve unsupported TeX intact.
      if (isTRUE(tokens[pos] == "[")) stop("Indexed radical")
      return(paste0('<m:rad><m:radPr><m:degHide m:val="1"/></m:radPr><m:deg/><m:e>',
                    atom(depth + 1L), "</m:e></m:rad>"))
    }
    if (startsWith(z, "\\")) z <- symbols[[substring(z, 2)]]
    if (z %in% c("}", "_", "^")) stop("Unexpected operator")
    run(z)
  }
  sequence_xml <- function(depth) {
    out <- character()
    while (pos <= length(tokens) && tokens[pos] != "}") {
      value <- atom(depth)
      sub <- sup <- NULL
      while (tokens[pos] %in% c("_", "^")) {
        op <- tokens[pos]
        pos <<- pos + 1L
        if (op == "_" && is.null(sub)) sub <- atom(depth) else
          if (op == "^" && is.null(sup)) sup <- atom(depth) else stop("Repeated script")
      }
      if (length(sub) || length(sup)) {
        tag <- if (!length(sub)) "sSup" else if (!length(sup)) "sSub" else "sSubSup"
        value <- paste0("<m:", tag, "><m:e>", value, "</m:e>",
                        if (length(sub)) paste0("<m:sub>", sub, "</m:sub>"),
                        if (length(sup)) paste0("<m:sup>", sup, "</m:sup>"),
                        "</m:", tag, ">")
      }
      out <- c(out, value)
    }
    paste(out, collapse = "")
  }
  tryCatch({
    xml <- sequence_xml(0L)
    if (!nzchar(xml) || pos <= length(tokens)) stop("Incomplete expression")
    paste0('<m:oMath xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math">',
           xml, "</m:oMath>")
  }, error = function(e) docx_run(token, style))
}
