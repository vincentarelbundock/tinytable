# Format numeric values with different formats
# digits check needs to be done here to avoid the other() formatting from ori, which zaps the original setting
format_vector_numeric <- function(
    vec,
    num_suffix,
    digits,
    num_mark_big,
    num_mark_dec,
    num_zero,
    num_fmt,
    num_zero_leading = TRUE,
    output_format = NULL,
    ...) {
  if (!is.numeric(vec) || is.null(digits)) {
    return(NULL)
  }

  # integer64 stores integer bits in doubles. formatC() reads the payload
  # directly and format.integer64() ignores big.mark. Group the exact text
  # and only use doubles for values we can safely scale.
  if (inherits(vec, "integer64")) {
    values <- format(vec)
    exact <- trimws(prettyNum(values, big.mark = num_mark_big, decimal.mark = num_mark_dec))
    if (!isTRUE(num_suffix) && !num_fmt %in% c("scientific", "engineering")) {
      return(exact)
    }
    safe <- !is.na(vec) & abs(vec) <= 2^53
    if (any(safe)) {
      exact[safe] <- format_vector_numeric(
        as.numeric(values[safe]), num_suffix, digits,
        num_mark_big, num_mark_dec, num_zero, num_fmt
      )
    }
    return(exact)
  }

  # numeric suffix
  if (isTRUE(num_suffix)) {
    out <- format_num_suffix(
      vec,
      digits = digits,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec,
      num_zero = num_zero,
      num_fmt = num_fmt
    )
  } else if (num_fmt == "engineering") {
    out <- format_engineering(vec, digits, num_zero, num_mark_dec)
    # non-integer numeric
  } else if (!isTRUE(check_integerish(vec))) {
    out <- format_non_integer_numeric(
      vec,
      digits = digits,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec,
      num_zero = num_zero,
      num_fmt = num_fmt
    )
    # integerish columns (including whole-number doubles) take a shortcut that
    # ignores `digits`, `num_zero`, and `num_mark_dec` unless num_fmt = "scientific"
  } else {
    out <- format_integer(
      vec,
      digits = digits,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec,
      num_zero = num_zero,
      num_fmt = num_fmt
    )
  }
  if (is.character(out)) {
    out <- trimws(out)
    if (!num_zero_leading) {
      # Check the displayed digits so rounding to zero or one keeps the integer part.
      fraction <- startsWith(out, paste0("0", num_mark_dec)) |
        startsWith(out, paste0("-0", num_mark_dec))
      drop <- fraction & grepl("[1-9]", out)
      out[drop] <- sub("^(-?)0", "\\1", out[drop])
      if (identical(output_format, "typst")) {
        out[drop] <- sub("^-", "\u2212", out[drop])
      }
    }
  }
  return(out)
}

# `digits` significant digits; column-wise when called on a vector, cell-wise
# when vapply()ed element by element. Shared by the "significant",
# "significant_cell", and num_suffix paths.
format_significant <- function(x, digits, num_zero, num_mark_big, num_mark_dec) {
  # format() requires at least one significant digit.
  if (digits == 0) {
    return(format_decimal(x, digits, num_zero, num_mark_big, num_mark_dec))
  }
  format(
    x,
    digits = digits,
    drop0trailing = !num_zero,
    big.mark = num_mark_big,
    decimal.mark = num_mark_dec,
    scientific = FALSE
  )
}

format_decimal <- function(vec, digits, num_zero, num_mark_big, num_mark_dec) {
  out <- formatC(
    vec,
    digits = digits,
    format = "f",
    drop0trailing = !num_zero,
    big.mark = num_mark_big,
    decimal.mark = num_mark_dec
  )
  # no signed zero: -0.0001 with digits = 2 must print "0.00"/"0", not "-0"
  dec <- gsub("(\\W)", "\\\\\\1", num_mark_dec)
  neg_zero <- grepl(paste0("^-0(", dec, "0*)?$"), out)
  out[neg_zero] <- sub("-", "", out[neg_zero], fixed = TRUE)
  return(out)
}

format_scientific <- function(vec, digits, num_zero, num_mark_big, num_mark_dec) {
  # formatC(drop0trailing = TRUE) can strip zeros from the exponent (#724).
  # The mantissa has one integer digit, so no grouping mark is needed.
  out <- formatC(vec, digits = digits, format = "e", decimal.mark = ".")
  if (!num_zero && digits > 0) {
    out <- sub("\\.?0+e", "e", out)
  }
  if (num_mark_dec != ".") {
    out <- sub(".", num_mark_dec, out, fixed = TRUE)
  }
  out
}

# sprintf() does not round exact decimal ties the same way on every platform:
# R on Windows formats numbers with its own printf, and does not turn 1015
# into "1.02e+03" as other systems do. Move exact ties to the even neighbour
# before printing and leave every other value untouched.
# `places` is the number of digits kept after the decimal point, and can be
# negative. `x` is a tie when 2 * x * 10^places is an odd integer. Since 5 is
# odd, y = x * 2^(places + 1) is then odd too, and a multiple of 5^-places when
# rounding left of the decimal point. Powers of 2 keep this arithmetic exact.
round_decimal_ties <- function(x, places) {
  y <- abs(x) * 2^(places + 1)
  y[is.na(y) | y >= 2^53] <- 0 # every double this large is an even integer
  tie <- y %% 2 == 1
  left <- tie & places < 0
  tie[left] <- y[left] %% 5^-places[left] == 0
  # the digit that is kept is even when y is 1 modulo 4: round toward zero
  half <- ifelse(y[tie] %% 4 == 1, -0.5, 0.5) * 10^-places[tie]
  x[tie] <- x[tie] + sign(x[tie]) * half
  x
}

format_engineering <- function(vec, digits, num_zero, num_mark_dec) {
  finite <- is.finite(vec)
  out <- character(length(vec))
  out[!finite] <- format(vec[!finite], trim = TRUE)
  if (!any(finite)) return(out)

  x <- as.numeric(vec[finite])
  x[x == 0] <- 0 # normalize negative zero
  # Find the decimal exponent without scaling the double. Round the original
  # value once, keeping enough digits to shift the decimal point by 0, 1 or 2.
  exponent <- as.integer(sub(".*e", "", sprintf("%.16e", x)))
  x <- round_decimal_ties(x, digits + exponent %% 3L - exponent)
  sci <- sprintf("%.*e", digits + exponent %% 3L, x)

  # Rounding can change the exponent, e.g. 999.999 becomes 1.00e+03.
  exponent <- as.integer(sub(".*e", "", sci))
  shift <- exponent %% 3L
  significant <- gsub("[^0-9]", "", sub("e.*", "", sci))
  # A carry from 9 to 10 or 99 to 100 needs an extra trailing zero.
  significant <- paste0(significant, "0")
  mantissa <- paste0(
    ifelse(startsWith(sci, "-"), "-", ""),
    substr(significant, 1L, shift + 1L),
    if (digits > 0) paste0(".", substr(significant, shift + 2L, shift + 1L + digits))
  )
  mantissa <- prettyNum(
    mantissa, drop0trailing = !num_zero, decimal.mark = num_mark_dec, input.d.mark = "."
  )
  out[finite] <- paste0(mantissa, sprintf("e%+03d", exponent - shift))
  out
}

format_num_suffix <- function(
    x,
    digits,
    num_mark_big,
    num_mark_dec,
    num_zero,
    num_fmt) {
  # tier 0 = no suffix; thresholds compare abs(x) with `>=` so exact powers
  # get the higher tier (1e6 -> "1M", not "1000K") and negatives abbreviate
  tier <- findInterval(abs(x), c(1e3, 1e6, 1e9, 1e12))
  # NA/NaN/Inf get no suffix and pass through format() untouched
  tier[!is.finite(x)] <- 0L
  scaled <- x / 1000^tier
  number <- vapply(
    scaled,
    format_significant,
    character(1),
    digits = digits,
    num_zero = num_zero,
    num_mark_big = num_mark_big,
    num_mark_dec = num_mark_dec
  )
  # Use the actual rounded output: format() can keep more digits than signif().
  suffix <- c("", "K", "M", "B", "T")
  thousand <- paste0("1", num_mark_big, "000")
  promote <- tier < length(suffix) - 1L & abs(scaled) >= 999.5 &
    number %in% c(thousand, paste0("-", thousand))
  tier[promote] <- tier[promote] + 1L
  number[promote] <- ifelse(scaled[promote] < 0, "-1", "1")
  paste0(number, suffix[tier + 1])
}

# Format non-integer numeric values
format_non_integer_numeric <- function(
    vec,
    digits,
    num_mark_big,
    num_mark_dec,
    num_zero,
    num_fmt) {
  if (num_fmt == "significant") {
    return(format_significant(
      vec,
      digits = digits,
      num_zero = num_zero,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec
    ))
  } else if (num_fmt == "significant_cell") {
    return(vapply(
      vec,
      format_significant,
      character(1),
      digits = digits,
      num_zero = num_zero,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec
    ))
  } else if (num_fmt == "decimal") {
    return(format_decimal(vec, digits, num_zero, num_mark_big, num_mark_dec))
  } else if (num_fmt == "scientific") {
    return(format_scientific(
      vec,
      digits = digits,
      num_zero = num_zero,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec
    ))
  }
  return(vec)
}

# Format integer values
format_integer <- function(
    vec,
    digits,
    num_mark_big,
    num_mark_dec,
    num_zero,
    num_fmt) {
  if (num_fmt == "scientific") {
    return(format_scientific(
      vec,
      digits = digits,
      num_zero = num_zero,
      num_mark_big = num_mark_big,
      num_mark_dec = num_mark_dec
    ))
  } else {
    return(format(vec, big.mark = num_mark_big, scientific = FALSE))
  }
}
