nse_i_j <- function(x, i_expr, j_expr, pf, predicates = TRUE) {
  if (!inherits(x, "tinytable")) {
    # `pf` is the frame of the user's call (e.g., format_tt() on a plain data
    # frame). Evaluating in parent.frame() here would look up variables in
    # nse_i_j()'s caller instead, where user-defined objects do not exist.
    i <- eval(i_expr, pf)
    if (is.data.frame(x)) {
      j <- nse_j(x, j_expr, pf, predicates)
    } else {
      j <- eval(j_expr, pf)
      if (isTRUE(check_atomic_vector(x)) && (is.function(i) || is.function(j))) {
        x <- data.frame(tinytable = x)
        if (is.function(j)) j <- predicate_columns(j, x, j_expr)
      }
    }
    if (predicates && is.function(i)) i <- which(predicate_rows(i, x, i_expr))
    return(list(i = i, j = j))
  }

  # Build a data mask only for predicates the caller could not resolve.
  # Typed columns prevent lexicographic numeric comparisons in @data_body.
  i <- tryCatch(eval(i_expr, pf), error = function(e) {
    values <- as.list(x@data_body)
    if (nrow(x@data) == nrow(x@data_body)) {
      for (nm in intersect(names(values), colnames(x@data))) {
        values[[nm]] <- x@data[[nm]]
      }
    }
    values <- c(values, list(groupi = x@group_index_i))
    eval(i_expr, values[names(values) != ""], enclos = pf)
  })

  if (predicates && is.function(i)) {
    i <- predicate_rows(i, x@data, i_expr)
  }
  if (is.logical(i) && !is.matrix(i) && length(i) == nrow(x@data_body)) {
    i <- which(i)
    # A logical predicate is evaluated against the data rows of @data_body,
    # which does not (yet) include the label rows inserted by group_tt():
    # those are only merged into @data_body by rbind_body_groupi() at build
    # time. Numeric `i`, however, is interpreted in final-table coordinates
    # when the lazy style/format/plot calls are resolved. Mark
    # predicate-derived indices so lazy consumers can remap them through
    # @index_body (see nse_remap_i()).
    attr(i, "tt_nse_data_rows") <- TRUE
  }

  list(i = i, j = nse_j(x@data, j_expr, pf, predicates))
}

nse_j <- function(data, j_expr, pf, predicates) {
  j <- tryCatch(eval(j_expr, pf), error = function(e) NULL)

  # Bare symbols refer to source columns, even after display labels change.
  # Quoted selectors are resolved against the labels in sanitize_j().
  if (predicates && is.function(j)) {
    return(predicate_columns(j, data, j_expr))
  }
  # c(mean, sum) evaluates to a list of functions if both names exist.
  combine <- is.call(j_expr) && identical(j_expr[[1L]], as.name("c"))
  functions <- predicates && combine && is.list(j) && all(vapply(j, is.function, logical(1)))
  if (!is.null(j_expr) && (is.null(j) || functions)) {
    syms <- if (combine) {
      as.list(j_expr[-1L])
    } else {
      list(j_expr)
    }
    data_names <- colnames(data)
    if (length(syms) && all(vapply(syms, function(s) {
      is.symbol(s) && as.character(s) %in% data_names
    }, logical(1)))) {
      j <- column_positions(vapply(syms, as.character, character(1)), data_names)
    } else if (is.null(j)) {
      j <- eval(j_expr, pf)
    }
  }

  j
}


# Row predicates follow existing logical NSE semantics: NA rows are skipped.
predicate_rows <- function(fn, data, expr) {
  if (is.symbol(expr) && as.character(expr) %in% names(data)) {
    stop("Ambiguous `i` function and column name. Qualify or wrap the function.", call. = FALSE)
  }
  keep <- fn(data)
  if (!is.logical(keep) || !is.null(dim(keep)) || length(keep) != nrow(data)) {
    stop("An `i` function must return one logical value per row.", call. = FALSE)
  }
  unname(keep)
}

predicate_columns <- function(fn, data, expr) {
  # Qualify a same-named function (e.g. base::is.numeric) to disambiguate.
  if (is.symbol(expr) && as.character(expr) %in% names(data)) {
    return(column_positions(as.character(expr), names(data)))
  }
  which(vapply(data, function(column) {
    keep <- fn(column)
    if (!is.logical(keep) || !is.null(dim(keep)) || length(keep) != 1L || is.na(keep)) {
      stop("A `j` function must return one non-missing logical value per column.", call. = FALSE)
    }
    keep
  }, logical(1), USE.NAMES = FALSE))
}

# Remap row indices produced by an NSE predicate in nse_i_j() from data-row
# coordinates (rows of the pre-group @data_body) to final-table coordinates,
# using @index_body. @index_body is computed by build_tt() before any lazy
# call is resolved, so this must only be called at lazy-evaluation time
# (style_tt_lazy(), format_tt_lazy(), plot_tt_lazy()). This is correct
# regardless of whether group_tt() was called before or after the styling
# call: group_tt() never modifies @data_body eagerly, so predicates always
# see data rows only. When the table has no group rows, @index_body is the
# identity mapping and this is a no-op. Unmarked `i` is returned unchanged.
nse_remap_i <- function(i, x) {
  if (isTRUE(attr(i, "tt_nse_data_rows")) && length(x@index_body) > 0) {
    i <- x@index_body[as.vector(i, mode = "integer")]
  }
  return(i)
}
