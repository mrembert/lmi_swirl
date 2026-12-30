# Custom answer tests for Lesson 2.
# Supports both |> and %>%, and works identically with live or bundled fallback data.

.lmi_normalize <- function(x) {
  if (inherits(x, "data.frame")) {
    if (requireNamespace("dplyr", quietly = TRUE)) {
      x <- dplyr::ungroup(x)
    }
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    rownames(x) <- NULL
  }
  x
}

.lmi_same <- function(actual, expected, tol = 1e-4, ignore_col_order = FALSE) {
  a <- .lmi_normalize(actual)
  b <- .lmi_normalize(expected)
  if (ignore_col_order && is.data.frame(a) && is.data.frame(b)) {
    if (!setequal(names(a), names(b))) return(FALSE)
    a <- a[, names(b), drop = FALSE]
  }
  isTRUE(all.equal(a, b, tolerance = tol, check.attributes = TRUE))
}

.lmi_assigned_var <- function(expr, var_name) {
  if (!is.call(expr) || length(expr) < 3) return(FALSE)
  op <- as.character(expr[[1]])
  if (op %in% c("<-", "=", "<<-")) {
    lhs <- expr[[2]]
    if (is.symbol(lhs) && identical(as.character(lhs), var_name)) return(TRUE)
    if (is.character(lhs) && identical(lhs, var_name)) return(TRUE)
  }
  FALSE
}

lmi_equiv_val <- function(expected_expr, ignore_col_order = FALSE) {
  e <- get("e", parent.frame())
  expected <- eval(substitute(expected_expr), envir = globalenv())
  .lmi_same(e$val, expected, ignore_col_order = ignore_col_order)
}

lmi_var_equiv <- function(var_name, expected_expr, ignore_col_order = FALSE) {
  e <- get("e", parent.frame())
  if (!.lmi_assigned_var(e$expr, var_name)) {
    return(FALSE)
  }
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  actual <- get(var_name, envir = globalenv(), inherits = FALSE)
  expected <- eval(substitute(expected_expr), envir = globalenv())
  .lmi_same(actual, expected, ignore_col_order = ignore_col_order)
}

lmi_var_is_df <- function(var_name, required_cols = NULL) {
  e <- get("e", parent.frame())
  if (!.lmi_assigned_var(e$expr, var_name)) {
    return(FALSE)
  }
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  obj <- get(var_name, envir = globalenv(), inherits = FALSE)
  if (!inherits(obj, "data.frame") || nrow(obj) == 0) {
    return(FALSE)
  }
  if (!is.null(required_cols) && !all(required_cols %in% names(obj))) {
    return(FALSE)
  }
  TRUE
}

lmi_called_fn <- function(fn_name) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(paste0("\\b", fn_name, "\\s*\\("), expr_txt)
}

lmi_file_created <- function(path_var, expected_var = NULL) {
  if (!exists(path_var, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  p <- get(path_var, envir = globalenv(), inherits = FALSE)
  if (!(is.character(p) && length(p) == 1 && file.exists(p) && file.info(p)$size > 0)) {
    return(FALSE)
  }
  if (!is.null(expected_var) && exists(expected_var, envir = globalenv(), inherits = FALSE)) {
    expected <- get(expected_var, envir = globalenv(), inherits = FALSE)
    written <- tryCatch(
      suppressMessages(readr::read_csv(p, show_col_types = FALSE, progress = FALSE)),
      error = function(err) NULL
    )
    return(!is.null(written) && .lmi_same(written, expected))
  }
  TRUE
}

lmi_all <- function(...) {
  checks <- list(...)
  all(vapply(checks, isTRUE, logical(1)))
}
