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

.lmi_same <- function(actual, expected, tol = 1e-4) {
  a <- .lmi_normalize(actual)
  b <- .lmi_normalize(expected)
  isTRUE(all.equal(a, b, tolerance = tol, check.attributes = TRUE))
}

lmi_equiv_val <- function(expected_expr) {
  e <- get("e", parent.frame())
  expected <- eval(substitute(expected_expr), envir = globalenv())
  .lmi_same(e$val, expected)
}

lmi_var_equiv <- function(var_name, expected_expr) {
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  actual <- get(var_name, envir = globalenv(), inherits = FALSE)
  expected <- eval(substitute(expected_expr), envir = globalenv())
  .lmi_same(actual, expected)
}

lmi_var_is_df <- function(var_name, required_cols = NULL) {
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

lmi_file_created <- function(path_var) {
  if (!exists(path_var, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  p <- get(path_var, envir = globalenv(), inherits = FALSE)
  is.character(p) && length(p) == 1 && file.exists(p) && file.info(p)$size > 0
}
