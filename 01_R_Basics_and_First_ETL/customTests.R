# Custom answer tests for Lesson 1.
# Value-based comparisons make all piped questions accept both |> and %>%.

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

.lmi_ref_env <- function() {
  ref <- new.env(parent = globalenv())
  laus_ref <- getOption("lmi_swirl.l1_laus")
  if (!is.null(laus_ref)) {
    ref$laus_sample <- laus_ref
    ref$dec_laus <- dplyr::filter(laus_ref, period == "M12")
  }
  ref
}

.lmi_extract_assigned_var <- function(expr) {
  if (!is.call(expr) || length(expr) < 3) return(NULL)
  op <- as.character(expr[[1]])
  if (op %in% c("<-", "=", "<<-")) {
    lhs <- expr[[2]]
    if (is.symbol(lhs)) return(as.character(lhs))
    if (is.character(lhs) && length(lhs) == 1) return(lhs)
  }
  NULL
}

.lmi_assigned_var <- function(expr, var_name) {
  identical(.lmi_extract_assigned_var(expr), var_name)
}

.lmi_notify_wrong_assignment <- function(expected_var, actual_var, rhs_ok) {
  if (!is.null(actual_var)) {
    if (isTRUE(rhs_ok)) {
      cat("\n| Almost! Your code on the right of <- is correct, but you assigned it to `",
          actual_var, "` instead of `", expected_var, "`.\n", sep = "")
    } else {
      cat("\n| Check your assignment target: you assigned to `",
          actual_var, "`, but this step asks you to save to `", expected_var, "`.\n", sep = "")
    }
  } else if (isTRUE(rhs_ok)) {
    cat("\n| Almost! Your code is correct, but you didn't save it. Assign the result to `",
        expected_var, "` using `", expected_var, " <- ...`.\n", sep = "")
  }
}

.lmi_is_strict_numeric_col <- function(actual, col_name) {
  is.data.frame(actual) && col_name %in% names(actual) && is.numeric(actual[[col_name]])
}

lmi_equiv_val <- function(expected_expr, ignore_col_order = FALSE) {
  e <- get("e", parent.frame())
  expected <- eval(substitute(expected_expr), envir = .lmi_ref_env())
  .lmi_same(e$val, expected, ignore_col_order = ignore_col_order)
}

lmi_var_equiv <- function(var_name, expected_expr, ignore_col_order = FALSE) {
  e <- get("e", parent.frame())
  expected <- eval(substitute(expected_expr), envir = .lmi_ref_env())
  if (!.lmi_assigned_var(e$expr, var_name)) {
    actual_var <- .lmi_extract_assigned_var(e$expr)
    rhs_ok <- .lmi_same(e$val, expected, ignore_col_order = ignore_col_order)
    .lmi_notify_wrong_assignment(var_name, actual_var, rhs_ok)
    return(FALSE)
  }
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  actual <- get(var_name, envir = globalenv(), inherits = FALSE)
  .lmi_same(actual, expected, ignore_col_order = ignore_col_order)
}

lmi_called_fn <- function(fn_name) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(paste0("\\b", fn_name, "\\s*\\("), expr_txt)
}

lmi_uses_var <- function(var_name) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(paste0("\\b", var_name, "\\b"), expr_txt)
}

lmi_not_string_filter <- function() {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  !grepl('["\']0?\\.05["\']', expr_txt)
}

lmi_is_help <- function(topic = NULL) {
  e <- get("e", parent.frame())
  if (!inherits(e$val, "help_files_with_topic")) return(FALSE)
  if (!is.null(topic)) {
    return(identical(attr(e$val, "topic"), topic))
  }
  TRUE
}

lmi_all <- function(...) {
  checks <- list(...)
  all(vapply(checks, isTRUE, logical(1)))
}
