# Custom answer tests for Lesson 3.
# Value-based comparisons make all piped questions accept both |> and %>%.
# spec/problems attributes added by readr are stripped so comparisons focus on data & types.

.lmi_normalize <- function(x) {
  if (inherits(x, "data.frame")) {
    if (requireNamespace("dplyr", quietly = TRUE)) {
      x <- dplyr::ungroup(x)
    }
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    rownames(x) <- NULL
    attr(x, "spec") <- NULL
    attr(x, "problems") <- NULL
  }
  x
}

.lmi_same <- function(actual, expected, tol = 1e-4) {
  a <- .lmi_normalize(actual)
  b <- .lmi_normalize(expected)
  isTRUE(all.equal(a, b, tolerance = tol, check.attributes = TRUE))
}

.lmi_ref_env <- function() {
  ref <- new.env(parent = globalenv())
  csv_ref <- getOption("lmi_swirl.l2_csv_path")
  excel_ref <- getOption("lmi_swirl.l2_excel_path")
  if (!is.null(csv_ref)) ref$csv_path <- csv_ref
  if (!is.null(excel_ref)) ref$excel_path <- excel_ref
  ref
}

.lmi_eval_quiet <- function(expr) {
  old_prog <- options(readr.show_progress = FALSE, readr.show_col_types = FALSE)
  on.exit(options(old_prog), add = TRUE)
  suppressMessages(suppressWarnings(eval(expr, envir = .lmi_ref_env())))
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

lmi_equiv_val <- function(expected_expr) {
  e <- get("e", parent.frame())
  expected <- tryCatch(.lmi_eval_quiet(substitute(expected_expr)), error = function(err) NULL)
  if (is.null(expected)) return(FALSE)
  .lmi_same(e$val, expected)
}

lmi_var_equiv <- function(var_name, expected_expr) {
  e <- get("e", parent.frame())
  expected <- tryCatch(.lmi_eval_quiet(substitute(expected_expr)), error = function(err) NULL)
  if (is.null(expected)) return(FALSE)
  if (!.lmi_assigned_var(e$expr, var_name)) {
    actual_var <- .lmi_extract_assigned_var(e$expr)
    rhs_ok <- .lmi_same(e$val, expected)
    .lmi_notify_wrong_assignment(var_name, actual_var, rhs_ok)
    return(FALSE)
  }
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  actual <- get(var_name, envir = globalenv(), inherits = FALSE)
  .lmi_same(actual, expected)
}

lmi_var_is_df <- function(var_name, required_cols = NULL) {
  e <- get("e", parent.frame())
  if (!.lmi_assigned_var(e$expr, var_name)) {
    actual_var <- .lmi_extract_assigned_var(e$expr)
    rhs_ok <- inherits(e$val, "data.frame") && nrow(e$val) > 0 &&
      (is.null(required_cols) || all(required_cols %in% names(e$val)))
    .lmi_notify_wrong_assignment(var_name, actual_var, rhs_ok)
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

lmi_var_col_type <- function(var_name, col_name, expected_class) {
  if (!exists(var_name, envir = globalenv(), inherits = FALSE)) {
    return(FALSE)
  }
  obj <- get(var_name, envir = globalenv(), inherits = FALSE)
  if (!inherits(obj, "data.frame") || !(col_name %in% names(obj))) {
    return(FALSE)
  }
  inherits(obj[[col_name]], expected_class)
}

lmi_called_fn <- function(fn_name) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(paste0("\\b", fn_name, "\\s*\\("), expr_txt)
}

lmi_expr_has <- function(pattern) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(pattern, expr_txt)
}

lmi_no_assign <- function() {
  e <- get("e", parent.frame())
  if (!is.call(e$expr)) return(TRUE)
  op <- as.character(e$expr[[1]])
  !(op %in% c("<-", "=", "<<-"))
}

lmi_all <- function(...) {
  checks <- list(...)
  all(vapply(checks, isTRUE, logical(1)))
}
