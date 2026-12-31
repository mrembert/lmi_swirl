# Custom answer tests for Lesson 3.
# Supports both |> and %>%, and uses immutable reference copies so accidental
# overwrites of laus_raw/acs_raw in globalenv() cannot corrupt answer tests.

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
  laus_ref <- getOption("lmi_swirl.l3_laus_ref")
  acs_ref <- getOption("lmi_swirl.l3_acs_ref")
  out_ref <- getOption("lmi_swirl.l3_out_file")
  if (!is.null(out_ref)) {
    ref$out_file <- out_ref
  }
  if (!is.null(laus_ref)) {
    ref$laus_raw <- laus_ref
    ref$laus_dec <- laus_ref |>
      dplyr::filter(period == "M12", measure_text == "unemployment rate") |>
      dplyr::mutate(county_fips = substr(area_code, 3, 7))
    ref$laus_clean <- ref$laus_dec |>
      dplyr::select(county_fips, area_text, unemp_rate = value)
  }
  if (!is.null(acs_ref)) {
    ref$acs_raw <- acs_ref
    ref$acs_clean <- acs_ref |>
      dplyr::select(GEOID, median_income = estimate)
  }
  if (!is.null(laus_ref) && !is.null(acs_ref)) {
    ref$lmi_joined <- ref$laus_clean |>
      dplyr::left_join(ref$acs_clean, by = c("county_fips" = "GEOID"))
    ref$lmi_tiered <- ref$lmi_joined |>
      dplyr::mutate(income_tier = ifelse(median_income >= 70000, "Higher Income", "Lower Income"))
    ref$tier_summary <- ref$lmi_tiered |>
      dplyr::group_by(income_tier) |>
      dplyr::summarize(counties = dplyr::n(), avg_unemp = mean(unemp_rate, na.rm = TRUE))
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

lmi_called_fn <- function(fn_name) {
  e <- get("e", parent.frame())
  expr_txt <- paste(deparse(e$expr), collapse = " ")
  grepl(paste0("\\b", fn_name, "\\s*\\("), expr_txt)
}

lmi_file_created <- function(path_var, expected_var = NULL) {
  ref <- .lmi_ref_env()
  p <- if (exists(path_var, envir = ref, inherits = FALSE)) {
    get(path_var, envir = ref, inherits = FALSE)
  } else if (exists(path_var, envir = globalenv(), inherits = FALSE)) {
    get(path_var, envir = globalenv(), inherits = FALSE)
  } else {
    return(FALSE)
  }
  if (!(is.character(p) && length(p) == 1 && file.exists(p) && file.info(p)$size > 0)) {
    return(FALSE)
  }
  if (!is.null(expected_var) && exists(expected_var, envir = ref, inherits = FALSE)) {
    expected <- get(expected_var, envir = ref, inherits = FALSE)
    written <- tryCatch(
      suppressMessages(readr::read_csv(p, show_col_types = FALSE, progress = FALSE)),
      error = function(err) NULL
    )
    return(!is.null(written) && .lmi_same(written, expected, ignore_col_order = TRUE))
  }
  TRUE
}

lmi_all <- function(...) {
  checks <- list(...)
  all(vapply(checks, isTRUE, logical(1)))
}
