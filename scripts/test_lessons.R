#!/usr/bin/env Rscript
# Automated end-to-end validator for all lessons listed in MANIFEST.
# Verifies YAML parsing, initLesson.R loading (both local env and globalenv),
# every cmd_question/mult_question (testing both |> and %>% variants),
# negative/newbie mistake regression checks, and .swc installability if present.

suppressPackageStartupMessages({
  library(yaml)
})

run_tests <- function() {
  manifest <- trimws(readLines("MANIFEST", warn = FALSE))
  manifest <- manifest[nzchar(manifest)]
  stopifnot(length(manifest) > 0)

  # Minimal omnitest shim for standalone verification without interactive swirl()
  omnitest <- function(correctExpr = NULL, correctVal = NULL, strict = FALSE, eval_for_class = NA) {
    e <- get("e", parent.frame())
    if (!is.null(correctVal)) {
      return(identical(e$val, correctVal))
    }
    if (!is.null(correctExpr)) {
      expected <- parse(text = correctExpr)[[1]]
      return(identical(deparse(e$expr), deparse(expected)))
    }
    TRUE
  }

  failures <- 0L
  test_envs <- list()

  for (lesson in manifest) {
    cat("\n=== Testing lesson:", lesson, "===\n")
    yaml_path <- file.path(lesson, "lesson.yaml")
    init_path <- file.path(lesson, "initLesson.R")
    tests_path <- file.path(lesson, "customTests.R")

    stopifnot(file.exists(yaml_path), file.exists(init_path), file.exists(tests_path))

    # Clean globalenv objects from previous lesson
    rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())

    # Verify initLesson.R also works safely when sourced into globalenv() (local = FALSE)
    source(init_path, local = FALSE)
    rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())

    # Now source into a local env (as swirl does) and load customTests.R
    source(init_path, local = new.env(parent = globalenv()))
    test_env <- new.env(parent = globalenv())
    test_env$omnitest <- omnitest
    source(tests_path, local = test_env)
    test_envs[[lesson]] <- test_env

    items <- yaml::read_yaml(yaml_path)
    stopifnot(is.list(items), length(items) > 1, identical(items[[1]]$Class, "meta"))

    q_num <- 0L
    for (idx in seq_along(items)) {
      item <- items[[idx]]
      cls <- item$Class

      if (identical(cls, "mult_question")) {
        q_num <- q_num + 1L
        choices <- trimws(strsplit(item$AnswerChoices, ";", fixed = TRUE)[[1]])
        if (!(item$CorrectAnswer %in% choices)) {
          cat("  [FAIL] Q", q_num, ": CorrectAnswer not in AnswerChoices\n", sep = "")
          failures <- failures + 1L
        } else {
          cat("  [PASS] Q", q_num, " (mult_question)\n", sep = "")
        }
      } else if (identical(cls, "cmd_question")) {
        q_num <- q_num + 1L
        ans_str <- item$CorrectAnswer
        test_str <- item$AnswerTests

        # Run with native pipe |> (as authored)
        expr <- parse(text = ans_str)[[1]]
        val <- eval(expr, envir = globalenv())
        eval_env <- new.env(parent = test_env)
        eval_env$e <- list(expr = expr, val = val)
        ok_native <- isTRUE(eval(parse(text = test_str)[[1]], envir = eval_env))

        if (!ok_native) {
          cat("  [FAIL] Q", q_num, " (|>): ", ans_str, "\n", sep = "")
          failures <- failures + 1L
        } else {
          cat("  [PASS] Q", q_num, " (cmd_question)\n", sep = "")
        }

        # Also verify magrittr %>% compatibility if the answer uses |>
        if (grepl("\\|>", ans_str) && requireNamespace("dplyr", quietly = TRUE)) {
          ans_magrittr <- gsub("\\|>", "%>%", ans_str)
          expr_m <- parse(text = ans_magrittr)[[1]]
          val_m <- eval(expr_m, envir = globalenv())
          eval_env_m <- new.env(parent = test_env)
          eval_env_m$e <- list(expr = expr_m, val = val_m)
          ok_m <- isTRUE(eval(parse(text = test_str)[[1]], envir = eval_env_m))
          if (!ok_m) {
            cat("  [FAIL] Q", q_num, " (%>% compatibility): ", ans_magrittr, "\n", sep = "")
            failures <- failures + 1L
          }
        }
      }
    }
  }

  # --- Regression checks for common newbie false accepts / false rejects ---
  cat("\n=== Running newbie regression checks ===\n")
  check_case <- function(label, lesson, ans_str, test_str, expect_pass) {
    eval_env <- new.env(parent = test_envs[[lesson]])
    expr <- parse(text = ans_str)[[1]]
    val <- eval(expr, envir = globalenv())
    eval_env$e <- list(expr = expr, val = val)
    actual <- isTRUE(eval(parse(text = test_str)[[1]], envir = eval_env))
    if (identical(actual, expect_pass)) {
      cat("  [PASS] ", label, " -> ", actual, "\n", sep = "")
    } else {
      cat("  [FAIL] ", label, " -> expected ", expect_pass, ", got ", actual, "\n", sep = "")
      failures <<- failures + 1L
    }
  }

  # Lesson 1 checks
  rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())
  source("01_R_Basics_and_First_ETL/initLesson.R", local = new.env(parent = globalenv()))
  assign("county_ur", 0.042, envir = globalenv())
  assign("dec_laus", dplyr::filter(laus_sample, period == "M12"), envir = globalenv())
  check_case("L1 stale county_ur + 1 + 1 rejected", "01_R_Basics_and_First_ETL",
             "1 + 1", 'lmi_var_equiv("county_ur", 4200 / 100000)', FALSE)
  check_case("L1 space-in-arrow rejected", "01_R_Basics_and_First_ETL",
             "county_ur < - 4200 / 100000", 'lmi_var_equiv("county_ur", 4200 / 100000)', FALSE)
  check_case("L1 bare 0.042 rejected on Q2", "01_R_Basics_and_First_ETL",
             "0.042", 'lmi_all(lmi_equiv_val(0.042), lmi_uses_var("county_ur"))', FALSE)
  check_case("L1 bare laus_sample rejected on glimpse Q3", "01_R_Basics_and_First_ETL",
             "laus_sample", 'lmi_all(lmi_called_fn("glimpse"), lmi_equiv_val(laus_sample))', FALSE)
  check_case("L1 string '0.05' rejected on filter Q7", "01_R_Basics_and_First_ETL",
             'laus_sample |> filter(period == "M12", unemployment_rate >= "0.05")',
             'lmi_all(lmi_equiv_val(laus_sample |> filter(period == "M12", unemployment_rate >= 0.05)), lmi_not_string_filter())', FALSE)
  check_case("L1 reordered select() accepted", "01_R_Basics_and_First_ETL",
             "laus_sample |> select(fips, area_name, labor_force, unemployment_rate)",
             "lmi_equiv_val(laus_sample |> select(area_name, fips, labor_force, unemployment_rate), ignore_col_order = TRUE)", TRUE)
  check_case("L1 capstone bypassing filter() via dec_laus rejected", "01_R_Basics_and_First_ETL",
             "dec_laus |> select(area_name, labor_force, unemployment_rate) |> arrange(desc(unemployment_rate)) |> head(5)",
             'lmi_all(lmi_called_fn("filter"), lmi_equiv_val(laus_sample |> filter(period == "M12") |> select(area_name, labor_force, unemployment_rate) |> arrange(desc(unemployment_rate)) |> head(5), ignore_col_order = TRUE))', FALSE)

  # Lesson 2 checks (Reading CSV and Excel Files)
  rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())
  source("02_Reading_CSV_and_Excel_Files/initLesson.R", local = new.env(parent = globalenv()))
  assign("qcew_raw", suppressMessages(readr::read_csv(csv_path, show_col_types = FALSE, progress = FALSE)), envir = globalenv())
  check_case("L2 base read.csv() rejected on Q2", "02_Reading_CSV_and_Excel_Files",
             "qcew_raw <- read.csv(csv_path)",
             'lmi_all(lmi_called_fn("read_csv"), lmi_var_equiv("qcew_raw", read_csv(csv_path)))', FALSE)
  check_case("L2 bare qcew_raw rejected on glimpse Q3", "02_Reading_CSV_and_Excel_Files",
             "qcew_raw", 'lmi_all(lmi_called_fn("glimpse"), lmi_equiv_val(qcew_raw))', FALSE)
  check_case("L2 omitted col_types rejected on Q5", "02_Reading_CSV_and_Excel_Files",
             'qcew_clean <- read_csv(csv_path, na = c("", "NA", "*"))',
             'lmi_all(lmi_called_fn("read_csv"), lmi_expr_has("col_types\\\\s*="), lmi_expr_has("(\\\\bfips\\\\s*=|col_types\\\\s*=\\\\s*[\\"\']c)"), lmi_var_equiv("qcew_clean", read_csv(csv_path, col_types = cols(fips = col_character()), na = c("", "NA", "*"))))', FALSE)
  check_case("L2 wrong-case FIPS rejected on Q5", "02_Reading_CSV_and_Excel_Files",
             'qcew_clean <- suppressWarnings(read_csv(csv_path, col_types = cols(FIPS = col_character()), na = c("", "NA", "*")))',
             'lmi_all(lmi_called_fn("read_csv"), lmi_expr_has("col_types\\\\s*="), lmi_expr_has("(\\\\bfips\\\\s*=|col_types\\\\s*=\\\\s*[\\"\']c)"), lmi_var_equiv("qcew_clean", read_csv(csv_path, col_types = cols(fips = col_character()), na = c("", "NA", "*"))))', FALSE)
  check_case("L2 compact col_types='cccdd' accepted on Q5", "02_Reading_CSV_and_Excel_Files",
             'qcew_clean <- read_csv(csv_path, col_types = "cccdd", na = c("", "NA", "*"))',
             'lmi_all(lmi_called_fn("read_csv"), lmi_expr_has("col_types\\\\s*="), lmi_expr_has("(\\\\bfips\\\\s*=|col_types\\\\s*=\\\\s*[\\"\']c)"), lmi_var_equiv("qcew_clean", read_csv(csv_path, col_types = cols(fips = col_character()), na = c("", "NA", "*"))))', TRUE)
  check_case("L2 na='*' alone rejected because of blank cell on Q5", "02_Reading_CSV_and_Excel_Files",
             'qcew_clean <- read_csv(csv_path, col_types = cols(fips = col_character()), na = "*")',
             'lmi_all(lmi_called_fn("read_csv"), lmi_expr_has("col_types\\\\s*="), lmi_expr_has("(\\\\bfips\\\\s*=|col_types\\\\s*=\\\\s*[\\"\']c)"), lmi_var_equiv("qcew_clean", read_csv(csv_path, col_types = cols(fips = col_character()), na = c("", "NA", "*"))))', FALSE)
  check_case("L2 skip = 2 rejected on Q12", "02_Reading_CSV_and_Excel_Files",
             'industry_clean <- read_excel(excel_path, sheet = "Industry_Summary", skip = 2)',
             'lmi_all(lmi_called_fn("read_excel"), lmi_expr_has("skip\\\\s*=\\\\s*3"), lmi_var_equiv("industry_clean", read_excel(excel_path, sheet = "Industry_Summary", skip = 3)))', FALSE)
  check_case("L2 assignment rejected on Industry_Summary preview Q10", "02_Reading_CSV_and_Excel_Files",
             'county_xl <- read_excel(excel_path, sheet = "Industry_Summary")',
             'lmi_all(lmi_no_assign(), lmi_called_fn("read_excel"), lmi_equiv_val(read_excel(excel_path, sheet = "Industry_Summary")))', FALSE)

  # Lesson 3 checks (Pulling and Joining LMI Data)
  rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())
  source("03_Pulling_and_Joining_LMI_Data/initLesson.R", local = new.env(parent = globalenv()))
  assign("laus_raw", fetch_laus_safe("OH"), envir = globalenv())
  assign("acs_raw", fetch_acs_safe("OH"), envir = globalenv())
  assign("laus_dec", laus_raw |> dplyr::filter(period == "M12", measure_text == "unemployment rate") |> dplyr::mutate(county_fips = substr(area_code, 3, 7)), envir = globalenv())
  assign("laus_clean", laus_dec |> dplyr::select(county_fips, area_text, unemp_rate = value), envir = globalenv())
  assign("acs_clean", acs_raw |> dplyr::select(GEOID, median_income = estimate), envir = globalenv())
  assign("lmi_joined", laus_clean |> dplyr::left_join(acs_clean, by = c("county_fips" = "GEOID")), envir = globalenv())
  assign("lmi_tiered", lmi_joined |> dplyr::mutate(income_tier = ifelse(median_income >= 70000, "Higher Income", "Lower Income")), envir = globalenv())
  assign("tier_summary", lmi_tiered |> dplyr::group_by(income_tier) |> dplyr::summarize(counties = dplyr::n(), avg_unemp = mean(unemp_rate, na.rm = TRUE)), envir = globalenv())
  check_case("L3 bare laus_raw rejected on glimpse Q2", "03_Pulling_and_Joining_LMI_Data",
             "laus_raw", 'lmi_all(lmi_called_fn("glimpse"), lmi_equiv_val(laus_raw))', FALSE)
  check_case("L3 reordered select() accepted on acs_clean", "03_Pulling_and_Joining_LMI_Data",
             "acs_clean <- acs_raw |> select(median_income = estimate, GEOID)",
             'lmi_var_equiv("acs_clean", acs_raw |> select(GEOID, median_income = estimate), ignore_col_order = TRUE)', TRUE)
  check_case("L3 reordered summarize() columns accepted on tier_summary", "03_Pulling_and_Joining_LMI_Data",
             "tier_summary <- lmi_tiered |> group_by(income_tier) |> summarize(avg_unemp = mean(unemp_rate, na.rm = TRUE), counties = n())",
             'lmi_var_equiv("tier_summary", lmi_tiered |> group_by(income_tier) |> summarize(counties = n(), avg_unemp = mean(unemp_rate, na.rm = TRUE)), ignore_col_order = TRUE)', TRUE)
  check_case("L3 write.csv() rejected on write_csv", "03_Pulling_and_Joining_LMI_Data",
             "write.csv(tier_summary, out_file)",
             'lmi_all(lmi_called_fn("write_csv"), lmi_file_created("out_file", "tier_summary"))', FALSE)
  check_case("L3 unquoted fetch_laus_safe(OH) errors", "03_Pulling_and_Joining_LMI_Data",
             "tryCatch({ fetch_laus_safe(OH); FALSE }, error = function(e) TRUE)",
             "lmi_equiv_val(TRUE)", TRUE)
  # Verify wrong/missing assignment target produces targeted feedback
  check_msg_case <- function(label, lesson, ans_str, test_str, expected_pattern) {
    eval_env <- new.env(parent = test_envs[[lesson]])
    expr <- parse(text = ans_str)[[1]]
    val <- eval(expr, envir = globalenv())
    eval_env$e <- list(expr = expr, val = val)
    out <- paste(capture.output({
      res <- isTRUE(eval(parse(text = test_str)[[1]], envir = eval_env))
    }), collapse = "\n")
    if (!res && grepl(expected_pattern, out)) {
      cat("  [PASS] ", label, "\n", sep = "")
    } else {
      cat("  [FAIL] ", label, " -> res=", res, ", out=", out, "\n", sep = "")
      failures <<- failures + 1L
    }
  }
  check_msg_case("L3 missing assignment target on laus_clean", "03_Pulling_and_Joining_LMI_Data",
                 "laus_dec |> select(county_fips, area_text, unemp_rate = value)",
                 'lmi_var_equiv("laus_clean", laus_dec |> select(county_fips, area_text, unemp_rate = value), ignore_col_order = TRUE)',
                 "didn't save it.*`laus_clean`")
  check_msg_case("L3 wrong assignment target laus_dec instead of laus_clean", "03_Pulling_and_Joining_LMI_Data",
                 "laus_dec <- laus_dec |> select(county_fips, area_text, unemp_rate = value)",
                 'lmi_var_equiv("laus_clean", laus_dec |> select(county_fips, area_text, unemp_rate = value), ignore_col_order = TRUE)',
                 "assigned it to `laus_dec` instead of `laus_clean`")

  # Verify corrupted laus_raw in globalenv() does not break immutable reference test
  assign("laus_raw", tibble::tibble(x = 1), envir = globalenv())
  check_case("L3 corrupted globalenv laus_raw still rejected against immutable ref", "03_Pulling_and_Joining_LMI_Data",
             "laus_dec <- laus_raw",
             'lmi_var_equiv("laus_dec", laus_raw |> filter(period == "M12", measure_text == "unemployment rate") |> mutate(county_fips = substr(area_code, 3, 7)))', FALSE)

  # Lesson 1 wrong assignment target check (in clean L1 env)
  rm(list = ls(envir = globalenv(), all.names = TRUE), envir = globalenv())
  source("01_R_Basics_and_First_ETL/initLesson.R", local = new.env(parent = globalenv()))
  check_msg_case("L1 wrong assignment target on dec_laus", "01_R_Basics_and_First_ETL",
                 'laus_sample <- laus_sample |> filter(period == "M12")',
                 'lmi_var_equiv("dec_laus", laus_sample |> filter(period == "M12"))',
                 "assigned it to `laus_sample` instead of `dec_laus`")

  # --- Verify .swc unpack compatibility if dist/lmi_swirl.swc exists ---
  swc_path <- file.path("dist", "lmi_swirl.swc")
  if (file.exists(swc_path) && requireNamespace("swirl", quietly = TRUE)) {
    cat("\n=== Testing .swc archive ===\n")
    tmp_dir <- tempfile("swc_check_")
    dir.create(tmp_dir)
    ok_swc <- tryCatch({
      swirl:::unpack_course(swc_path, tmp_dir, force = TRUE)
      TRUE
    }, error = function(err) {
      cat("  [FAIL] swirl:::unpack_course failed: ", conditionMessage(err), "\n", sep = "")
      FALSE
    })
    unlink(tmp_dir, recursive = TRUE)
    if (ok_swc) {
      cat("  [PASS] dist/lmi_swirl.swc unpacked cleanly with swirl:::unpack_course()\n")
    } else {
      failures <- failures + 1L
    }
  }

  cat("\n=== Summary ===\n")
  if (failures > 0L) {
    stop("Validation failed with ", failures, " failure(s).")
  }
  cat("All lessons, regression checks, and .swc verification passed!\n")
}

run_tests()
