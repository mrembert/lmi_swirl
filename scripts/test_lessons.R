#!/usr/bin/env Rscript
# Automated end-to-end validator for all lessons listed in MANIFEST.
# Verifies YAML parsing, initLesson.R loading, and every cmd_question/mult_question
# (testing both |> and %>% variants for piped answers).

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
    TRUE
  }

  failures <- 0L

  for (lesson in manifest) {
    cat("\n=== Testing lesson:", lesson, "===\n")
    yaml_path <- file.path(lesson, "lesson.yaml")
    init_path <- file.path(lesson, "initLesson.R")
    tests_path <- file.path(lesson, "customTests.R")

    stopifnot(file.exists(yaml_path), file.exists(init_path), file.exists(tests_path))

    # Clean globalenv objects from previous lesson
    rm(list = ls(envir = globalenv()), envir = globalenv())

    # Source initLesson.R and customTests.R
    source(init_path, local = new.env(parent = globalenv()))
    test_env <- new.env(parent = globalenv())
    test_env$omnitest <- omnitest
    source(tests_path, local = test_env)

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
        e <- list(expr = expr, val = val)
        eval_env <- new.env(parent = test_env)
        eval_env$e <- e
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

  cat("\n=== Summary ===\n")
  if (failures > 0L) {
    stop("Validation failed with ", failures, " failure(s).")
  }
  cat("All lessons and questions passed!\n")
}

run_tests()
