# Lesson 1 initialization: locate and load bundled county LAUS snapshot.

.find_lesson_file <- function(lesson_dir, rel_path) {
  candidates <- character(0)

  # 1. Check swirl courses directory (works for GitHub, .swc, and local installs)
  courses_dir <- tryCatch(
    swirl:::swirl_courses_dir(),
    error = function(e) {
      tryCatch(file.path(find.package("swirl"), "Courses"), error = function(e2) "")
    }
  )
  if (nzchar(courses_dir) && dir.exists(courses_dir)) {
    found_dirs <- list.files(
      courses_dir,
      pattern = paste0("^", lesson_dir, "$"),
      recursive = TRUE,
      include.dirs = TRUE,
      full.names = TRUE
    )
    if (length(found_dirs) > 0) {
      candidates <- c(candidates, file.path(found_dirs, rel_path))
    }
  }

  # 2. Fallbacks for local development / swirlify::demo_lesson()
  candidates <- c(
    candidates,
    file.path(getwd(), lesson_dir, rel_path),
    file.path(getwd(), rel_path)
  )

  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0) {
    stop("Could not locate bundled lesson file: ", rel_path)
  }
  existing[1]
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})

laus_path <- .find_lesson_file("01_R_Basics_and_First_ETL", file.path("data", "laus_sample.rds"))
assign("laus_sample", readRDS(laus_path), envir = globalenv())
rm(laus_path)
