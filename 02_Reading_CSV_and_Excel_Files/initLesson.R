# Lesson 3 initialization: locate bundled CSV and Excel sample files.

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
  library(readr)
  library(readxl)
  library(tibble)
})

# Clear stale lesson objects if the learner restarts Lesson 3 in the same session
for (.obj in c("qcew_raw", "qcew_clean", "county_xl", "industry_clean")) {
  if (exists(.obj, envir = globalenv(), inherits = FALSE)) {
    rm(list = .obj, envir = globalenv())
  }
}

# Use distinct temporary names so rm() never deletes globalenv() bindings
# even if initLesson.R is sourced with local = FALSE.
.csv_tmp <- .find_lesson_file(
  "02_Reading_CSV_and_Excel_Files",
  file.path("data", "county_qcew_sample.csv")
)
.excel_tmp <- .find_lesson_file(
  "02_Reading_CSV_and_Excel_Files",
  file.path("data", "lmi_workbook.xlsx")
)

options(
  lmi_swirl.l2_csv_path = .csv_tmp,
  lmi_swirl.l2_excel_path = .excel_tmp
)
assign("csv_path", .csv_tmp, envir = globalenv())
assign("excel_path", .excel_tmp, envir = globalenv())
rm(.csv_tmp, .excel_tmp, .obj)

if ("tools:positron" %in% search()) {
  message(
    "\n[Positron Console Detected]\n",
    "You are running swirl() in Positron's built-in R Console, where swirl\n",
    "commands like skip(), play(), info(), and bye() may not work reliably.\n",
    "For the best experience, open Positron's Terminal tab, start R by typing\n",
    "R, and run library(swirl); swirl() there—or use RStudio.\n"
  )
}
