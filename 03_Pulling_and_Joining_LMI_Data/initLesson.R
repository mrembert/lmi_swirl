# Lesson 2 initialization: hybrid live/offline loaders for BLSloadR and tidycensus.

.find_lesson_file <- function(lesson_dir, rel_path) {
  candidates <- character(0)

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
  library(stringr)
  library(tibble)
})

# Clear stale lesson objects and temp output if restarting Lesson 3 in the same session
for (.obj in c("laus_raw", "laus_dec", "laus_clean", "acs_raw", "acs_clean", "lmi_joined", "lmi_tiered", "tier_summary")) {
  if (exists(.obj, envir = globalenv(), inherits = FALSE)) {
    rm(list = .obj, envir = globalenv())
  }
}
.out_file <- file.path(tempdir(), "county_lmi_summary.csv")
if (file.exists(.out_file)) unlink(.out_file)

.laus_fallback_path <- .find_lesson_file(
  "03_Pulling_and_Joining_LMI_Data",
  file.path("data", "laus_fallback.rds")
)
.acs_fallback_path <- .find_lesson_file(
  "03_Pulling_and_Joining_LMI_Data",
  file.path("data", "acs_fallback.rds")
)

.laus_fallback_data <- readRDS(.laus_fallback_path)
.acs_fallback_data <- readRDS(.acs_fallback_path)

# Hybrid LAUS helper: tries BLSloadR::get_laus() live when allow_live = TRUE,
# falling back cleanly to the bundled offline snapshot if blocked or unavailable.
fetch_laus_safe <- function(state = "OH", allow_live = FALSE) {
  # Force evaluation so unquoted symbols like fetch_laus_safe(OH) fail clearly
  if (!is.character(state) || length(state) != 1 || !nzchar(state)) {
    stop("state must be a quoted 2-letter state abbreviation, e.g. \"OH\".", call. = FALSE)
  }
  if (isTRUE(allow_live) && requireNamespace("BLSloadR", quietly = TRUE)) {
    res <- tryCatch(
      {
        message("Attempting live BLSloadR::get_laus(\"", state, "\") download...")
        df <- BLSloadR::get_laus(geography = state)
        df <- tibble::as_tibble(df)
        if ("year" %in% names(df) && "area_type_code" %in% names(df)) {
          df <- dplyr::filter(df, year == 2024, area_type_code == "F")
        }
        if (nrow(df) > 0) {
          message("Live BLSloadR download succeeded (", nrow(df), " rows).")
          df
        } else {
          message("Live BLSloadR returned 0 matching 2024 county rows. Using bundled offline snapshot.")
          NULL
        }
      },
      error = function(e) {
        message("Live BLS download unavailable (", conditionMessage(e), "). Using bundled offline snapshot.")
        NULL
      }
    )
    if (!is.null(res)) {
      options(lmi_swirl.l3_laus_ref = res)
      return(res)
    }
  } else if (isTRUE(allow_live)) {
    message("BLSloadR is not installed yet (install.packages(\"BLSloadR\")). Using bundled offline snapshot.")
  } else {
    message("Loaded bundled Ohio LAUS snapshot (matches BLSloadR::get_laus(\"OH\") column layout).")
  }
  out <- readRDS(.laus_fallback_path)
  options(lmi_swirl.l3_laus_ref = out)
  out
}

# Hybrid ACS helper: tries tidycensus::get_acs() live when allow_live = TRUE and
# a Census API key is configured; otherwise falls back to the bundled snapshot.
fetch_acs_safe <- function(state = "OH", allow_live = FALSE) {
  if (!is.character(state) || length(state) != 1 || !nzchar(state)) {
    stop("state must be a quoted 2-letter state abbreviation, e.g. \"OH\".", call. = FALSE)
  }
  has_key <- nzchar(Sys.getenv("CENSUS_API_KEY"))
  if (isTRUE(allow_live) && has_key && requireNamespace("tidycensus", quietly = TRUE)) {
    res <- tryCatch(
      {
        message("Attempting live tidycensus::get_acs() download...")
        df <- tidycensus::get_acs(
          geography = "county",
          state = state,
          variables = "B19013_001",
          year = 2023
        )
        df <- tibble::as_tibble(df)
        if (nrow(df) > 0) {
          message("Live tidycensus download succeeded (", nrow(df), " counties).")
          df
        } else {
          message("Live Census API returned 0 rows. Using bundled offline snapshot.")
          NULL
        }
      },
      error = function(e) {
        message("Live Census API unavailable (", conditionMessage(e), "). Using bundled offline snapshot.")
        NULL
      }
    )
    if (!is.null(res)) {
      options(lmi_swirl.l3_acs_ref = res)
      return(res)
    }
  } else if (isTRUE(allow_live)) {
    if (!requireNamespace("tidycensus", quietly = TRUE)) {
      message("tidycensus is not installed yet (install.packages(\"tidycensus\")). Using bundled offline snapshot.")
    } else {
      message("No CENSUS_API_KEY found. Register a free key at https://api.census.gov/data/key_signup.html and run tidycensus::census_api_key(\"YOUR_KEY\", install = TRUE). Using bundled offline snapshot.")
    }
  } else {
    message("Loaded bundled Ohio ACS snapshot (matches tidycensus::get_acs() column layout).")
  }
  out <- readRDS(.acs_fallback_path)
  options(lmi_swirl.l3_acs_ref = out)
  out
}

options(
  lmi_swirl.l3_out_file = .out_file,
  lmi_swirl.l3_laus_ref = .laus_fallback_data,
  lmi_swirl.l3_acs_ref = .acs_fallback_data
)
assign("fetch_laus_safe", fetch_laus_safe, envir = globalenv())
assign("fetch_acs_safe", fetch_acs_safe, envir = globalenv())
assign("out_file", .out_file, envir = globalenv())
rm(.out_file, .obj, .laus_fallback_data, .acs_fallback_data)

if ("tools:positron" %in% search()) {
  message(
    "\n[Positron Console Detected]\n",
    "You are running swirl() in Positron's built-in R Console, where swirl\n",
    "commands like skip(), play(), info(), and bye() may not work reliably.\n",
    "For the best experience, open Positron's Terminal tab, start R by typing\n",
    "R, and run library(swirl); swirl() there—or use RStudio.\n"
  )
}
