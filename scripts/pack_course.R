#!/usr/bin/env Rscript
# Packages the course into dist/lmi_swirl.swc for offline installation via
# swirl::install_course() on firewalled state agency machines.

manifest <- trimws(readLines("MANIFEST", warn = FALSE))
manifest <- manifest[nzchar(manifest)]
stopifnot(length(manifest) > 0)

dir.create("dist", showWarnings = FALSE, recursive = TRUE)
out_swc <- file.path(normalizePath("dist", mustWork = TRUE), "lmi_swirl.swc")
if (file.exists(out_swc)) file.remove(out_swc)

stage_root <- tempfile("swirl_stage_")
course_dir <- file.path(stage_root, "NASWA_LMI_Foundations")
dir.create(course_dir, recursive = TRUE)

file.copy("MANIFEST", file.path(course_dir, "MANIFEST"))
for (lesson in manifest) {
  file.copy(lesson, course_dir, recursive = TRUE)
}

old_wd <- setwd(stage_root)
on.exit(setwd(old_wd), add = TRUE)

status <- utils::zip(zipfile = out_swc, files = "NASWA_LMI_Foundations", flags = "-r9Xq")
if (status != 0L || !file.exists(out_swc)) {
  stop("Failed to build .swc archive (zip exit status: ", status, ")")
}

cat("Packaged offline swirl course archive:", out_swc,
    "(", file.info(out_swc)$size, "bytes )\n")
