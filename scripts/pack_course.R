#!/usr/bin/env Rscript
# Packages the course into dist/lmi_swirl.swc using the RDS format expected by
# swirl::install_course() / swirl:::unpack_course() for offline installation on
# firewalled state agency machines.

manifest <- trimws(readLines("MANIFEST", warn = FALSE))
manifest <- manifest[nzchar(manifest)]
stopifnot(length(manifest) > 0)

dir.create("dist", showWarnings = FALSE, recursive = TRUE)
out_swc <- file.path(normalizePath("dist", mustWork = TRUE), "lmi_swirl.swc")
if (file.exists(out_swc)) file.remove(out_swc)

course_files <- "MANIFEST"
for (lesson in manifest) {
  lesson_files <- list.files(lesson, recursive = TRUE, full.names = TRUE, include.dirs = FALSE)
  course_files <- c(course_files, sort(lesson_files))
}

pack <- list(
  name = "NASWA_LMI_Foundations",
  files = lapply(course_files, function(fp) {
    info <- file.info(fp)
    list(
      path = strsplit(fp, "/", fixed = TRUE)[[1]],
      raw_file = readBin(fp, what = "raw", n = info$size),
      endian = .Platform$endian
    )
  })
)

saveRDS(pack, file = out_swc)
if (!file.exists(out_swc)) {
  stop("Failed to build .swc archive: ", out_swc)
}

cat("Packaged offline swirl course archive:", out_swc,
    "(", file.info(out_swc)$size, "bytes,", length(pack$files), "files )\n")
