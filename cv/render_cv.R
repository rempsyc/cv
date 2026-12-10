# Build your CV
#
# RStudio: Open this file and click Source to build both PDFs.
# For a quick single-language build, change "both" below to "en" or "fr".
#
# Terminal (from the repository root):
#   Rscript cv/render_cv.R      # Both languages
#   Rscript cv/render_cv.R en   # English only
#   Rscript cv/render_cv.R fr   # French only
#
# Edit shared content in sections/ and shared settings in cv-body.Rmd.
# Edit the language-specific headers in cv.Rmd and cv_fr.Rmd.
# After reviewing the PDFs, commit and push them to publish to the website.

local({
  language <- "both"

  source_files <- lapply(sys.frames(), function(frame) frame$ofile)
  source_files <- Filter(Negate(is.null), source_files)
  if (length(source_files)) {
    script <- tail(source_files, 1L)[[1L]]
  } else {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
    args <- commandArgs(trailingOnly = TRUE)
    if (length(args) > 1L) {
      stop("Usage: Rscript render_cv.R [both|en|fr]", call. = FALSE)
    }
    if (length(args)) language <- args
  }

  cv_dir <- dirname(normalizePath(script, mustWork = TRUE))
  source(file.path(cv_dir, "files", "render_cvs.R"), local = TRUE)
  render_cvs(cv_dir, language)
})
