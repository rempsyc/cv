render_cvs <- function(cv_dir, language = "both") {
  if (length(language) != 1L || !language %in% c("both", "en", "fr")) {
    stop("Choose one language mode: both, en, or fr.", call. = FALSE)
  }

  inputs <- c(en = "cv.Rmd", fr = "cv_fr.Rmd")
  if (language != "both") {
    inputs <- inputs[language]
  }

  working_dir <- setwd(cv_dir)
  on.exit(setwd(working_dir), add = TRUE)

  staging <- file.path(cv_dir, ".render-cv")
  if (!dir.create(staging, showWarnings = FALSE)) {
    stop("Cannot create ", staging, ". Check for another render or a previous interruption.")
  }
  keep_staging <- FALSE
  on.exit(if (!keep_staging) unlink(staging, recursive = TRUE), add = TRUE)

  pdfs <- sub("\\.Rmd$", ".pdf", inputs)
  staged_pdfs <- file.path(staging, pdfs)
  render <- "args <- commandArgs(TRUE); rmarkdown::render(args[1], output_dir = args[2], encoding = 'UTF-8')"
  rscript <- file.path(R.home("bin"), "Rscript")

  for (i in seq_along(inputs)) {
    status <- system2(rscript, c("-e", shQuote(render), shQuote(inputs[i]), shQuote(staging)))
    if (status != 0L || !isTRUE(file.info(staged_pdfs[i])$size > 0)) {
      stop("Could not render ", inputs[i], ". Existing PDFs were kept.", call. = FALSE)
    }
  }

  # Keep a copy of the current PDFs in case an output cannot be replaced.
  existing <- file.exists(pdfs)
  backups <- file.path(staging, paste0("previous-", pdfs))
  if (!all(file.copy(pdfs[existing], backups[existing]))) {
    stop("Could not back up the existing PDFs.", call. = FALSE)
  }

  for (i in seq_along(pdfs)) {
    if (!file.rename(staged_pdfs[i], pdfs[i])) {
      replaced <- seq_len(i - 1L)
      restore <- replaced[existing[replaced]]
      remove <- replaced[!existing[replaced]]
      restored <- all(file.rename(backups[restore], pdfs[restore]))
      removed <- all(file.remove(pdfs[remove]))
      keep_staging <- !restored || !removed
      if (keep_staging) {
        stop("Could not restore all previous outputs. Check backups in ", staging, call. = FALSE)
      }
      stop("Could not replace ", pdfs[i], ". Previous outputs were kept.", call. = FALSE)
    }
  }

  message("Updated ", paste(pdfs, collapse = " and "), ".")
}
