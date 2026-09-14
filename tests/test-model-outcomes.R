# Run from the repository root: Rscript --vanilla tests/test-model-outcomes.R
# Uses temporary synthetic CSVs only; no study data or analysis execution.
library(data.table)
source("R/config_helpers.R")

local({
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c(
    "analysis_profile,outcome,extra_covariates",
    " primary , outcome_a ,",
    "mri,outcome_b,eTIV",
    "sensitivity,outcome_c, eTIV ; AHI "
  ), path)
  expected <- data.table(
    analysis_profile = c("primary", "mri", "sensitivity"),
    outcome = c("outcome_a", "outcome_b", "outcome_c"),
    extra_covariates = list(character(), "eTIV", c("eTIV", "AHI"))
  )
  stopifnot(identical(read_model_outcome_spec(path), expected))

  for (invalid in c(";AHI", "AHI;", "eTIV;;AHI", "eTIV; ;AHI")) {
    writeLines(c(
      "analysis_profile,outcome,extra_covariates",
      paste0("primary,outcome_a,", invalid)
    ), path)
    message <- tryCatch({
      read_model_outcome_spec(path)
      "No error"
    }, error = conditionMessage)
    stopifnot(grepl("Empty covariate in extra_covariates at CSV row 2", message, fixed = TRUE))
  }
  writeLines(c("analysis_profile,outcome,extra_covariates", "primary,outcome_a,   "), path)
  stopifnot(identical(read_model_outcome_spec(path)$extra_covariates, list(character())))
})
cat("PASS: model outcome row order, blank/single/multiple covariates, whitespace and empty-entry errors.\n")
