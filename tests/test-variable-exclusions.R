# Run from the repository root: Rscript --vanilla tests/test-variable-exclusions.R
# Uses temporary synthetic CSVs only; no study data or analysis execution.
library(data.table)
source("R/config_helpers.R")

local({
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c(
    "variable,excluded_subject_ids",
    "measure_a,34; 98 ;119;222",
    "measure_b,59",
    "measure_c,"
  ), path)
  actual <- read_variable_exclusion_spec(path)
  expected <- data.table(
    variable = c("measure_a", "measure_b", "measure_c"),
    excluded_subject_ids = list(c(34, 98, 119, 222), 59, numeric())
  )
  stopifnot(identical(actual, expected))

  for (invalid in c("34;bad", "34;", "34;;98", "NA", "1.5", "Inf", "c(34;98)")) {
    writeLines(c("variable,excluded_subject_ids", paste0("measure_a,", invalid)), path)
    message <- tryCatch({
      read_variable_exclusion_spec(path)
      "No error"
    }, error = conditionMessage)
    stopifnot(grepl("Invalid excluded_subject_ids for measure_a at CSV row 2", message, fixed = TRUE))
  }
  writeLines(c("variable,excluded_subject_ids", "measure_a,   "), path)
  stopifnot(identical(read_variable_exclusion_spec(path)$excluded_subject_ids, list(numeric())))
})
cat("PASS: semicolon lists, whitespace, single IDs, blank cells and malformed ID errors.\n")
