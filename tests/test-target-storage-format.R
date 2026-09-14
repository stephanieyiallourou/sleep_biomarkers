# Run from the repository root: Rscript --vanilla tests/test-target-storage-format.R
# Regression for unknown-input-format warnings in a simplified inspection script.
# Uses synthetic integers in a fresh store, never the project cache or study data.
library(targets)

local({
  script <- tempfile(fileext = ".R")
  store <- tempfile(pattern = "synthetic-target-store-")
  on.exit({unlink(script); unlink(store, recursive = TRUE)})
  writeLines(c(
    "library(targets)",
    "tar_option_set(format = \"qs\")",
    "list(tar_target(example_values, 1:2))"
  ), script)
  tar_make(script = script, store = store, callr_function = NULL, reporter = "silent")

  definitions <- c(
    "library(targets)",
    "list(tar_target(example_values, 1:2), tar_target(example_result, example_values * 2, pattern = map(example_values)))"
  )
  inspect_warnings <- function() {
    messages <- character()
    withCallingHandlers(
      invisible(tar_network(script = script, store = store, callr_function = NULL)),
      warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    messages
  }
  writeLines(definitions, script)
  tar_option_reset()
  mismatch <- inspect_warnings()
  stopifnot(any(grepl("unknown input format", mismatch, fixed = TRUE)))

  # Derive the inspection format from the real entrypoint rather than assuming RDS.
  entry <- parse(file = "_targets.R")
  option_call <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1]], as.name("tar_option_set"))
  }, as.list(entry))[[1]]
  setting <- paste0("tar_option_set(format = ", deparse(option_call[["format"]]), ")")
  writeLines(append(definitions, setting, after = 1), script)
  stopifnot(!length(inspect_warnings()))
  cat("PASS: omitted format reproduces warning; matching project format eliminates it.\n")
})
