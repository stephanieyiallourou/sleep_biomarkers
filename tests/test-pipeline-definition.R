# Run from the repository root: Rscript --vanilla tests/test-pipeline-definition.R
# Construct definitions only: no .env, workers, study data, or project cache access.
library(targets)

local({
  entry <- parse(file = "_targets.R")
  option_call <- Filter(function(expr) {
    is.call(expr) && identical(expr[[1]], as.name("tar_option_set"))
  }, as.list(entry))[[1]]
  script <- tempfile(fileext = ".R")
  store <- tempfile(pattern = "definition-check-store-")
  on.exit({unlink(script); unlink(store, recursive = TRUE)})
  writeLines(c(
    "library(targets)",
    paste0("tar_option_set(format = ", deparse(option_call[["format"]]), ")"),
    "tar_source(\"R\")",
    deparse(entry[[length(entry)]])
  ), script)

  # Fail on any warning rather than silently accepting incomplete inspection.
  withCallingHandlers({
    manifest <- tar_manifest(script = script, callr_function = NULL)
    network <- tar_network(
      script = script, store = store, outdated = FALSE, callr_function = NULL
    )
    stopifnot(
      !anyDuplicated(manifest$name),
      all(c("model_outcome_file", "variable_exclusion_file") %in% manifest$name),
      nrow(network$edges) > 0L
    )
  }, warning = function(w) stop(conditionMessage(w), call. = FALSE))
  cat("PASS:", nrow(manifest), "target definitions and dependency graph; no warnings.\n")
})
