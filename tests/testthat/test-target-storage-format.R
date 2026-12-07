# Regression for unknown-input-format warnings in a simplified inspection
# script. Uses synthetic integers in a fresh store, never the project cache.
test_that("inspecting a QS store needs the entry script's storage format", {
  script <- tempfile(fileext = ".R")
  store <- tempfile(pattern = "synthetic-target-store-")
  on.exit({
    unlink(script)
    unlink(store, recursive = TRUE)
  })
  writeLines(
    c(
      "library(targets)",
      "tar_option_set(format = \"qs\")",
      "list(tar_target(example_values, 1:2))"
    ),
    script
  )
  tar_make(
    script = script,
    store = store,
    callr_function = NULL,
    reporter = "silent"
  )

  definitions <- c(
    "library(targets)",
    "list(tar_target(example_values, 1:2), tar_target(example_result, example_values * 2, pattern = map(example_values)))"
  )
  inspect_warnings <- function() {
    messages <- character()
    withCallingHandlers(
      invisible(tar_network(
        script = script,
        store = store,
        callr_function = NULL
      )),
      warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    messages
  }
  writeLines(definitions, script)
  tar_option_reset()
  expect_true(any(grepl(
    "unknown input format",
    inspect_warnings(),
    fixed = TRUE
  )))

  # The format comes from the real entry script, not an assumption of RDS.
  setting <- paste0(
    "tar_option_set(format = ",
    deparse(entry_option("format")),
    ")"
  )
  writeLines(append(definitions, setting, after = 1), script)
  expect_length(inspect_warnings(), 0L)
})
