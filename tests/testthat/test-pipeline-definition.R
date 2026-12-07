# Construct definitions only: no .env, workers, study data or project store.
# The entry scripts source R/ and pipeline/ relative to the repository root.
withr::local_dir(root)

# run-real.R reads .env, which agents never have: that one warning is expected.
# Any other warning means an incomplete inspection.
fail_on_warning <- function(w) {
  if (grepl("'.env'", conditionMessage(w), fixed = TRUE)) {
    invokeRestart("muffleWarning")
  }
  stop(conditionMessage(w), call. = FALSE)
}

test_that("the synthetic and real entry scripts define a valid pipeline", {
  for (entry in c("run-synthetic.R", "run-real.R")) {
    script <- file.path(root, entry)
    store <- tempfile(pattern = "definition-check-store-")
    on.exit(unlink(store, recursive = TRUE), add = TRUE)
    # Fail on any warning rather than silently accepting incomplete inspection.
    withCallingHandlers(
      {
        manifest <- tar_manifest(script = script, callr_function = NULL)
        network <- tar_network(
          script = script,
          store = store,
          outdated = FALSE,
          callr_function = NULL
        )
      },
      warning = fail_on_warning
    )
    expect_false(anyDuplicated(manifest$name) > 0, info = entry)
    expect_true(
      all(
        c(
          "main_file",
          "batch_file",
          "variable_exclusion_file",
          "dictionary"
        ) %in%
          manifest$name
      ),
      info = entry
    )
    expect_gt(nrow(network$edges), 0L)
  }
})

test_that("both runs define the same targets apart from reading real paths", {
  names_of <- function(entry) {
    withCallingHandlers(
      sort(
        tar_manifest(
          script = file.path(root, entry),
          callr_function = NULL
        )$name
      ),
      warning = fail_on_warning
    )
  }
  synthetic_only <- setdiff(names_of("run-synthetic.R"), names_of("run-real.R"))
  real_only <- setdiff(names_of("run-real.R"), names_of("run-synthetic.R"))
  expect_setequal(
    synthetic_only,
    c("blocks_file", "synthetic_tables")
  )
  expect_length(real_only, 0L)
})

test_that("each cohort's models depend on that cohort's data only", {
  edges <- tar_network(
    script = file.path(root, "run-synthetic.R"),
    store = tempfile(),
    outdated = FALSE,
    callr_function = NULL
  )$edges
  upstream <- function(target) edges$from[edges$to == target]
  expect_true(
    "standard_complete_case_data" %in%
      upstream("main_effect_model_standard_complete")
  )
  expect_false(
    "standard_complete_case_data" %in%
      upstream("main_effect_model_model_specific")
  )
  expect_false(
    "standard_complete_case_data" %in% upstream("main_effect_model_paired")
  )
  expect_true(
    "moderation_complete_case_data" %in%
      upstream("moderation_model_standard_complete")
  )
  expect_false(
    "moderation_complete_case_data" %in%
      upstream("moderation_model_model_specific")
  )
})
