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
    "plasma_cv_data" %in% upstream("main_effect_model_plasma_cv")
  )
  expect_false(
    "plasma_cv_data" %in% upstream("main_effect_model_model_specific")
  )
  expect_true(
    "moderation_plasma_cv_data" %in% upstream("moderation_model_plasma_cv")
  )
  expect_false(
    "moderation_plasma_cv_data" %in%
      upstream("moderation_model_model_specific")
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

# R/ files are numbered like the pipeline stage that first uses their functions:
# nothing may depend on a later stage, and a target may call only functions from
# files numbered up to its own stage.
test_that("R/ and pipeline/ numbering follows the dependency order", {
  stage <- function(path) as.integer(sub("^([0-9]+)-.*", "\\1", basename(path)))
  r_files <- list.files(
    file.path(root, "R"),
    pattern = "[.]R$",
    full.names = TRUE
  )
  expect_true(all(grepl("^[0-9]{2}-", basename(r_files))))
  home <- list()
  env <- new.env()
  for (file in r_files) {
    file_env <- new.env()
    sys.source(file, envir = file_env)
    for (name in ls(file_env)) {
      home[[name]] <- stage(file)
      assign(name, get(name, file_env), env)
    }
  }
  # Functions calling later-stage functions.
  later <- vapply(
    names(home),
    function(name) {
      used <- intersect(
        codetools::findGlobals(get(name, env), merge = FALSE)$functions,
        names(home)
      )
      sum(unlist(home[used]) > home[[name]])
    },
    numeric(1)
  )
  expect_identical(names(later[later > 0]), character())
  # Targets calling functions from a later-numbered R file.
  for (file in list.files(
    file.path(root, "pipeline"),
    pattern = "^0[1-6]-.*[.]R$",
    full.names = TRUE
  )) {
    text <- paste(readLines(file), collapse = "\n")
    called <- unique(unlist(regmatches(
      text,
      gregexpr("[A-Za-z_.][A-Za-z0-9_.]*(?=\\()", text, perl = TRUE)
    )))
    used <- intersect(called, names(home))
    expect_identical(
      used[unlist(home[used]) > stage(file)],
      character(),
      info = basename(file)
    )
  }
})
