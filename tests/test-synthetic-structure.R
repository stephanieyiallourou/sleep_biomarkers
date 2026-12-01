# Run from the repository root: Rscript --vanilla tests/test-synthetic-structure.R
# Generates invented inputs into a temporary directory and checks them against
# synthetic/dictionary.csv. Reads only synthetic/ files and the three non-ID
# configuration CSVs.
library(data.table)

local({
  source("synthetic/generate.R", local = TRUE)
  source("synthetic/check-structure.R", local = TRUE)
  directory <- tempfile("synthetic-structure-")
  on.exit(unlink(directory, recursive = TRUE))
  generated <- generate_synthetic_inputs(output_dir = directory)
  main_problems <- check_structure("main", file.path(directory, "example1.csv"))
  batch_problems <- check_structure("batch", file.path(directory, "biomarker_batches.csv"))
  stopifnot(
    length(main_problems) == 0L,
    length(batch_problems) == 0L,
    nrow(generated$main) == 241L,
    !anyDuplicated(generated$main$subject_id),
    generated$batch[`Sample Type` == "Plasma", uniqueN(sub("_.*", "", `SIMOA ID`))] == 2L,
    all(generated$main$ptau217_mean_conc_plasma > 0, na.rm = TRUE),
    file.exists(file.path(directory, "config", c(
      "model_outcomes.csv", "outcome_settings.csv",
      "predictor_labels.csv", "variable_exclusions.csv"
    )))
  )
  # The same seed reproduces identical inputs.
  again <- generate_synthetic_inputs(output_dir = directory)
  stopifnot(identical(generated$main, again$main))
  cat("PASS: synthetic inputs match the dictionary and are reproducible.\n")
})
