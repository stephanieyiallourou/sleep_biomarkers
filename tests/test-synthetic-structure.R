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
  # A deliberately broken copy must report each kind of mismatch, and only
  # names, types and level labels: never numeric values.
  broken <- copy(generated$main)
  broken[, bmi := NULL]
  broken[, psg_tst := paste0("<", psg_tst)]
  broken[1L, sex := "F"]
  broken[, unused_extra := 1]
  broken[, diabetes_meds := seq_len(.N) + 100.5]
  broken[, depression_meds := paste0("text", seq_len(.N))]
  broken_path <- file.path(directory, "broken.csv")
  fwrite(broken, broken_path, na = "NA")
  problems <- check_structure("main", broken_path)
  stopifnot(
    "Missing column: bmi" %in% problems,
    "Type of psg_tst: dictionary numeric, file categorical" %in% problems,
    "Undeclared levels of sex: 'F'" %in% problems,
    "1 undeclared columns (not used by the pipeline unless listed)" %in% problems,
    "Type of diabetes_meds: dictionary categorical, file numeric" %in% problems,
    "depression_meds has more than 10 undeclared levels (not printed)" %in% problems,
    length(problems) == 6L,
    !any(grepl("[0-9]{3}", problems))
  )
  cat("PASS: synthetic inputs match the dictionary and are reproducible;",
    "mismatches are reported without values.\n")
})
