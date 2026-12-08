# Stage 1: read raw inputs and configuration. read_checked() stops, without
# printing values, when an input drifts from the dictionary. NA strings keep
# fread's default: blank text cells stay blank, not missing.
load_targets <- list(
  tar_target(
    raw_main_data,
    read_checked(main_file, "main", dictionary, na.strings = "NA")
  ),
  tar_target(
    raw_biomarker_batches,
    read_checked(batch_file, "batch", dictionary, na.strings = "NA")
  ),

  # Analysis design lives in config/ (see config/README.md).
  tar_target(
    model_outcome_file,
    "config/model_outcomes.csv",
    format = "file"
  ),
  tar_target(
    model_outcome_spec,
    {
      spec <- read_model_outcome_spec(model_outcome_file)
      # The MRI profile contains MRI outcomes only, even in older CSV versions.
      spec[analysis_profile != "mri" | !grepl("_(plasma|csf)$", outcome)]
    }
  ),
  tar_target(
    variable_exclusion_spec,
    drop_unread_exclusions(
      read_variable_exclusion_spec(variable_exclusion_file),
      dictionary
    )
  ),

  # Outcome labels, plot limits, and FDR families
  tar_target(
    outcome_settings_file,
    "config/outcome_settings.csv",
    format = "file"
  ),
  tar_target(
    outcome_settings,
    {
      settings <- fread(outcome_settings_file)
      settings[
        outcome == "ab4240ratio_plasma",
        outcome_label := "Plasma Aβ42/40"
      ]
      settings[]
    }
  ),
  tar_target(
    predictor_labels_file,
    "config/predictor_labels.csv",
    format = "file"
  ),
  tar_target(
    predictor_display_spec,
    fread(predictor_labels_file, colClasses = "character")
  )
)
