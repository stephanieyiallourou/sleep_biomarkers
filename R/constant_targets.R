constant_targets <- list(
  # Analysis design
  tar_target(
    model_outcome_file,
    file.path(config_dir, "model_outcomes.csv"),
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
  # Explicit profile–cohort combinations expanded into model_spec.
  tar_target(
    analysis_plan,
    data.table(
      analysis_profile = c(
        "biomarker",
        "mri",
        "tst_sensitivity",
        "ahi_sensitivity",
        "waso_sensitivity",
        "biomarker",
        "mri",
        "biomarker",
        "tst_sensitivity",
        "ahi_sensitivity",
        "waso_sensitivity"
      ),
      cohort = c(
        "model_specific",
        "model_specific",
        "model_specific",
        "model_specific",
        "model_specific",
        "standard_complete",
        "standard_complete",
        "paired",
        "paired",
        "paired",
        "paired"
      )
    )
  ),
  tar_target(
    profile_config,
    unique(model_outcome_spec[, .(analysis_profile)])
  ),
  tar_target(biomarker_pairs, make_biomarker_pairs()),
  # User-approved whole-CSF exclusion; keep separate from per-variable CSV rules.
  tar_target(csf_excluded_subject_ids, 59),
  tar_target(
    predictors,
    c(
      "psg_tst",
      "psg_se",
      "psg_n1_per",
      "psg_n2_per",
      "psg_n3_per",
      "psg_rem_per",
      "psg_waso"
    )
  ),

  # Preparation
  tar_target(
    variable_exclusion_file,
    file.path(config_dir, "variable_exclusions.csv"),
    format = "file"
  ),
  tar_target(
    variable_exclusion_spec,
    read_variable_exclusion_spec(variable_exclusion_file)
  ),
  tar_target(
    categorical_covariates,
    c(
      "sex",
      "batch",
      "diabetes_meds",
      "depression_meds",
      "hypertensive_meds",
      "APOE_e4_carrier"
    )
  ),

  # Modelling
  tar_target(
    base_covariates,
    c(
      "age",
      "sex",
      "bmi",
      "batch",
      "diabetes_meds",
      "depression_meds",
      "hypertensive_meds",
      "APOE_e4_carrier"
    )
  ),
  tar_target(spline_covariates, c("age", "bmi", "psg_tst")),
  tar_target(
    rcs_knot_probs,
    c(lower = 0.10, middle = 0.50, upper = 0.90)
  ),

  # Inference
  tar_target(
    contrast_probs,
    c(lower = 0.25, middle = 0.50, upper = 0.75)
  ),
  tar_target(fdr_method, "BH"),
  tar_target(fdr_threshold, 0.10),

  # Outcome labels, plot limits, and FDR families
  tar_target(
    outcome_settings_file,
    file.path(config_dir, "outcome_settings.csv"),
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

  # Presentation
  tar_target(
    predictor_labels_file,
    file.path(config_dir, "predictor_labels.csv"),
    format = "file"
  ),
  tar_target(
    predictor_display_spec,
    fread(predictor_labels_file, colClasses = "character")
  ),
  tar_target(plot_conf_level, 0.95),
  tar_target(
    plot_x_probs,
    c(lower = 0.03, upper = 0.97)
  ),
  tar_target(
    plot_export_settings,
    list(
      width = 11.7,
      height = 8.3,
      units = "in",
      dpi = 300,
      background = "white"
    )
  )
)
