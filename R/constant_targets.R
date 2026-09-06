constant_targets <- list(
  tar_target(
    profile_config,
    data.table(
      analysis_profile = c("primary", "er")
    )
  ),
  tar_target(
    sleep_predictors,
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
  tar_target(
    model_outcome_spec,
    {
      primary_ptau_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      primary_ptau_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      primary_gfap_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "gfap_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      primary_gfap_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "gfap_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      primary_nfl_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "nfl_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      primary_nfl_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "nfl_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      er_ptau_plasma_spec <- list(
        analysis_profile = "er",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      er_ptau_csf_spec <- list(
        analysis_profile = "er",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(59)
      )
      er_gfap_plasma_spec <- list(
        analysis_profile = "er",
        outcome = "gfap_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      er_gfap_csf_spec <- list(
        analysis_profile = "er",
        outcome = "gfap_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(59)
      )
      er_nfl_plasma_spec <- list(
        analysis_profile = "er",
        outcome = "nfl_mean_conc_plasma",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(numeric())
      )
      er_nfl_csf_spec <- list(
        analysis_profile = "er",
        outcome = "nfl_mean_conc_csf",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(59)
      )
      er_hippocampal_volume_spec <- list(
        analysis_profile = "er",
        outcome = "hip_total",
        extra_covars = list("eTIV"),
        qc_excluded_subject_ids = list(c(58, 75, 90, 160, 181, 235))
      )
      er_cortical_thickness_spec <- list(
        analysis_profile = "er",
        outcome = "corTh_total",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(c(58, 75, 90, 160, 181, 235))
      )
      er_wmh_spec <- list(
        analysis_profile = "er",
        outcome = "wmh_log",
        extra_covars = list("eTIV"),
        qc_excluded_subject_ids = list(c(58, 72, 90, 160, 225, 235))
      )
      er_free_water_spec <- list(
        analysis_profile = "er",
        outcome = "fw_global",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(c(42, 58, 90, 96, 160, 166, 181, 235))
      )
      er_bbb_water_exchange_spec <- list(
        analysis_profile = "er",
        outcome = "bbbkw_global",
        extra_covars = list(character()),
        qc_excluded_subject_ids = list(c(
          12,
          42,
          58,
          90,
          96,
          152,
          160,
          204,
          212,
          235
        ))
      )

      rbindlist(
        list(
          primary_ptau_plasma_spec,
          primary_ptau_csf_spec,
          primary_gfap_plasma_spec,
          primary_gfap_csf_spec,
          primary_nfl_plasma_spec,
          primary_nfl_csf_spec,
          er_ptau_plasma_spec,
          er_ptau_csf_spec,
          er_gfap_plasma_spec,
          er_gfap_csf_spec,
          er_nfl_plasma_spec,
          er_nfl_csf_spec,
          er_hippocampal_volume_spec,
          er_cortical_thickness_spec,
          er_wmh_spec,
          er_free_water_spec,
          er_bbb_water_exchange_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(poor_bp_subject_ids, c(34, 98, 119, 222)),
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
  tar_target(spline_covariates, c("age", "bmi")),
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
  tar_target(
    rcs_knot_probs,
    c(lower = 0.10, middle = 0.50, upper = 0.90)
  ),
  tar_target(
    contrast_probs,
    c(lower = 0.25, middle = 0.50, upper = 0.75)
  ),
  tar_target(
    plot_x_probs,
    c(lower = 0.03, upper = 0.97)
  ),
  tar_target(fdr_method, "BH"),
  tar_target(fdr_threshold, 0.10),
  tar_target(
    plot_export_settings,
    list(
      width = 11.7,
      height = 8.3,
      units = "in",
      dpi = 300,
      compression = "lzw",
      background = "white"
    )
  )
)
