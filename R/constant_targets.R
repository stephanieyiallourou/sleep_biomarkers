constant_targets <- list(
  # Analysis design
  tar_target(
    model_outcome_spec,
    {
      # TST
      tst_sens_ptau_plasma_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )
      tst_sens_ptau_csf_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )
      tst_sens_gfap_plasma_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "gfap_mean_conc_plasma",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )
      tst_sens_gfap_csf_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "gfap_mean_conc_csf",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )
      tst_sens_nfl_plasma_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "nfl_mean_conc_plasma",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )
      tst_sens_nfl_csf_spec <- list(
        analysis_profile = "tst_sensitivity",
        outcome = "nfl_mean_conc_csf",
        extra_covariates = list("psg_tst"),
        outcome_excluded_subject_ids = list(numeric())
      )

      # AHI
      ahi_sens_ptau_plasma_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      ahi_sens_ptau_csf_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      ahi_sens_gfap_plasma_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "gfap_mean_conc_plasma",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      ahi_sens_gfap_csf_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "gfap_mean_conc_csf",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      ahi_sens_nfl_plasma_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "nfl_mean_conc_plasma",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      ahi_sens_nfl_csf_spec <- list(
        analysis_profile = "ahi_sensitivity",
        outcome = "nfl_mean_conc_csf",
        extra_covariates = list("AHI"),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_ptau_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_ptau_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_gfap_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "gfap_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_gfap_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "gfap_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_nfl_plasma_spec <- list(
        analysis_profile = "primary",
        outcome = "nfl_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      primary_nfl_csf_spec <- list(
        analysis_profile = "primary",
        outcome = "nfl_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      mri_ptau_plasma_spec <- list(
        analysis_profile = "mri",
        outcome = "log_ptau217_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      mri_ptau_csf_spec <- list(
        analysis_profile = "mri",
        outcome = "log_ptau217_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(59)
      )
      mri_gfap_plasma_spec <- list(
        analysis_profile = "mri",
        outcome = "gfap_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      mri_gfap_csf_spec <- list(
        analysis_profile = "mri",
        outcome = "gfap_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(59)
      )
      mri_nfl_plasma_spec <- list(
        analysis_profile = "mri",
        outcome = "nfl_mean_conc_plasma",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(numeric())
      )
      mri_nfl_csf_spec <- list(
        analysis_profile = "mri",
        outcome = "nfl_mean_conc_csf",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(59)
      )
      mri_hippocampal_volume_spec <- list(
        analysis_profile = "mri",
        outcome = "hip_total",
        extra_covariates = list("eTIV"),
        outcome_excluded_subject_ids = list(c(58, 75, 90, 160, 181, 235))
      )
      mri_cortical_thickness_spec <- list(
        analysis_profile = "mri",
        outcome = "corTh_total",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(c(58, 75, 90, 160, 181, 235))
      )
      mri_wmh_spec <- list(
        analysis_profile = "mri",
        outcome = "wmh_log",
        extra_covariates = list("eTIV"),
        outcome_excluded_subject_ids = list(c(58, 72, 90, 160, 225, 235))
      )
      mri_free_water_spec <- list(
        analysis_profile = "mri",
        outcome = "fw_global",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(c(42, 58, 90, 96, 160, 166, 181, 235))
      )
      mri_bbb_water_exchange_spec <- list(
        analysis_profile = "mri",
        outcome = "bbbkw_global",
        extra_covariates = list(character()),
        outcome_excluded_subject_ids = list(c(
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
          mri_ptau_plasma_spec,
          mri_ptau_csf_spec,
          mri_gfap_plasma_spec,
          mri_gfap_csf_spec,
          mri_nfl_plasma_spec,
          mri_nfl_csf_spec,
          mri_hippocampal_volume_spec,
          mri_cortical_thickness_spec,
          mri_wmh_spec,
          mri_free_water_spec,
          mri_bbb_water_exchange_spec,
          tst_sens_ptau_plasma_spec,
          tst_sens_ptau_csf_spec,
          tst_sens_gfap_plasma_spec,
          tst_sens_gfap_csf_spec,
          tst_sens_nfl_plasma_spec,
          tst_sens_nfl_csf_spec,
          ahi_sens_ptau_plasma_spec,
          ahi_sens_ptau_csf_spec,
          ahi_sens_gfap_plasma_spec,
          ahi_sens_gfap_csf_spec,
          ahi_sens_nfl_plasma_spec,
          ahi_sens_nfl_csf_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(
    profile_config,
    unique(model_outcome_spec[, .(analysis_profile)])
  ),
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
  tar_target(excluded_subject_ids, c(34, 98, 119, 222)),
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
  tar_target(
    outcome_result_spec,
    {
      ptau_plasma_spec <- list(
        outcome = "log_ptau217_mean_conc_plasma",
        outcome_family = "plasma"
      )
      ptau_csf_spec <- list(
        outcome = "log_ptau217_mean_conc_csf",
        outcome_family = "csf"
      )
      gfap_plasma_spec <- list(
        outcome = "gfap_mean_conc_plasma",
        outcome_family = "plasma"
      )
      gfap_csf_spec <- list(
        outcome = "gfap_mean_conc_csf",
        outcome_family = "csf"
      )
      nfl_plasma_spec <- list(
        outcome = "nfl_mean_conc_plasma",
        outcome_family = "plasma"
      )
      nfl_csf_spec <- list(
        outcome = "nfl_mean_conc_csf",
        outcome_family = "csf"
      )
      hippocampal_volume_spec <- list(
        outcome = "hip_total",
        outcome_family = "mri"
      )
      cortical_thickness_spec <- list(
        outcome = "corTh_total",
        outcome_family = "mri"
      )
      wmh_spec <- list(
        outcome = "wmh_log",
        outcome_family = "mri"
      )
      free_water_spec <- list(
        outcome = "fw_global",
        outcome_family = "mri"
      )
      bbb_water_exchange_spec <- list(
        outcome = "bbbkw_global",
        outcome_family = "mri"
      )

      rbindlist(
        list(
          ptau_plasma_spec,
          ptau_csf_spec,
          gfap_plasma_spec,
          gfap_csf_spec,
          nfl_plasma_spec,
          nfl_csf_spec,
          hippocampal_volume_spec,
          cortical_thickness_spec,
          wmh_spec,
          free_water_spec,
          bbb_water_exchange_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(fdr_method, "BH"),
  tar_target(fdr_threshold, 0.10),

  # Presentation
  tar_target(
    predictor_display_spec,
    {
      total_sleep_time_spec <- list(
        predictor = "psg_tst",
        predictor_label = "Total Sleep Time (min)",
        predictor_display_order = 1
      )
      sleep_efficiency_spec <- list(
        predictor = "psg_se",
        predictor_label = "Sleep Efficiency (%)",
        predictor_display_order = 2
      )
      n1_sleep_spec <- list(
        predictor = "psg_n1_per",
        predictor_label = "N1%",
        predictor_display_order = 3
      )
      n2_sleep_spec <- list(
        predictor = "psg_n2_per",
        predictor_label = "N2%",
        predictor_display_order = 4
      )
      n3_sleep_spec <- list(
        predictor = "psg_n3_per",
        predictor_label = "N3%",
        predictor_display_order = 5
      )
      rem_sleep_spec <- list(
        predictor = "psg_rem_per",
        predictor_label = "REM%",
        predictor_display_order = 6
      )
      wake_after_sleep_onset_spec <- list(
        predictor = "psg_waso",
        predictor_label = "Wake After Sleep Onset (min)",
        predictor_display_order = 7
      )

      rbindlist(
        list(
          total_sleep_time_spec,
          sleep_efficiency_spec,
          n1_sleep_spec,
          n2_sleep_spec,
          n3_sleep_spec,
          rem_sleep_spec,
          wake_after_sleep_onset_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(
    outcome_plot_spec,
    {
      ptau_plasma_spec <- list(
        outcome = "log_ptau217_mean_conc_plasma",
        outcome_label = "pTau-217 (log, pg/mL)",
        y_limits = list(c(lower = -1.6, upper = -0.8))
      )
      ptau_csf_spec <- list(
        outcome = "log_ptau217_mean_conc_csf",
        outcome_label = "CSF pTau-217 (log)",
        y_limits = list(c(lower = 1.2, upper = 3.5))
      )
      gfap_plasma_spec <- list(
        outcome = "gfap_mean_conc_plasma",
        outcome_label = "GFAP (pg/mL)",
        y_limits = list(c(lower = 50, upper = 125))
      )
      gfap_csf_spec <- list(
        outcome = "gfap_mean_conc_csf",
        outcome_label = "CSF GFAP",
        y_limits = list(c(lower = 8000, upper = 24000))
      )
      nfl_plasma_spec <- list(
        outcome = "nfl_mean_conc_plasma",
        outcome_label = "NfL (pg/mL)",
        y_limits = list(c(lower = 12, upper = 22))
      )
      nfl_csf_spec <- list(
        outcome = "nfl_mean_conc_csf",
        outcome_label = "CSF NfL",
        y_limits = list(c(lower = 750, upper = 2500))
      )
      hippocampal_volume_spec <- list(
        outcome = "hip_total",
        outcome_label = "Total Hippocampal Volume (mm^3)",
        y_limits = list(c(lower = 7000, upper = 9000))
      )
      cortical_thickness_spec <- list(
        outcome = "corTh_total",
        outcome_label = "Mean Cortical Thickness (mm^2)",
        y_limits = list(c(lower = 2.2, upper = 2.8))
      )
      wmh_spec <- list(
        outcome = "wmh_log",
        outcome_label = "Total WMH Volume (log, mm^3)",
        y_limits = list(c(lower = 4, upper = 9))
      )
      free_water_spec <- list(
        outcome = "fw_global",
        outcome_label = "Mean WM Free Water (volume fraction)",
        y_limits = list(c(lower = 0.04, upper = 0.08))
      )
      bbb_water_exchange_spec <- list(
        outcome = "bbbkw_global",
        outcome_label = "Mean BBB Water Exchange rate (min^-1)",
        y_limits = list(c(lower = 80, upper = 160))
      )

      rbindlist(
        list(
          ptau_plasma_spec,
          ptau_csf_spec,
          gfap_plasma_spec,
          gfap_csf_spec,
          nfl_plasma_spec,
          nfl_csf_spec,
          hippocampal_volume_spec,
          cortical_thickness_spec,
          wmh_spec,
          free_water_spec,
          bbb_water_exchange_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(
    panel_display_spec,
    {
      ptau_plasma_spec <- list(
        outcome = "log_ptau217_mean_conc_plasma",
        panel_label = "pTau217",
        outcome_display_order = 1
      )
      ptau_csf_spec <- list(
        outcome = "log_ptau217_mean_conc_csf",
        panel_label = "pTau217",
        outcome_display_order = 2
      )
      gfap_plasma_spec <- list(
        outcome = "gfap_mean_conc_plasma",
        panel_label = "GFAP",
        outcome_display_order = 3
      )
      gfap_csf_spec <- list(
        outcome = "gfap_mean_conc_csf",
        panel_label = "GFAP",
        outcome_display_order = 4
      )
      nfl_plasma_spec <- list(
        outcome = "nfl_mean_conc_plasma",
        panel_label = "NfL",
        outcome_display_order = 5
      )
      nfl_csf_spec <- list(
        outcome = "nfl_mean_conc_csf",
        panel_label = "NfL",
        outcome_display_order = 6
      )
      hippocampal_volume_spec <- list(
        outcome = "hip_total",
        panel_label = "Hippocampus",
        outcome_display_order = 7
      )
      cortical_thickness_spec <- list(
        outcome = "corTh_total",
        panel_label = "Cortical Thickness",
        outcome_display_order = 8
      )
      wmh_spec <- list(
        outcome = "wmh_log",
        panel_label = "WMH",
        outcome_display_order = 9
      )
      free_water_spec <- list(
        outcome = "fw_global",
        panel_label = "Free Water",
        outcome_display_order = 10
      )
      bbb_water_exchange_spec <- list(
        outcome = "bbbkw_global",
        panel_label = "BBB kW",
        outcome_display_order = 11
      )

      rbindlist(
        list(
          ptau_plasma_spec,
          ptau_csf_spec,
          gfap_plasma_spec,
          gfap_csf_spec,
          nfl_plasma_spec,
          nfl_csf_spec,
          hippocampal_volume_spec,
          cortical_thickness_spec,
          wmh_spec,
          free_water_spec,
          bbb_water_exchange_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(
    plot_grid_settings,
    list(n_points = 50L, grid_type = "mean_or_mode")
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
      compression = "lzw",
      background = "white"
    )
  )
)
