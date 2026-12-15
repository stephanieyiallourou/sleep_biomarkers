# Stage 2: clean, recode and derive. check_prepared() is the contract every
# later stage relies on; nothing downstream re-checks the data.
prepare_targets <- list(
  # Preparation decisions
  # User-approved whole-CSF exclusion; keep separate from per-variable CSV rules.
  tar_target(csf_excluded_subject_ids, 59),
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

  # The prepared data: every column, so later stages may assume exactly this.
  tar_target(
    prepared_schema,
    rbind(
      data.table(
        column = c(
          "subject_id",
          "age",
          "bmi",
          "psg_tst",
          "psg_se",
          "psg_n1_per",
          "psg_n2_per",
          "psg_n3_per",
          "psg_rem_per",
          "psg_waso",
          "psg_ahi_total_all",
          "ptau217_mean_conc_plasma",
          "gfap_mean_conc_plasma",
          "nfl_mean_conc_plasma",
          "ab4240ratio_plasma",
          "ptau217_cv_plasma",
          "gfap_cv_plasma",
          "nfl_cv_plasma",
          "ab40_cv_plasma",
          "ab42_cv_plasma",
          "ptau217_mean_conc_csf",
          "gfap_mean_conc_csf",
          "nfl_mean_conc_csf",
          "ab4240ratio_csf",
          "hip_total",
          "corTh_total",
          "wmh_global",
          "fw_global",
          "bbbkw_global",
          "eTIV",
          "BP24h_asleep_sys_mean",
          "BP24h_asleep_dia_mean",
          "BP24h_asleep_sys_dip_percent",
          "log_ptau217_mean_conc_plasma",
          "log_ptau217_mean_conc_csf",
          "log_gfap_mean_conc_plasma",
          "log_gfap_mean_conc_csf",
          "log_nfl_mean_conc_plasma",
          "log_nfl_mean_conc_csf",
          "wmh_log"
        ),
        type = "numeric",
        levels = NA_character_,
        missing_allowed = TRUE
      ),
      data.table(
        column = c("apoe_allele1", "apoe_allele2", "BP24h_dipper"),
        type = "character",
        levels = NA_character_,
        missing_allowed = TRUE
      ),
      data.table(
        column = c(
          "sex",
          "diabetes_meds",
          "depression_meds",
          "hypertensive_meds",
          "APOE_e4_carrier",
          "batch"
        ),
        type = "factor",
        levels = c(
          "Female;Male",
          "No;Yes",
          "No;Yes",
          "No;Yes",
          "No;Yes",
          "Batch 1;Batch 2"
        ),
        missing_allowed = TRUE
      )
    )[column %in% c("subject_id", "batch"), missing_allowed := FALSE][]
  ),
  tar_target(
    shared_analysis_data,
    check_prepared(
      prepare_shared_data(
        main_data = raw_main_data,
        batch_data = raw_biomarker_batches,
        variable_exclusion_spec = variable_exclusion_spec,
        categorical_covariates = categorical_covariates,
        csf_excluded_subject_ids = csf_excluded_subject_ids
      ),
      prepared_schema
    )
  ),
  tar_target(
    standard_complete_case_data,
    prepare_complete_case_data(
      data = shared_analysis_data,
      model_outcome_spec = model_outcome_spec[
        analysis_profile %in% c("biomarker", "mri")
      ],
      predictors = predictors,
      base_covariates = base_covariates
    )
  ),

  # Duplicate-measurement QC sensitivity (plasma outcomes only): CVs are
  # fractions, and singlicates have no CV.
  tar_target(plasma_cv_cutoff, 0.2),
  tar_target(plasma_cv_spec, make_plasma_cv_spec()),
  tar_target(
    plasma_cv_data,
    prepare_plasma_cv_data(
      shared_analysis_data,
      plasma_cv_spec,
      plasma_cv_cutoff
    )
  ),

  # Moderation (docs/moderation-plan.md): the ABPM population and its own
  # common complete-case cohort.
  tar_target(
    nocturnal_htn_thresholds,
    list(systolic = 120, diastolic = 70)
  ),
  tar_target(
    moderator_spec,
    data.table(
      moderator = c(
        "nocturnal_htn",
        "BP24h_dipper",
        "BP24h_asleep_sys_dip_percent"
      ),
      label = c(
        "Nocturnal hypertension",
        "BP dipping",
        "Night-time systolic BP dip (%)"
      ),
      type = c("binary", "binary", "continuous")
    )
  ),
  tar_target(moderator_probs, c(0.10, 0.90)),
  tar_target(
    moderation_analysis_data,
    prepare_moderation_data(
      shared_analysis_data,
      moderator_spec,
      nocturnal_htn_thresholds
    )
  ),
  tar_target(
    moderation_complete_case_data,
    prepare_complete_case_data(
      data = moderation_analysis_data,
      model_outcome_spec = model_outcome_spec[
        analysis_profile %in% c("biomarker", "mri")
      ],
      predictors = predictors,
      base_covariates = base_covariates
    )
  ),

  tar_target(
    moderation_plasma_cv_data,
    prepare_plasma_cv_data(
      moderation_analysis_data,
      plasma_cv_spec,
      plasma_cv_cutoff
    )
  ),

  # Exploration: request individual targets to explore preparation without
  # fitting models.
  tar_target(
    missingness_preparation_audit,
    summarise_missingness_preparation(
      main_data = raw_main_data,
      batch_data = raw_biomarker_batches,
      variable_exclusion_spec = variable_exclusion_spec,
      prepared_data = shared_analysis_data
    )
  ),
  tar_target(
    missingness_variable_summary,
    summarise_variable_missingness(
      data = shared_analysis_data,
      predictors = predictors,
      model_outcome_spec = model_outcome_spec,
      base_covariates = base_covariates
    )
  ),
  tar_target(
    profile_config,
    unique(model_outcome_spec[, .(analysis_profile)])
  )
)
