# Stage 4: tables and curves from models. The per-cohort models arrive as
# symbols in cohort_values (stage 3), and the per-cohort results are combined
# back into one table each, so downstream stages filter on the key columns.
model_values <- cohort_values[, .(
  chosen_cohort,
  main_model = rlang::syms(paste0("main_effect_model_", chosen_cohort)),
  moderation_model = rlang::syms(paste0("moderation_model_", chosen_cohort))
)]

cohort_results <- tar_map(
  values = model_values,
  names = chosen_cohort,
  tar_target(
    main_effect_result_part,
    extract_main_effect_results(
      model_bundle = main_model,
      contrast_probs = contrast_probs
    ),
    pattern = map(main_model)
  ),
  tar_target(
    matched_sensitivity_part,
    extract_matched_comparison(main_model, contrast_probs),
    pattern = map(main_model)
  ),
  tar_target(
    main_effect_observation_part,
    extract_plot_observations(main_model),
    pattern = map(main_model)
  ),
  tar_target(
    main_effect_curve_part,
    predict_model_curves(main_model, plot_conf_level, plot_x_probs),
    pattern = map(main_model)
  ),
  tar_target(
    moderation_result_part,
    extract_moderation_results(
      moderation_model,
      contrast_probs,
      moderator_probs
    ),
    pattern = map(moderation_model)
  ),
  tar_target(
    moderation_prediction_part,
    predict_moderation_curves(
      moderation_model,
      plot_conf_level,
      plot_x_probs,
      moderator_probs
    ),
    pattern = map(moderation_model)
  ),
  tar_target(
    moderation_observation_part,
    extract_moderation_observations(moderation_model),
    pattern = map(moderation_model)
  )
)

result_targets <- list(
  # Inference decisions
  tar_target(
    contrast_probs,
    c(lower = 0.25, middle = 0.50, upper = 0.75)
  ),
  tar_target(fdr_method, "BH"),
  tar_target(fdr_threshold, 0.10),
  tar_target(plot_conf_level, 0.95),
  tar_target(
    plot_x_probs,
    c(lower = 0.03, upper = 0.97)
  ),
  cohort_results,
  tar_combine(
    main_effect_result,
    cohort_results$main_effect_result_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      model_spec
    )
  ),
  tar_combine(
    matched_sensitivity_results,
    cohort_results$matched_sensitivity_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      model_spec,
      result_keys = c("sensitivity_profile", "cohort", "predictor", "outcome")
    )
  ),
  tar_combine(
    main_effect_observations,
    cohort_results$main_effect_observation_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      model_spec
    )
  ),
  tar_combine(
    main_effect_prediction,
    cohort_results$main_effect_curve_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      model_spec
    )
  ),
  tar_combine(
    moderation_result,
    cohort_results$moderation_result_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      moderation_model_spec,
      keys = c(
        "moderator",
        "analysis_profile",
        "cohort",
        "predictor",
        "outcome"
      )
    )
  ),
  tar_combine(
    moderation_prediction,
    cohort_results$moderation_prediction_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      moderation_model_spec,
      keys = c(
        "moderator",
        "analysis_profile",
        "cohort",
        "predictor",
        "outcome"
      )
    )
  ),
  tar_combine(
    moderation_observations,
    cohort_results$moderation_observation_part,
    command = in_spec_order(
      rbindlist(list(!!!.x), use.names = TRUE),
      moderation_model_spec,
      keys = c(
        "moderator",
        "analysis_profile",
        "cohort",
        "predictor",
        "outcome"
      )
    )
  ),
  tar_target(
    main_effect_results,
    merge(
      main_effect_result,
      outcome_settings[, .(outcome, outcome_family)],
      by = "outcome",
      all.x = TRUE,
      sort = FALSE
    )
  ),
  tar_target(
    main_effect_fdr_results,
    {
      adjusted <- copy(main_effect_results[inference_type == "hc3"])
      adjusted[,
        q_value_fdr := p.adjust(p_value, method = fdr_method),
        by = .(analysis_profile, cohort, predictor, outcome_family)
      ]
      adjusted[, significant_fdr := q_value_fdr < fdr_threshold]
      adjusted[]
    }
  ),
  tar_target(
    primary_cohort_count_comparison,
    {
      counts <- unique(main_effect_results[
        analysis_profile %in%
          c("biomarker", "mri") &
          cohort %in% c("model_specific", "standard_complete"),
        .(analysis_profile, predictor, outcome, cohort, n_complete)
      ])
      comparison <- dcast(
        counts,
        analysis_profile + predictor + outcome ~ cohort,
        value.var = "n_complete"
      )
      comparison[, additional_exclusions := model_specific - standard_complete]
      comparison[]
    }
  ),

  # Demographics
  tar_target(
    demographic_spec,
    data.table(
      variable = c(
        "age",
        "sex",
        "bmi",
        "APOE_e4_carrier",
        "diabetes_meds",
        "depression_meds",
        "hypertensive_meds",
        "psg_tst",
        "psg_se",
        "psg_n1_per",
        "psg_n2_per",
        "psg_n3_per",
        "psg_rem_per",
        "psg_waso",
        "psg_ahi_total_all"
      ),
      label = c(
        "Age",
        "Sex",
        "BMI",
        "APOE ε4 carrier",
        "Diabetes medication",
        "Depression medication",
        "Hypertension medication",
        "Total sleep time",
        "Sleep efficiency",
        "N1 (%)",
        "N2 (%)",
        "N3 (%)",
        "REM (%)",
        "Wake after sleep onset",
        "AHI"
      ),
      section = c(rep("Demographic", 3), rep("Clinical", 4), rep("Sleep", 8)),
      type = c(
        "continuous",
        "categorical",
        "continuous",
        rep("categorical", 4),
        rep("continuous", 8)
      )
    )
  ),
  tar_target(
    demographic_tables,
    make_demographic_tables(
      shared_analysis_data,
      standard_complete_case_data,
      biomarker_pairs,
      demographic_spec
    )
  ),
  tar_target(
    moderation_demographic_spec,
    rbind(
      demographic_spec,
      data.table(
        variable = c(
          "BP24h_asleep_sys_mean",
          "BP24h_asleep_dia_mean",
          "BP24h_asleep_sys_dip_percent",
          "BP24h_dipper",
          "nocturnal_htn"
        ),
        label = c(
          "Night-time systolic BP (mmHg)",
          "Night-time diastolic BP (mmHg)",
          "Night-time systolic BP dip (%)",
          "BP dipping",
          "Nocturnal hypertension"
        ),
        section = "Blood pressure",
        type = c(
          "continuous",
          "continuous",
          "continuous",
          "categorical",
          "categorical"
        )
      )
    )
  ),
  tar_target(
    moderation_demographic_tables,
    make_demographic_tables(
      moderation_analysis_data,
      moderation_complete_case_data,
      moderation_biomarker_pairs,
      moderation_demographic_spec
    )
  ),

  # Result exports: one folder of tables per profile and cohort.
  tar_target(
    profile_cohort_spec,
    unique(model_spec[, .(analysis_profile, cohort)])
  ),
  tar_target(
    profile_result_files,
    write_profile_results(
      profile_cohort_spec$analysis_profile,
      main_effect_results[cohort == profile_cohort_spec$cohort],
      main_effect_fdr_results[cohort == profile_cohort_spec$cohort],
      outcome_settings,
      predictor_display_spec,
      if (profile_cohort_spec$cohort == "model_specific") {
        output_root
      } else {
        file.path(output_root, profile_cohort_spec$cohort)
      }
    ),
    pattern = map(profile_cohort_spec),
    format = "file"
  ),
  tar_target(
    sensitivity_comparison_file,
    write_comparison_export(
      matched_sensitivity_results,
      outcome_settings,
      predictor_display_spec,
      output_root
    ),
    format = "file"
  ),
  tar_target(moderation_output_root, file.path(output_root, "moderation")),
  tar_target(
    moderation_result_file,
    write_moderation_results(
      moderation_result,
      outcome_settings,
      predictor_display_spec,
      moderation_output_root
    ),
    format = "file"
  )
)
