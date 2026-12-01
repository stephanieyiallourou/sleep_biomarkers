# Sleep × blood-pressure moderation paper (docs/moderation-plan.md).
# Writes only under <output_root>/moderation and always renders exploration mode.
moderation_targets <- list(
  # Specification
  tar_target(
    nocturnal_htn_thresholds,
    list(systolic = 120, diastolic = 70)
  ),
  tar_target(
    moderator_spec,
    data.table(
      moderator = c("nocturnal_htn", "BP24h_dipper", "BP24h_asleep_sys_mean"),
      label = c(
        "Nocturnal hypertension",
        "BP dipping",
        "Night-time systolic BP (mmHg)"
      ),
      type = c("binary", "binary", "continuous")
    )
  ),
  tar_target(moderator_probs, c(0.25, 0.50, 0.75)),
  tar_target(moderation_output_root, file.path(output_root, "moderation")),
  tar_target(
    moderation_render_settings,
    make_report_render_settings("exploration", plot_export_settings)
  ),

  # Preparation: the ABPM population and its own common complete-case cohort.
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

  # Modelling and inference
  tar_target(
    moderation_model_spec,
    make_moderation_specs(model_spec, moderator_spec)
  ),
  tar_target(
    moderation_model,
    fit_moderation(
      data = switch(
        moderation_model_spec$cohort,
        model_specific = moderation_analysis_data,
        paired = moderation_analysis_data,
        standard_complete = moderation_complete_case_data
      ),
      spec = moderation_model_spec,
      moderator_type = moderator_spec[
        moderator == moderation_model_spec$moderator,
        type
      ],
      base_covariates = base_covariates,
      spline_covariates = spline_covariates,
      knot_probs = rcs_knot_probs
    ),
    pattern = map(moderation_model_spec),
    iteration = "list"
  ),
  tar_target(
    moderation_result,
    extract_moderation_results(
      moderation_model,
      contrast_probs,
      moderator_probs
    ),
    pattern = map(moderation_model)
  ),
  tar_target(
    moderation_prediction,
    predict_moderation_curves(
      moderation_model,
      plot_conf_level,
      plot_x_probs,
      moderator_probs
    ),
    pattern = map(moderation_model)
  ),
  tar_target(
    moderation_observations,
    extract_moderation_observations(moderation_model),
    pattern = map(moderation_model)
  ),

  # Plots
  tar_target(
    moderation_x_limits,
    make_x_limits(moderation_analysis_data, predictors, plot_x_probs)
  ),
  tar_target(
    moderation_plot_spec,
    make_moderation_plot_specs(
      moderation_prediction,
      outcome_settings,
      biomarker_pairs
    )
  ),
  tar_target(
    moderation_plot_job,
    make_plot_jobs(
      moderation_plot_spec,
      moderation_prediction,
      moderation_observations,
      moderation_x_limits,
      outcome_settings,
      predictor_display_spec,
      keys = c("moderator", "cohort", "analysis_profile", "predictor")
    )
  ),
  tar_target(
    moderation_plot_files,
    write_plot_job(
      moderation_plot_job,
      moderation_render_settings,
      moderation_output_root,
      build_plot = moderation_plot_builder(moderator_spec),
      compose_plot = compose_moderation_plot
    ),
    pattern = map(moderation_plot_job),
    format = "file"
  ),

  # Demographics: unstratified, with the moderators included.
  tar_target(
    moderation_demographic_spec,
    rbind(
      demographic_spec,
      data.table(
        variable = c(
          "BP24h_asleep_sys_mean",
          "BP24h_asleep_dia_mean",
          "BP24h_dipper",
          "nocturnal_htn"
        ),
        label = c(
          "Night-time systolic BP (mmHg)",
          "Night-time diastolic BP (mmHg)",
          "BP dipping",
          "Nocturnal hypertension"
        ),
        section = "Blood pressure",
        type = c("continuous", "continuous", "categorical", "categorical")
      )
    )
  ),
  tar_target(
    moderation_demographic_tables,
    make_demographic_tables(
      moderation_analysis_data,
      moderation_complete_case_data,
      biomarker_pairs,
      moderation_demographic_spec
    )
  ),

  # Exports and report
  tar_target(
    moderation_result_file,
    write_moderation_results(
      moderation_result,
      outcome_settings,
      predictor_display_spec,
      moderation_output_root
    ),
    format = "file"
  ),
  tar_target(
    moderation_plot_fragment,
    write_report_plot_fragment(
      moderation_plot_spec,
      moderation_plot_files,
      moderation_render_settings,
      moderation_output_root,
      keys = c("moderator", "cohort", "analysis_profile", "predictor")
    ),
    pattern = map(moderation_plot_files),
    format = "file",
    retrieval = "worker"
  ),
  tar_target(
    moderation_payload_file,
    write_moderation_payload(
      moderation_plot_fragment,
      moderation_result,
      moderation_demographic_tables,
      moderator_spec,
      outcome_settings,
      predictor_display_spec,
      moderation_output_root,
      moderation_render_settings
    ),
    format = "file"
  ),
  tarchetypes::tar_quarto(
    moderation_report_shell,
    path = "report/moderation.qmd",
    extra_files = c(
      "report/report.css",
      "report/moderation-controls.html",
      "report/report-common.js",
      "report/moderation.js"
    ),
    quiet = TRUE
  ),
  tar_target(
    moderation_report,
    publish_report(
      moderation_report_shell,
      moderation_payload_file,
      moderation_output_root,
      mode = "exploration",
      filename = "sleep-bp-moderation-exploration.html",
      shell_html = "moderation.html"
    ),
    format = "file"
  )
)
