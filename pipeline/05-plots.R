# Stage 5: one image per plot view, rendered in parallel jobs. A job is one
# row of the job table (a cohort/profile/predictor, plus the moderator for the
# moderation paper); its nested tables are job inputs, sliced by vector
# iteration, not static branches.
plot_targets <- list(
  tar_target(
    plot_export_settings,
    list(
      width = 11.7,
      height = 8.3,
      units = "in",
      dpi = 300,
      background = "white"
    )
  ),
  # Change only this target to select the publication (PNG + PDF) report.
  tar_target(report_mode, "exploration"),
  tar_target(
    report_render_settings,
    make_report_render_settings(report_mode, plot_export_settings)
  ),
  tar_target(
    plot_x_limits,
    make_x_limits(shared_analysis_data, predictors, plot_x_probs)
  ),
  tar_target(
    report_plot_spec,
    make_scatter_variants(
      make_plot_specs(main_effect_prediction, outcome_settings, biomarker_pairs)
    )
  ),
  tar_target(
    report_plot_job,
    make_plot_jobs(
      report_plot_spec,
      main_effect_prediction,
      main_effect_observations,
      plot_x_limits,
      outcome_settings,
      predictor_display_spec
    )
  ),
  tar_target(
    report_plot_files,
    write_plot_job(report_plot_job, report_render_settings, output_root),
    pattern = map(report_plot_job),
    format = "file"
  ),

  # Moderation paper: always the exploration render, written under
  # <output_root>/moderation.
  tar_target(
    moderation_render_settings,
    make_report_render_settings("exploration", plot_export_settings)
  ),
  tar_target(
    moderation_x_limits,
    make_x_limits(moderation_analysis_data, predictors, plot_x_probs)
  ),
  tar_target(
    moderation_plot_spec,
    make_moderation_plot_specs(
      moderation_prediction,
      outcome_settings,
      moderation_biomarker_pairs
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

  # Exploration: one page of histograms per analysis profile.
  tar_target(
    exploration_histogram_file,
    save_histogram_page(
      data = shared_analysis_data,
      analysis_profile = profile_config$analysis_profile,
      predictors = predictors,
      model_outcome_spec = model_outcome_spec,
      base_covariates = base_covariates,
      output_root = output_root
    ),
    pattern = map(profile_config),
    format = "file"
  )
)
