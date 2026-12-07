# Stage 6: the self-contained HTML reports. The Quarto shells hold no data; the
# payload target streams plot fragments and tables into them. Each run writes
# under its own output_root, so synthetic and real reports never overlap.
report_targets <- list(
  tar_target(
    report_plot_fragment,
    write_report_plot_fragment(
      report_plot_spec,
      report_plot_files,
      report_render_settings,
      output_root
    ),
    pattern = map(report_plot_files),
    format = "file",
    retrieval = "worker"
  ),
  tar_target(
    report_payload_file,
    write_report_payload(
      report_plot_fragment,
      main_effect_results,
      main_effect_fdr_results,
      matched_sensitivity_results,
      demographic_tables,
      outcome_settings,
      predictor_display_spec,
      output_root,
      report_render_settings
    ),
    format = "file"
  ),
  tarchetypes::tar_quarto(
    report_shell,
    path = "report/results.qmd",
    extra_files = c(
      "report/report.css",
      "report/controls.html",
      "report/report-common.js",
      "report/report.js"
    ),
    quiet = TRUE
  ),
  tar_target(
    results_report,
    publish_report(report_shell, report_payload_file, output_root, report_mode),
    format = "file"
  ),

  # Moderation paper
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
