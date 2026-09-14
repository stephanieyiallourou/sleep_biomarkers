calculate_plot_predictions <- function(
  model_bundle,
  conf_level,
  moderator = NULL
) {
  # Delegate the conditional grid and prediction calculations to marginaleffects.
  prediction_data <- as.data.table(marginaleffects::plot_predictions(
    model_bundle$full_model,
    condition = c(model_bundle$predictor, moderator),
    conf_level = conf_level,
    vcov = NULL,
    draw = FALSE
  ))

  predictor <- model_bundle$predictor
  predictor_values <- model_bundle$model_data[[predictor]]
  prediction <- list(
    analysis_profile = model_bundle$analysis_profile,
    predictor = predictor,
    outcome = model_bundle$outcome,
    predictions = prediction_data,
    predictor_values = predictor_values
  )
  if (!is.null(moderator)) {
    prediction$moderator_values <- model_bundle$model_data[[moderator]]
  }
  prediction
}

build_effect_plot <- function(
  prediction_bundle,
  x_probs,
  outcome_settings,
  predictor_display_spec,
  moderator = NULL,
  moderator_label = NULL
) {
  selected_predictor <- prediction_bundle$predictor
  selected_outcome <- prediction_bundle$outcome
  outcome_display <- outcome_settings[outcome == selected_outcome]
  predictor_display <- predictor_display_spec[
    predictor == selected_predictor
  ]
  x_limits <- quantile(
    prediction_bundle$predictor_values,
    probs = x_probs,
    na.rm = TRUE
  )

  plot <- ggplot(
    prediction_bundle$predictions,
    aes(x = .data[[selected_predictor]], y = estimate)
  ) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      alpha = 0.1,
      colour = NA
    ) +
    geom_line()

  if (!is.null(moderator)) {
    rug_data <- data.table(
      predictor_value = prediction_bundle$predictor_values,
      subgroup = prediction_bundle$moderator_values
    )
    plot <- plot +
      aes(
        colour = .data[[moderator]],
        fill = .data[[moderator]],
        group = .data[[moderator]]
      ) +
      geom_rug(
        data = rug_data,
        aes(x = predictor_value, colour = subgroup),
        sides = "b",
        alpha = 0.5,
        inherit.aes = FALSE
      ) +
      labs(colour = moderator_label, fill = moderator_label)
  }

  plot <- plot +
    coord_cartesian(
      xlim = x_limits,
      ylim = c(outcome_display$y_min, outcome_display$y_max),
      expand = FALSE
    ) +
    theme_classic() +
    labs(
      title = NULL,
      x = predictor_display$predictor_label,
      y = outcome_display$outcome_label
    )

  data.table(
    analysis_profile = prediction_bundle$analysis_profile,
    predictor = selected_predictor,
    outcome = selected_outcome,
    plot = list(plot)
  )
}

prepare_result_export <- function(
  data,
  outcome_settings,
  predictor_display_spec
) {
  displayed <- merge(
    copy(data),
    predictor_display_spec,
    by = "predictor",
    all.x = TRUE,
    sort = FALSE
  )
  merge(
    displayed,
    outcome_settings[, .(outcome, outcome_label)],
    by = "outcome",
    all.x = TRUE,
    sort = FALSE
  )
}

write_profile_results <- function(
  analysis_profile,
  results,
  fdr_results,
  outcome_settings,
  predictor_display_spec,
  output_root
) {
  selected_profile <- analysis_profile
  output_directory <- file.path(
    output_root,
    selected_profile,
    "results"
  )
  filenames <- c(
    standard = "main_effects_standard.csv",
    hc3 = "main_effects_hc3.csv",
    hc3_fdr = "main_effects_hc3_fdr.csv"
  )
  paths <- setNames(
    file.path(output_directory, filenames),
    names(filenames)
  )

  standard_results <- prepare_result_export(
    data = results[
      analysis_profile == selected_profile & inference_type == "standard"
    ],
    outcome_settings = outcome_settings,
    predictor_display_spec = predictor_display_spec
  )
  hc3_results <- prepare_result_export(
    data = results[
      analysis_profile == selected_profile & inference_type == "hc3"
    ],
    outcome_settings = outcome_settings,
    predictor_display_spec = predictor_display_spec
  )
  hc3_fdr_results <- prepare_result_export(
    data = fdr_results[analysis_profile == selected_profile],
    outcome_settings = outcome_settings,
    predictor_display_spec = predictor_display_spec
  )

  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  fwrite(standard_results, paths[["standard"]])
  fwrite(hc3_results, paths[["hc3"]])
  fwrite(hc3_fdr_results, paths[["hc3_fdr"]])
  unname(paths)
}

build_fluid_panel <- function(plots, labels) {
  # CSV order fills each row left-to-right, then moves to the next row.
  row_starts <- seq.int(1L, length(plots), by = 2L)
  rows <- lapply(row_starts, function(first) {
    last <- min(first + 1L, length(plots))
    ggarrange(plotlist = plots[first:last], ncol = 2, nrow = 1)
  })
  ggarrange(
    plotlist = rows,
    ncol = 1,
    labels = labels[row_starts]
  )
}

build_mri_panel <- function(plots, labels) {
  ggarrange(
    plotlist = plots,
    ncol = 2,
    nrow = ceiling(length(plots) / 2),
    labels = labels
  )
}

save_composite_panel <- function(panel, path, settings) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = path,
    plot = panel,
    device = "tiff",
    width = settings$width,
    height = settings$height,
    units = settings$units,
    dpi = settings$dpi,
    compression = settings$compression,
    bg = settings$background
  )
  path
}

write_profile_panels <- function(
  analysis_profile,
  plot_table,
  outcome_settings,
  settings,
  output_directory
) {
  paths <- character()
  selected_profile <- analysis_profile
  profile_plots <- plot_table[analysis_profile == selected_profile]

  for (selected_predictor in unique(profile_plots$predictor)) {
    predictor_plots <- profile_plots[predictor == selected_predictor]
    panels <- unique(
      outcome_settings[outcome %in% predictor_plots$outcome, panel]
    )

    for (selected_panel in panels) {
      panel_spec <- outcome_settings[panel == selected_panel]
      panel_plots <- predictor_plots[
        match(panel_spec$outcome, predictor_plots$outcome)
      ]
      # The two builders retain their distinct labelling styles and filenames.
      panel_builder <- switch(
        selected_panel,
        fluid = build_fluid_panel,
        mri = build_mri_panel
      )
      suffix <- switch(
        selected_panel,
        fluid = "_fluid_biomarkers.tiff",
        mri = "_mri_outcomes.tiff"
      )
      composite_panel <- panel_builder(
        plots = panel_plots$plot,
        labels = panel_spec$panel_label
      )
      path <- file.path(output_directory, paste0(selected_predictor, suffix))
      paths <- c(
        paths,
        save_composite_panel(
          panel = composite_panel,
          path = path,
          settings = settings
        )
      )
    }
  }

  paths
}

output_targets <- list(
  tar_target(
    main_effect_prediction,
    calculate_plot_predictions(
      model_bundle = main_effect_model,
      conf_level = plot_conf_level
    ),
    pattern = map(main_effect_model),
    iteration = "list"
  ),
  tar_target(
    main_effect_plot,
    build_effect_plot(
      prediction_bundle = main_effect_prediction,
      x_probs = plot_x_probs,
      outcome_settings = outcome_settings,
      predictor_display_spec = predictor_display_spec
    ),
    pattern = map(main_effect_prediction)
  ),
  tar_target(
    profile_result_files,
    write_profile_results(
      analysis_profile = profile_config$analysis_profile,
      results = main_effect_results,
      fdr_results = main_effect_fdr_results,
      outcome_settings = outcome_settings,
      predictor_display_spec = predictor_display_spec,
      output_root = output_root
    ),
    pattern = map(profile_config),
    format = "file"
  ),
  tar_target(
    profile_panel_files,
    write_profile_panels(
      analysis_profile = profile_config$analysis_profile,
      plot_table = main_effect_plot,
      outcome_settings = outcome_settings,
      settings = plot_export_settings,
      output_directory = file.path(
        output_root,
        profile_config$analysis_profile,
        "plots"
      )
    ),
    pattern = map(profile_config),
    format = "file"
  )
)
