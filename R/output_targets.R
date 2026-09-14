build_prediction_grid <- function(
  model_bundle,
  grid_settings,
  group_by = NULL
) {
  predictor <- model_bundle$predictor
  predictor_values <- model_bundle$model_data[[predictor]]
  grid_values <- seq(
    min(predictor_values),
    max(predictor_values),
    length.out = grid_settings$n_points
  )

  # Start with one row of representative covariate values.
  reference_row <- as.data.table(marginaleffects::datagrid(
    model = model_bundle$full_model,
    newdata = copy(model_bundle$model_data),
    grid_type = grid_settings$grid_type
  ))
  predictor_grid <- reference_row[rep(1L, length(grid_values))]
  # Parentheses assign to the column whose name is stored in predictor.
  predictor_grid[, (predictor) := grid_values]

  if (is.null(group_by)) {
    prediction_grid <- predictor_grid
  } else {
    observed_groups <- droplevels(model_bundle$model_data[[group_by]])
    group_levels <- levels(observed_groups)
    group_grids <- list()
    for (selected_group in group_levels) {
      group_grid <- copy(predictor_grid)
      group_grid[, (group_by) := factor(selected_group, levels = group_levels)]
      group_grids[[selected_group]] <- group_grid
    }
    prediction_grid <- rbindlist(group_grids, use.names = TRUE)
  }

  # Repeated reference rows need distinct prediction-row identifiers.
  prediction_grid[, rowid := seq_len(.N)]
  prediction_grid[]
}

calculate_plot_predictions <- function(
  model_bundle,
  prediction_grid,
  conf_level
) {
  prediction_data <- as.data.table(marginaleffects::predictions(
    model_bundle$full_model,
    newdata = copy(prediction_grid),
    conf_level = conf_level,
    vcov = NULL
  ))

  predictor <- model_bundle$predictor
  predictor_values <- model_bundle$model_data[[predictor]]
  list(
    analysis_profile = model_bundle$analysis_profile,
    predictor = predictor,
    outcome = model_bundle$outcome,
    predictions = prediction_data,
    predictor_values = predictor_values
  )
}

build_main_effect_plot <- function(
  prediction_bundle,
  x_probs,
  outcome_settings,
  predictor_display_spec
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
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.1) +
    geom_line() +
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

  list(
    analysis_profile = prediction_bundle$analysis_profile,
    predictor = selected_predictor,
    outcome = selected_outcome,
    plot = plot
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

find_plot_bundle <- function(
  plot_bundles,
  analysis_profile,
  predictor,
  outcome
) {
  for (bundle in plot_bundles) {
    if (
      identical(bundle$analysis_profile, analysis_profile) &&
        identical(bundle$predictor, predictor) &&
        identical(bundle$outcome, outcome)
    ) {
      return(bundle)
    }
  }
  stop(
    "No plot found for ",
    analysis_profile,
    "/",
    predictor,
    "/",
    outcome
  )
}

build_fluid_panel <- function(
  plot_bundles,
  analysis_profile,
  predictor,
  outcome_settings
) {
  panel_spec <- outcome_settings[panel == "fluid"]
  plots <- lapply(panel_spec$outcome, function(selected_outcome) {
    find_plot_bundle(
      plot_bundles = plot_bundles,
      analysis_profile = analysis_profile,
      predictor = predictor,
      outcome = selected_outcome
    )$plot
  })
  # CSV order fills each row left-to-right, then moves to the next row.
  row_starts <- seq.int(1L, length(plots), by = 2L)
  rows <- lapply(row_starts, function(first) {
    last <- min(first + 1L, length(plots))
    ggarrange(plotlist = plots[first:last], ncol = 2, nrow = 1)
  })
  labels <- panel_spec[row_starts, panel_label]
  ggarrange(
    plotlist = rows,
    ncol = 1,
    labels = labels
  )
}

build_mri_panel <- function(
  plot_bundles,
  analysis_profile,
  predictor,
  outcome_settings
) {
  panel_spec <- outcome_settings[panel == "mri"]
  plots <- lapply(panel_spec$outcome, function(selected_outcome) {
    find_plot_bundle(
      plot_bundles = plot_bundles,
      analysis_profile = analysis_profile,
      predictor = predictor,
      outcome = selected_outcome
    )$plot
  })
  ggarrange(
    plotlist = plots,
    ncol = 2,
    nrow = ceiling(length(plots) / 2),
    labels = panel_spec$panel_label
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
  model_spec,
  plot_bundles,
  outcome_settings,
  settings,
  output_directory
) {
  paths <- character()
  selected_profile <- analysis_profile
  profile_models <- model_spec[analysis_profile == selected_profile]

  for (selected_predictor in unique(profile_models$predictor)) {
    model_outcomes <- profile_models[predictor == selected_predictor, outcome]
    panels <- unique(outcome_settings[outcome %in% model_outcomes, panel])

    for (selected_panel in panels) {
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
        plot_bundles = plot_bundles,
        analysis_profile = selected_profile,
        predictor = selected_predictor,
        outcome_settings = outcome_settings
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
    main_effect_prediction_grid,
    build_prediction_grid(
      model_bundle = main_effect_model,
      grid_settings = plot_grid_settings
    ),
    pattern = map(main_effect_model),
    iteration = "list"
  ),
  tar_target(
    main_effect_prediction,
    calculate_plot_predictions(
      model_bundle = main_effect_model,
      prediction_grid = main_effect_prediction_grid,
      conf_level = plot_conf_level
    ),
    pattern = map(main_effect_model, main_effect_prediction_grid),
    iteration = "list"
  ),
  tar_target(
    main_effect_plot,
    build_main_effect_plot(
      prediction_bundle = main_effect_prediction,
      x_probs = plot_x_probs,
      outcome_settings = outcome_settings,
      predictor_display_spec = predictor_display_spec
    ),
    pattern = map(main_effect_prediction),
    iteration = "list"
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
      model_spec = model_spec,
      plot_bundles = main_effect_plot,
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
