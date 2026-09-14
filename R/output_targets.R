build_prediction_grid <- function(
  model_bundle,
  grid_settings,
  group_by = NULL
) {
  sleep_predictor <- model_bundle$sleep_predictor
  sleep_values <- model_bundle$model_data[[sleep_predictor]]
  grid_values <- seq(
    min(sleep_values),
    max(sleep_values),
    length.out = grid_settings$n_points
  )

  # Start with one row of representative covariate values.
  reference_row <- as.data.table(marginaleffects::datagrid(
    model = model_bundle$full_model,
    newdata = copy(model_bundle$model_data),
    grid_type = grid_settings$grid_type
  ))
  sleep_grid <- reference_row[rep(1L, length(grid_values))]
  # Parentheses assign to the column whose name is stored in sleep_predictor.
  sleep_grid[, (sleep_predictor) := grid_values]

  if (is.null(group_by)) {
    prediction_grid <- sleep_grid
  } else {
    observed_groups <- droplevels(model_bundle$model_data[[group_by]])
    group_levels <- levels(observed_groups)
    group_grids <- list()
    for (selected_group in group_levels) {
      group_grid <- copy(sleep_grid)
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

  sleep_predictor <- model_bundle$sleep_predictor
  sleep_values <- model_bundle$model_data[[sleep_predictor]]
  list(
    analysis_profile = model_bundle$analysis_profile,
    sleep_predictor = sleep_predictor,
    outcome = model_bundle$outcome,
    predictions = prediction_data,
    sleep_values = sleep_values
  )
}

build_main_effect_plot <- function(
  prediction_bundle,
  x_probs,
  outcome_plot_spec,
  predictor_display_spec
) {
  selected_predictor <- prediction_bundle$sleep_predictor
  selected_outcome <- prediction_bundle$outcome
  outcome_display <- outcome_plot_spec[outcome == selected_outcome]
  predictor_display <- predictor_display_spec[
    sleep_predictor == selected_predictor
  ]
  x_limits <- quantile(
    prediction_bundle$sleep_values,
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
      ylim = outcome_display$y_limits[[1]],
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
    sleep_predictor = selected_predictor,
    outcome = selected_outcome,
    plot = plot
  )
}

add_result_display_fields <- function(
  data,
  outcome_plot_spec,
  panel_display_spec,
  predictor_display_spec
) {
  displayed <- merge(
    copy(data),
    predictor_display_spec,
    by = "sleep_predictor",
    all.x = TRUE,
    sort = FALSE
  )
  displayed <- merge(
    displayed,
    outcome_plot_spec[, .(outcome, outcome_label)],
    by = "outcome",
    all.x = TRUE,
    sort = FALSE
  )
  merge(
    displayed,
    panel_display_spec[, .(outcome, outcome_display_order)],
    by = "outcome",
    all.x = TRUE,
    sort = FALSE
  )
}

order_result_export <- function(data, metadata = FALSE) {
  ordered <- copy(data)
  if (metadata) {
    setorder(ordered, predictor_display_order, outcome_display_order)
  } else {
    setorder(
      ordered,
      predictor_display_order,
      outcome_family,
      outcome_display_order,
      from_percentile,
      to_percentile,
      inference_type
    )
  }
  ordered[, c("predictor_display_order", "outcome_display_order") := NULL]
  ordered[]
}

prepare_result_export <- function(
  data,
  outcome_plot_spec,
  panel_display_spec,
  predictor_display_spec,
  metadata = FALSE
) {
  displayed <- add_result_display_fields(
    data = data,
    outcome_plot_spec = outcome_plot_spec,
    panel_display_spec = panel_display_spec,
    predictor_display_spec = predictor_display_spec
  )
  order_result_export(data = displayed, metadata = metadata)
}

write_profile_results <- function(
  analysis_profile,
  results,
  fdr_results,
  metadata,
  outcome_plot_spec,
  panel_display_spec,
  predictor_display_spec
) {
  selected_profile <- analysis_profile
  output_directory <- file.path(
    "outputs",
    selected_profile,
    "results"
  )
  filenames <- c(
    standard = "main_effects_standard.csv",
    hc3 = "main_effects_hc3.csv",
    hc3_fdr = "main_effects_hc3_fdr.csv",
    metadata = "main_effect_model_metadata.csv"
  )
  paths <- setNames(
    file.path(output_directory, filenames),
    names(filenames)
  )

  standard_results <- prepare_result_export(
    data = results[
      analysis_profile == selected_profile & inference_type == "standard"
    ],
    outcome_plot_spec = outcome_plot_spec,
    panel_display_spec = panel_display_spec,
    predictor_display_spec = predictor_display_spec
  )
  hc3_results <- prepare_result_export(
    data = results[
      analysis_profile == selected_profile & inference_type == "hc3"
    ],
    outcome_plot_spec = outcome_plot_spec,
    panel_display_spec = panel_display_spec,
    predictor_display_spec = predictor_display_spec
  )
  hc3_fdr_results <- prepare_result_export(
    data = fdr_results[analysis_profile == selected_profile],
    outcome_plot_spec = outcome_plot_spec,
    panel_display_spec = panel_display_spec,
    predictor_display_spec = predictor_display_spec
  )
  model_metadata <- prepare_result_export(
    data = metadata[analysis_profile == selected_profile],
    outcome_plot_spec = outcome_plot_spec,
    panel_display_spec = panel_display_spec,
    predictor_display_spec = predictor_display_spec,
    metadata = TRUE
  )

  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  fwrite(standard_results, paths[["standard"]])
  fwrite(hc3_results, paths[["hc3"]])
  fwrite(hc3_fdr_results, paths[["hc3_fdr"]])
  fwrite(model_metadata, paths[["metadata"]])
  unname(paths)
}

find_plot_bundle <- function(
  plot_bundles,
  analysis_profile,
  sleep_predictor,
  outcome
) {
  for (bundle in plot_bundles) {
    if (
      identical(bundle$analysis_profile, analysis_profile) &&
        identical(bundle$sleep_predictor, sleep_predictor) &&
        identical(bundle$outcome, outcome)
    ) {
      return(bundle)
    }
  }
  stop(
    "No plot found for ",
    analysis_profile,
    "/",
    sleep_predictor,
    "/",
    outcome
  )
}

build_fluid_panel <- function(
  plot_bundles,
  analysis_profile,
  sleep_predictor,
  panel_display_spec
) {
  outcomes <- c(
    ptau_plasma = "log_ptau217_mean_conc_plasma",
    ptau_csf = "log_ptau217_mean_conc_csf",
    gfap_plasma = "gfap_mean_conc_plasma",
    gfap_csf = "gfap_mean_conc_csf",
    nfl_plasma = "nfl_mean_conc_plasma",
    nfl_csf = "nfl_mean_conc_csf"
  )
  plots <- list()
  for (plot_name in names(outcomes)) {
    plots[[plot_name]] <- find_plot_bundle(
      plot_bundles = plot_bundles,
      analysis_profile = analysis_profile,
      sleep_predictor = sleep_predictor,
      outcome = outcomes[[plot_name]]
    )
  }
  rows <- list(
    ggarrange(plots$ptau_plasma$plot, plots$ptau_csf$plot, ncol = 2),
    ggarrange(plots$gfap_plasma$plot, plots$gfap_csf$plot, ncol = 2),
    ggarrange(plots$nfl_plasma$plot, plots$nfl_csf$plot, ncol = 2)
  )
  row_label_outcomes <- outcomes[c("ptau_plasma", "gfap_plasma", "nfl_plasma")]
  label_rows <- match(row_label_outcomes, panel_display_spec$outcome)
  labels <- panel_display_spec[label_rows, panel_label]
  ggarrange(
    plotlist = rows,
    ncol = 1,
    labels = labels
  )
}

build_mri_panel <- function(
  plot_bundles,
  analysis_profile,
  sleep_predictor,
  panel_display_spec
) {
  outcomes <- c(
    "hip_total",
    "corTh_total",
    "wmh_log",
    "fw_global",
    "bbbkw_global"
  )
  bundles <- list()
  for (selected_outcome in outcomes) {
    bundles[[selected_outcome]] <- find_plot_bundle(
      plot_bundles = plot_bundles,
      analysis_profile = analysis_profile,
      sleep_predictor = sleep_predictor,
      outcome = selected_outcome
    )
  }
  label_rows <- match(outcomes, panel_display_spec$outcome)
  labels <- panel_display_spec[label_rows, panel_label]
  plots <- lapply(bundles, function(bundle) {
    bundle$plot
  })
  ggarrange(
    plotlist = plots,
    ncol = 2,
    nrow = 3,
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
  sleep_predictors,
  plot_bundles,
  panel_display_spec,
  settings,
  output_directory
) {
  paths <- character()

  for (sleep_predictor in sleep_predictors) {
    fluid_panel <- build_fluid_panel(
      plot_bundles = plot_bundles,
      analysis_profile = analysis_profile,
      sleep_predictor = sleep_predictor,
      panel_display_spec = panel_display_spec
    )
    fluid_path <- file.path(
      output_directory,
      paste0(sleep_predictor, "_fluid_biomarkers.tiff")
    )
    paths <- c(
      paths,
      save_composite_panel(
        panel = fluid_panel,
        path = fluid_path,
        settings = settings
      )
    )

    if (analysis_profile == "mri") {
      mri_panel <- build_mri_panel(
        plot_bundles = plot_bundles,
        analysis_profile = analysis_profile,
        sleep_predictor = sleep_predictor,
        panel_display_spec = panel_display_spec
      )
      mri_path <- file.path(
        output_directory,
        paste0(sleep_predictor, "_mri_outcomes.tiff")
      )
      paths <- c(
        paths,
        save_composite_panel(
          panel = mri_panel,
          path = mri_path,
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
      outcome_plot_spec = outcome_plot_spec,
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
      metadata = main_effect_model_metadata_table,
      outcome_plot_spec = outcome_plot_spec,
      panel_display_spec = panel_display_spec,
      predictor_display_spec = predictor_display_spec
    ),
    pattern = map(profile_config),
    format = "file"
  ),
  tar_target(
    profile_panel_files,
    write_profile_panels(
      analysis_profile = profile_config$analysis_profile,
      sleep_predictors = unique(model_spec[
        analysis_profile == profile_config$analysis_profile,
        sleep_predictor
      ]),
      plot_bundles = main_effect_plot,
      panel_display_spec = panel_display_spec,
      settings = plot_export_settings,
      output_directory = file.path(
        "outputs",
        profile_config$analysis_profile,
        "plots"
      )
    ),
    pattern = map(profile_config),
    format = "file"
  )
)
