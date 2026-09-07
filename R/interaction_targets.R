# BP-dipping moderation models share preparation, specifications, contrasts,
# prediction calculations, and panel exports with the main-effects pipeline.
# FDR families and between-group contrast differences are not yet specified.

fit_interaction <- function(
  data,
  analysis_profile,
  sleep_predictor,
  outcome,
  extra_covars,
  base_covariates,
  spline_covariates,
  knot_probs,
  moderator
) {
  interaction_data <- copy(data)
  moderator_values <- factor(interaction_data[[moderator]])
  interaction_data[, (moderator) := moderator_values]
  inputs <- prepare_model_inputs(
    data = interaction_data,
    sleep_predictor = sleep_predictor,
    outcome = outcome,
    covariates = unique(c(base_covariates, extra_covars, moderator)),
    spline_covariates = spline_covariates,
    knot_probs = knot_probs
  )
  model_data <- copy(inputs$model_data)
  moderator_values <- droplevels(model_data[[moderator]])
  model_data[, (moderator) := moderator_values]
  adjustment_terms <- inputs$adjustment_terms[
    inputs$adjustment_terms != moderator
  ]
  full_formula <- make_model_formula(
    outcome = outcome,
    terms = c(
      paste(inputs$sleep_term, "*", moderator),
      adjustment_terms
    )
  )
  reduced_formula <- make_model_formula(
    outcome = outcome,
    terms = c(inputs$sleep_term, moderator, adjustment_terms)
  )

  list(
    full_model = lm(full_formula, data = model_data),
    reduced_model = lm(reduced_formula, data = model_data),
    model_data = model_data,
    analysis_profile = analysis_profile,
    sleep_predictor = sleep_predictor,
    outcome = outcome,
    moderator = moderator,
    spline_knots = inputs$spline_knots,
    n_complete = inputs$n_complete,
    n_excluded_missing = inputs$n_excluded_missing
  )
}

extract_interaction_results <- function(model_bundle, contrast_probs) {
  model_data <- model_bundle$model_data
  moderator <- model_bundle$moderator
  contrasts <- make_sleep_contrasts(
    model_data = model_data,
    sleep_predictor = model_bundle$sleep_predictor,
    contrast_probs = contrast_probs
  )
  standard_test <- anova(
    model_bundle$reduced_model,
    model_bundle$full_model
  )
  hc3_test <- waldtest(
    model_bundle$reduced_model,
    model_bundle$full_model,
    vcov = vcovHC(model_bundle$full_model, type = "HC3")
  )
  # Row two jointly tests the interaction terms added to the additive model.
  standard_p_values <- standard_test[["Pr(>F)"]]
  hc3_p_values <- hc3_test[["Pr(>F)"]]
  standard_interaction_p <- standard_p_values[[2]]
  hc3_interaction_p <- hc3_p_values[[2]]
  subgroup_counts <- model_data[, .(n_subgroup = .N), by = c(moderator)]
  setnames(subgroup_counts, moderator, "subgroup")
  subgroup_counts[, subgroup := as.character(subgroup)]
  subgroup_levels <- c("Overall", levels(model_data[[moderator]]))

  results <- list()
  result_index <- 1L
  for (selected_inference_type in c("standard", "hc3")) {
    if (selected_inference_type == "standard") {
      interaction_p_value <- standard_interaction_p
    } else {
      interaction_p_value <- hc3_interaction_p
    }

    for (contrast_index in seq_len(nrow(contrasts))) {
      selected_contrast <- contrasts[contrast_index]
      overall <- extract_comparison(
        model = model_bundle$full_model,
        model_data = model_data,
        sleep_predictor = model_bundle$sleep_predictor,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        inference_type = selected_inference_type
      )
      overall[, `:=`(subgroup = "Overall", n_subgroup = nrow(model_data))]
      grouped <- extract_comparison(
        model = model_bundle$full_model,
        model_data = model_data,
        sleep_predictor = model_bundle$sleep_predictor,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        inference_type = selected_inference_type,
        by = moderator
      )
      setnames(grouped, moderator, "subgroup")
      grouped[, subgroup := as.character(subgroup)]
      grouped <- merge(
        grouped,
        subgroup_counts,
        by = "subgroup",
        all.x = TRUE,
        sort = FALSE
      )
      result <- rbindlist(list(overall, grouped), use.names = TRUE)
      result[, `:=`(
        analysis_profile = model_bundle$analysis_profile,
        sleep_predictor = model_bundle$sleep_predictor,
        outcome = model_bundle$outcome,
        moderator = model_bundle$moderator,
        subgroup = factor(subgroup, levels = subgroup_levels),
        contrast = selected_contrast$contrast,
        inference_type = selected_inference_type,
        from_percentile = selected_contrast$from_percentile,
        to_percentile = selected_contrast$to_percentile,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        interaction_p = interaction_p_value,
        n_complete = model_bundle$n_complete,
        n_excluded_missing = model_bundle$n_excluded_missing
      )]
      setorder(result, subgroup)
      setcolorder(
        result,
        c(
          "analysis_profile",
          "sleep_predictor",
          "outcome",
          "moderator",
          "subgroup",
          "contrast",
          "inference_type",
          "from_percentile",
          "to_percentile",
          "from_value",
          "to_value",
          "estimate",
          "std_error",
          "statistic",
          "p_value",
          "conf_low",
          "conf_high",
          "interaction_p",
          "n_complete",
          "n_excluded_missing",
          "n_subgroup"
        )
      )
      results[[result_index]] <- result
      result_index <- result_index + 1L
    }
  }
  rbindlist(results, use.names = TRUE)
}

build_interaction_plot <- function(
  prediction_bundle,
  moderator,
  moderator_label,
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
  x_limits <- quantile(prediction_bundle$sleep_values, probs = x_probs)
  rug_data <- data.table(
    sleep_value = prediction_bundle$sleep_values,
    subgroup = prediction_bundle$moderator_values
  )
  plot <- ggplot(
    prediction_bundle$predictions,
    aes(
      x = .data[[selected_predictor]],
      y = estimate,
      colour = .data[[moderator]],
      fill = .data[[moderator]],
      group = .data[[moderator]]
    )
  ) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      alpha = 0.1,
      colour = NA
    ) +
    geom_line() +
    geom_rug(
      data = rug_data,
      aes(x = sleep_value, colour = subgroup),
      sides = "b",
      alpha = 0.5,
      inherit.aes = FALSE
    ) +
    coord_cartesian(
      xlim = x_limits,
      ylim = outcome_display$y_limits[[1]],
      expand = FALSE
    ) +
    theme_classic() +
    labs(
      x = predictor_display$predictor_label,
      y = outcome_display$outcome_label,
      colour = moderator_label,
      fill = moderator_label
    )

  list(
    analysis_profile = prediction_bundle$analysis_profile,
    sleep_predictor = selected_predictor,
    outcome = selected_outcome,
    plot = plot
  )
}

write_interaction_results <- function(
  analysis_profile,
  results,
  metadata,
  outcome_plot_spec,
  panel_display_spec,
  predictor_display_spec
) {
  selected_profile <- analysis_profile
  output_directory <- file.path(
    "outputs",
    selected_profile,
    "interactions",
    "results"
  )
  filenames <- c(
    standard = "interaction_effects_standard.csv",
    hc3 = "interaction_effects_hc3.csv",
    metadata = "interaction_model_metadata.csv"
  )
  paths <- setNames(file.path(output_directory, filenames), names(filenames))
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
  fwrite(model_metadata, paths[["metadata"]])
  unname(paths)
}

interaction_targets <- list(
  tar_target(interaction_moderator, "BP24h_dipper"),
  tar_target(interaction_moderator_label, "BP dipping"),
  tar_target(
    interaction_model,
    {
      selected_profile <- model_spec_branch$analysis_profile
      fit_interaction(
        data = prepared_analysis_data[analysis_profile == selected_profile],
        analysis_profile = selected_profile,
        sleep_predictor = model_spec_branch$sleep_predictor,
        outcome = model_spec_branch$outcome,
        extra_covars = model_spec_branch$extra_covars[[1]],
        base_covariates = base_covariates,
        spline_covariates = spline_covariates,
        knot_probs = rcs_knot_probs,
        moderator = interaction_moderator
      )
    },
    pattern = map(model_spec_branch),
    iteration = "list"
  ),
  tar_target(
    interaction_result,
    extract_interaction_results(
      model_bundle = interaction_model,
      contrast_probs = contrast_probs
    ),
    pattern = map(interaction_model),
    iteration = "list"
  ),
  tar_target(
    interaction_model_metadata,
    {
      metadata <- extract_model_metadata(interaction_model)
      metadata[, moderator := interaction_model$moderator]
      metadata[]
    },
    pattern = map(interaction_model),
    iteration = "list"
  ),
  tar_target(
    interaction_results,
    merge(
      rbindlist(interaction_result, use.names = TRUE),
      outcome_result_spec,
      by = "outcome",
      all.x = TRUE,
      sort = FALSE
    )
  ),
  tar_target(
    interaction_model_metadata_table,
    merge(
      rbindlist(interaction_model_metadata, use.names = TRUE),
      outcome_result_spec,
      by = "outcome",
      all.x = TRUE,
      sort = FALSE
    )
  ),
  tar_target(
    interaction_prediction_grid,
    build_prediction_grid(
      model_bundle = interaction_model,
      grid_settings = plot_grid_settings,
      group_by = interaction_moderator
    ),
    pattern = map(interaction_model),
    iteration = "list"
  ),
  tar_target(
    interaction_prediction,
    {
      prediction <- calculate_plot_predictions(
        model_bundle = interaction_model,
        prediction_grid = interaction_prediction_grid,
        conf_level = plot_conf_level
      )
      prediction$moderator_values <- interaction_model$model_data[[
        interaction_moderator
      ]]
      prediction
    },
    pattern = map(interaction_model, interaction_prediction_grid),
    iteration = "list"
  ),
  tar_target(
    interaction_plot,
    build_interaction_plot(
      prediction_bundle = interaction_prediction,
      moderator = interaction_moderator,
      moderator_label = interaction_moderator_label,
      x_probs = plot_x_probs,
      outcome_plot_spec = outcome_plot_spec,
      predictor_display_spec = predictor_display_spec
    ),
    pattern = map(interaction_prediction),
    iteration = "list"
  ),
  tar_target(
    interaction_result_files,
    write_interaction_results(
      analysis_profile = profile_spec_branch$analysis_profile,
      results = interaction_results,
      metadata = interaction_model_metadata_table,
      outcome_plot_spec = outcome_plot_spec,
      panel_display_spec = panel_display_spec,
      predictor_display_spec = predictor_display_spec
    ),
    pattern = map(profile_spec_branch),
    format = "file"
  ),
  tar_target(
    interaction_panel_files,
    write_profile_panels(
      analysis_profile = profile_spec_branch$analysis_profile,
      sleep_predictors = sleep_predictors,
      plot_bundles = interaction_plot,
      panel_display_spec = panel_display_spec,
      settings = plot_export_settings,
      output_directory = file.path(
        "outputs",
        profile_spec_branch$analysis_profile,
        "interactions",
        "plots"
      )
    ),
    pattern = map(profile_spec_branch),
    format = "file"
  )
)
