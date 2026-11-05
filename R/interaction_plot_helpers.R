# Retain the disabled interaction pipeline's plotting interface. It is not part
# of the main-effects report; enabling interactions remains a separate decision.
calculate_plot_predictions <- function(
  model_bundle,
  conf_level,
  moderator = NULL
) {
  prediction_data <- as.data.table(marginaleffects::plot_predictions(
    model_bundle$full_model,
    condition = c(model_bundle$predictor, moderator),
    conf_level = conf_level,
    vcov = NULL,
    draw = FALSE
  ))
  list(
    analysis_profile = model_bundle$analysis_profile,
    cohort = model_bundle$cohort,
    predictor = model_bundle$predictor,
    outcome = model_bundle$outcome,
    predictions = prediction_data,
    predictor_values = model_bundle$model_data[[model_bundle$predictor]],
    moderator_values = model_bundle$model_data[[moderator]]
  )
}

build_effect_plot <- function(
  prediction_bundle,
  x_probs,
  outcome_settings,
  predictor_display_spec,
  moderator,
  moderator_label
) {
  selected_predictor <- prediction_bundle$predictor
  selected_outcome <- prediction_bundle$outcome
  display <- outcome_settings[outcome == selected_outcome]
  predictor_display <- predictor_display_spec[predictor == selected_predictor]
  rug <- data.table(
    predictor_value = prediction_bundle$predictor_values,
    subgroup = prediction_bundle$moderator_values
  )
  plot <- ggplot(
    prediction_bundle$predictions,
    aes(
      x = .data[[selected_predictor]],
      y = estimate,
      colour = .data[[moderator]],
      fill = .data[[moderator]]
    )
  ) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      alpha = .1,
      colour = NA
    ) +
    geom_line() +
    geom_rug(
      data = rug,
      aes(x = predictor_value, colour = subgroup),
      sides = "b",
      alpha = .5,
      inherit.aes = FALSE
    ) +
    coord_cartesian(
      xlim = quantile(
        prediction_bundle$predictor_values,
        x_probs,
        na.rm = TRUE
      ),
      ylim = c(display$y_min, display$y_max),
      expand = FALSE
    ) +
    cowplot::theme_cowplot() +
    labs(
      x = predictor_display$predictor_label,
      y = display$outcome_label,
      colour = moderator_label,
      fill = moderator_label
    )
  data.table(
    analysis_profile = prediction_bundle$analysis_profile,
    cohort = prediction_bundle$cohort,
    predictor = selected_predictor,
    outcome = selected_outcome,
    plot = list(plot)
  )
}

write_profile_panels <- function(
  analysis_profile,
  plot_table,
  outcome_settings,
  settings,
  output_directory
) {
  selected_profile <- analysis_profile
  profile <- plot_table[analysis_profile == selected_profile]
  paths <- character()
  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
  for (selected_predictor in unique(profile$predictor)) {
    plots <- profile[predictor == selected_predictor]
    for (selected_panel in unique(outcome_settings[
      outcome %in% plots$outcome,
      panel
    ])) {
      panel_spec <- outcome_settings[
        panel == selected_panel & outcome %in% plots$outcome
      ]
      ordered <- plots[match(panel_spec$outcome, outcome)]
      panel <- cowplot::plot_grid(
        plotlist = ordered$plot,
        ncol = 2,
        labels = "AUTO"
      )
      path <- file.path(
        output_directory,
        paste0(selected_predictor, "_", selected_panel, ".png")
      )
      ggsave(
        path,
        panel,
        width = settings$width,
        height = settings$height,
        units = settings$units,
        dpi = settings$dpi,
        bg = settings$background
      )
      paths <- c(paths, path)
    }
  }
  paths
}
