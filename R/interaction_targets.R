# Deferred interaction analysis.
# This module preserves the pre-refactor implementation for later modernization.
# Its target list remains excluded from the pipeline list in _targets.R.

fit_interaction <- function(data, spec, var_labels) {
  sleep_var <- spec$sleep_var[[1L]]
  biomarker <- spec$biomarker[[1L]]
  interaction_covars <- c(
    "BP24h_dipper",
    "age",
    "sex",
    "bmi",
    "batch",
    "medhx_diabetes_new",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4_carrier"
  )
  vars_needed <- unique(c(biomarker, sleep_var, interaction_covars))
  model_data <- tidyr::drop_na(data, dplyr::all_of(vars_needed))
  n_excluded_missing <- nrow(data) - nrow(model_data)
  model_data$BP24h_dipper <- factor(model_data$BP24h_dipper)

  sleep_term <- make_rcs_term(model_data, sleep_var)
  age_term <- make_rcs_term(model_data, "age")
  bmi_term <- make_rcs_term(model_data, "bmi")
  formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(
      c(
        paste0(sleep_term, " * BP24h_dipper"),
        age_term,
        bmi_term,
        "sex",
        "batch",
        "medhx_diabetes_new",
        "depression_meds",
        "hypertensive_meds",
        "APOE_e4_carrier"
      ),
      collapse = " + "
    )
  ))
  model <- stats::lm(formula, data = model_data)

  interaction_terms <- broom::tidy(stats::anova(model)) |>
    dplyr::filter(
      grepl(":BP24h_dipper", term) | grepl("BP24h_dipper:", term)
    )
  p_int <- if (nrow(interaction_terms) > 0L) {
    min(interaction_terms$p.value, na.rm = TRUE)
  } else {
    NA_real_
  }
  quartiles <- stats::quantile(
    model_data[[sleep_var]],
    c(0.25, 0.75),
    na.rm = TRUE
  )
  comparison_args <- list(
    model,
    variables = stats::setNames(list(quartiles), sleep_var),
    newdata = model_data
  )

  overall_effect <- suppressWarnings(do.call(
    marginaleffects::avg_comparisons,
    comparison_args
  )) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      subgroup = "Overall",
      p_int = p_int,
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )
  stratified_effect <- suppressWarnings(do.call(
    marginaleffects::avg_comparisons,
    c(comparison_args, list(by = "BP24h_dipper"))
  )) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      p_int = p_int,
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )

  x_limits <- stats::quantile(
    model_data[[sleep_var]],
    probs = c(0.03, 0.97),
    na.rm = TRUE
  )
  plot <- marginaleffects::plot_predictions(
    model,
    condition = c(sleep_var, "BP24h_dipper")
  ) +
    ggplot2::geom_rug(
      data = model_data,
      ggplot2::aes(x = .data[[sleep_var]], color = BP24h_dipper),
      sides = "b",
      alpha = 0.5,
      inherit.aes = FALSE
    ) +
    ggplot2::coord_cartesian(xlim = x_limits, expand = FALSE) +
    ggplot2::theme_classic() +
    ggplot2::labs(
      x = unname(var_labels[[sleep_var]]),
      y = unname(var_labels[[biomarker]]),
      color = "BP dipping"
    )

  list(
    predictor = sleep_var,
    outcome = biomarker,
    result = dplyr::bind_rows(overall_effect, stratified_effect),
    plot = plot
  )
}

save_interaction_plot <- function(analysis, directory, suffix) {
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(
    directory,
    paste0(analysis$predictor, "_", analysis$outcome, suffix)
  )
  ggplot2::ggsave(
    filename = path,
    plot = analysis$plot,
    width = 6,
    height = 4,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  path
}

write_interaction_results <- function(analyses, path) {
  results <- dplyr::bind_rows(lapply(analyses, `[[`, "result"))
  utils::write.csv(results, path, row.names = FALSE)
  path
}

interaction_targets <- list(
  tar_target(
    interaction_analysis,
    fit_interaction(analysis_data, model_spec, var_labels),
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    interaction_plot_dir,
    file.path("Sleep_BP_Interaction_Plots")
  ),
  tar_target(
    interaction_plot_file,
    save_interaction_plot(
      interaction_analysis,
      interaction_plot_dir,
      "_BP_interaction.tiff"
    ),
    pattern = map(interaction_analysis),
    format = "file"
  ),
  tar_target(
    interaction_results_file,
    write_interaction_results(
      interaction_analysis,
      file.path("Sleep_BP_dipping_Interactions.csv")
    ),
    format = "file"
  )
)
