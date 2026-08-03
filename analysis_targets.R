make_rcs_term <- function(data, var, probs = c(0.1, 0.5, 0.9)) {
  knots <- unique(stats::quantile(data[[var]], probs = probs, na.rm = TRUE))

  if (length(knots) >= 3L) {
    paste0("rcs(", var, ", c(", paste0(knots, collapse = ","), "))")
  } else {
    var
  }
}

fit_main_effect <- function(data, spec, covars, var_labels, y_limits) {
  sleep_var <- spec$sleep_var[[1L]]
  biomarker <- spec$biomarker[[1L]]
  vars_needed <- unique(c(biomarker, sleep_var, covars))
  model_data <- tidyr::drop_na(data, dplyr::all_of(vars_needed))
  n_excluded_missing <- nrow(data) - nrow(model_data)

  sleep_term <- make_rcs_term(model_data, sleep_var)
  age_term <- make_rcs_term(model_data, "age")
  bmi_term <- make_rcs_term(model_data, "bmi")
  adjustment_terms <- c(
    age_term,
    bmi_term,
    "sex",
    "batch",
    "medhx_diabetes_new",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4e4_carrier"
  )

  full_formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(c(sleep_term, adjustment_terms), collapse = " + ")
  ))
  reduced_formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(adjustment_terms, collapse = " + ")
  ))
  model <- stats::lm(full_formula, data = model_data)
  reduced_model <- stats::lm(reduced_formula, data = model_data)
  sleep_p <- stats::anova(reduced_model, model)$`Pr(>F)`[[2L]]
  quartiles <- stats::quantile(
    model_data[[sleep_var]],
    c(0.25, 0.75),
    na.rm = TRUE
  )

  result <- suppressWarnings(
    marginaleffects::avg_comparisons(
      model,
      variables = stats::setNames(list(quartiles), sleep_var),
      newdata = model_data
    )
  ) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      spline_p = sleep_p,
      contrast = paste0(sleep_var, " (75th vs 25th percentile)"),
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )

  x_limits <- stats::quantile(
    model_data[[sleep_var]],
    probs = c(0.03, 0.97),
    na.rm = TRUE
  )
  plot <- marginaleffects::plot_predictions(model, condition = sleep_var) +
    ggplot2::coord_cartesian(
      xlim = x_limits,
      ylim = y_limits[[biomarker]],
      expand = FALSE
    ) +
    ggplot2::theme_classic() +
    ggplot2::labs(
      x = unname(var_labels[[sleep_var]]),
      y = unname(var_labels[[biomarker]])
    )

  list(
    predictor = sleep_var,
    outcome = biomarker,
    result = result,
    plot = plot
  )
}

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
    "APOE_e4e4_carrier"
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
        "APOE_e4e4_carrier"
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

analysis_targets <- list(
  tar_target(
    model_spec,
    split(
      tidyr::expand_grid(sleep_var = sleep_predictors, biomarker = outcomes),
      seq_len(length(sleep_predictors) * length(outcomes))
    ),
    iteration = "list"
  ),
  tar_target(
    main_effect_analysis,
    fit_main_effect(analysis_data, model_spec, covars, var_labels, y_limits),
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    interaction_analysis,
    fit_interaction(analysis_data, model_spec, var_labels),
    pattern = map(model_spec),
    iteration = "list"
  )
)
