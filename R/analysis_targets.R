make_rcs_term <- function(variable, knots) {
  paste0(
    "rcs(",
    variable,
    ", c(",
    paste(knots, collapse = ","),
    "))"
  )
}

make_model_formula <- function(outcome, terms) {
  as.formula(
    paste(
      outcome,
      "~",
      paste(terms, collapse = " + ")
    )
  )
}

prepare_model_inputs <- function(
  data,
  sleep_predictor,
  outcome,
  covariates,
  spline_covariates,
  knot_probs
) {
  vars_needed <- unique(c(outcome, sleep_predictor, covariates))

  # The .. prefix selects columns named in vars_needed, not a column called vars_needed.
  required_data <- data[, ..vars_needed]
  complete_rows <- complete.cases(required_data)
  model_data <- data[complete_rows, ..vars_needed]
  n_complete <- nrow(model_data)
  n_excluded_missing <- nrow(data) - n_complete

  spline_variables <- c(sleep_predictor, spline_covariates)
  spline_knots <- list()
  for (variable in spline_variables) {
    spline_knots[[variable]] <- quantile(
      model_data[[variable]],
      probs = knot_probs,
      na.rm = TRUE
    )
  }

  sleep_term <- make_rcs_term(
    variable = sleep_predictor,
    knots = spline_knots[[sleep_predictor]]
  )
  adjustment_terms <- character()
  for (variable in covariates) {
    if (variable %in% spline_covariates) {
      adjustment_terms[[variable]] <- make_rcs_term(
        variable = variable,
        knots = spline_knots[[variable]]
      )
    } else {
      adjustment_terms[[variable]] <- variable
    }
  }

  list(
    model_data = model_data,
    spline_knots = spline_knots,
    sleep_term = sleep_term,
    adjustment_terms = adjustment_terms,
    n_complete = n_complete,
    n_excluded_missing = n_excluded_missing
  )
}

fit_main_effect <- function(
  data,
  analysis_profile,
  sleep_predictor,
  outcome,
  extra_covars,
  base_covariates,
  spline_covariates,
  knot_probs
) {
  inputs <- prepare_model_inputs(
    data = data,
    sleep_predictor = sleep_predictor,
    outcome = outcome,
    covariates = unique(c(base_covariates, extra_covars)),
    spline_covariates = spline_covariates,
    knot_probs = knot_probs
  )
  model_data <- inputs$model_data
  full_formula <- make_model_formula(
    outcome = outcome,
    terms = c(inputs$sleep_term, inputs$adjustment_terms)
  )
  reduced_formula <- make_model_formula(
    outcome = outcome,
    terms = inputs$adjustment_terms
  )

  list(
    full_model = lm(full_formula, data = model_data),
    reduced_model = lm(reduced_formula, data = model_data),
    model_data = model_data,
    analysis_profile = analysis_profile,
    sleep_predictor = sleep_predictor,
    outcome = outcome,
    spline_knots = inputs$spline_knots,
    n_complete = inputs$n_complete,
    n_excluded_missing = inputs$n_excluded_missing
  )
}

extract_comparison <- function(
  model,
  model_data,
  sleep_predictor,
  from_value,
  to_value,
  inference_type,
  by = NULL
) {
  variables <- list()
  variables[[sleep_predictor]] <- c(from_value, to_value)

  # NULL retains the model's standard covariance; HC3 is calculated explicitly.
  covariance <- NULL
  if (inference_type == "hc3") {
    covariance <- vcovHC(model, type = "HC3")
  }

  if (is.null(by)) {
    if (inference_type == "standard") {
      comparison <- avg_comparisons(
        model = model,
        variables = variables,
        newdata = model_data
      )
    } else {
      comparison <- avg_comparisons(
        model = model,
        variables = variables,
        newdata = model_data,
        vcov = covariance
      )
    }
  } else {
    if (inference_type == "standard") {
      comparison <- avg_comparisons(
        model = model,
        variables = variables,
        newdata = model_data,
        by = by
      )
    } else {
      comparison <- avg_comparisons(
        model = model,
        variables = variables,
        newdata = model_data,
        by = by,
        vcov = covariance
      )
    }
  }
  comparison <- as.data.table(comparison)
  setnames(
    comparison,
    c("std.error", "p.value", "conf.low", "conf.high"),
    c("std_error", "p_value", "conf_low", "conf_high")
  )
  result_columns <- c(
    by,
    "estimate",
    "std_error",
    "statistic",
    "p_value",
    "conf_low",
    "conf_high"
  )
  comparison[, ..result_columns]
}

make_sleep_contrasts <- function(model_data, sleep_predictor, contrast_probs) {
  sorted_probs <- sort(contrast_probs)
  contrast_values <- quantile(
    model_data[[sleep_predictor]],
    probs = sorted_probs,
    na.rm = TRUE
  )
  contrast_indices <- t(combn(seq_along(sorted_probs), 2))
  contrasts <- data.table(
    from_percentile = sorted_probs[contrast_indices[, 1]],
    to_percentile = sorted_probs[contrast_indices[, 2]],
    from_value = unname(contrast_values[contrast_indices[, 1]]),
    to_value = unname(contrast_values[contrast_indices[, 2]])
  )
  contrasts[, contrast := paste0(
    "p",
    format(from_percentile * 100, trim = TRUE, scientific = FALSE),
    "_to_p",
    format(to_percentile * 100, trim = TRUE, scientific = FALSE)
  )]
  setcolorder(
    contrasts,
    c(
      "contrast",
      "from_percentile",
      "to_percentile",
      "from_value",
      "to_value"
    )
  )
  contrasts[]
}

extract_main_effect_results <- function(model_bundle, contrast_probs) {
  sleep_predictor <- model_bundle$sleep_predictor
  model_data <- model_bundle$model_data
  contrasts <- make_sleep_contrasts(
    model_data = model_data,
    sleep_predictor = sleep_predictor,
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
  # Row two tests the addition of the sleep spline to the reduced model.
  standard_p_values <- standard_test[["Pr(>F)"]]
  hc3_p_values <- hc3_test[["Pr(>F)"]]
  standard_spline_p <- standard_p_values[[2]]
  hc3_spline_p <- hc3_p_values[[2]]

  results <- list()
  result_index <- 1L
  for (selected_inference_type in c("standard", "hc3")) {
    if (selected_inference_type == "standard") {
      spline_p <- standard_spline_p
    } else {
      spline_p <- hc3_spline_p
    }

    for (contrast_index in seq_len(nrow(contrasts))) {
      selected_contrast <- contrasts[contrast_index]
      statistics <- extract_comparison(
        model = model_bundle$full_model,
        model_data = model_data,
        sleep_predictor = sleep_predictor,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        inference_type = selected_inference_type
      )
      result <- copy(statistics)
      result[, `:=`(
        analysis_profile = model_bundle$analysis_profile,
        sleep_predictor = model_bundle$sleep_predictor,
        outcome = model_bundle$outcome,
        contrast = selected_contrast$contrast,
        inference_type = selected_inference_type,
        from_percentile = selected_contrast$from_percentile,
        to_percentile = selected_contrast$to_percentile,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        overall_spline_p = spline_p,
        n_complete = model_bundle$n_complete,
        n_excluded_missing = model_bundle$n_excluded_missing
      )]
      setcolorder(
        result,
        c(
          "analysis_profile",
          "sleep_predictor",
          "outcome",
          "contrast",
          "inference_type",
          "from_percentile",
          "to_percentile",
          "from_value",
          "to_value",
          names(statistics),
          "overall_spline_p",
          "n_complete",
          "n_excluded_missing"
        )
      )
      results[[result_index]] <- result
      result_index <- result_index + 1L
    }
  }

  rbindlist(results, use.names = TRUE)
}

extract_model_metadata <- function(model_bundle) {
  sleep_predictor <- model_bundle$sleep_predictor
  sleep_knots <- model_bundle$spline_knots[[sleep_predictor]]
  age_knots <- model_bundle$spline_knots[["age"]]
  bmi_knots <- model_bundle$spline_knots[["bmi"]]

  data.table(
    analysis_profile = model_bundle$analysis_profile,
    sleep_predictor = sleep_predictor,
    outcome = model_bundle$outcome,
    sleep_knot_1 = sleep_knots[[1]],
    sleep_knot_2 = sleep_knots[[2]],
    sleep_knot_3 = sleep_knots[[3]],
    age_knot_1 = age_knots[[1]],
    age_knot_2 = age_knots[[2]],
    age_knot_3 = age_knots[[3]],
    bmi_knot_1 = bmi_knots[[1]],
    bmi_knot_2 = bmi_knots[[2]],
    bmi_knot_3 = bmi_knots[[3]],
    n_complete = model_bundle$n_complete,
    n_excluded_missing = model_bundle$n_excluded_missing
  )
}

analysis_targets <- list(
  tar_target(
    outcome_result_spec,
    {
      ptau_plasma_spec <- list(
        outcome = "log_ptau217_mean_conc_plasma",
        outcome_family = "plasma"
      )
      ptau_csf_spec <- list(
        outcome = "log_ptau217_mean_conc_csf",
        outcome_family = "csf"
      )
      gfap_plasma_spec <- list(
        outcome = "gfap_mean_conc_plasma",
        outcome_family = "plasma"
      )
      gfap_csf_spec <- list(
        outcome = "gfap_mean_conc_csf",
        outcome_family = "csf"
      )
      nfl_plasma_spec <- list(
        outcome = "nfl_mean_conc_plasma",
        outcome_family = "plasma"
      )
      nfl_csf_spec <- list(
        outcome = "nfl_mean_conc_csf",
        outcome_family = "csf"
      )
      hippocampal_volume_spec <- list(
        outcome = "hip_total",
        outcome_family = "mri"
      )
      cortical_thickness_spec <- list(
        outcome = "corTh_total",
        outcome_family = "mri"
      )
      wmh_spec <- list(
        outcome = "wmh_log",
        outcome_family = "mri"
      )
      free_water_spec <- list(
        outcome = "fw_global",
        outcome_family = "mri"
      )
      bbb_water_exchange_spec <- list(
        outcome = "bbbkw_global",
        outcome_family = "mri"
      )

      rbindlist(
        list(
          ptau_plasma_spec,
          ptau_csf_spec,
          gfap_plasma_spec,
          gfap_csf_spec,
          nfl_plasma_spec,
          nfl_csf_spec,
          hippocampal_volume_spec,
          cortical_thickness_spec,
          wmh_spec,
          free_water_spec,
          bbb_water_exchange_spec
        ),
        use.names = TRUE
      )
    }
  ),
  tar_target(
    model_spec,
    {
      specifications <- list()
      specification_index <- 1L
      # Keep the existing order: all sleep predictors for each outcome row.
      for (outcome_index in seq_len(nrow(model_outcome_spec))) {
        for (selected_predictor in sleep_predictors) {
          specification <- copy(model_outcome_spec[outcome_index])
          specification[, sleep_predictor := selected_predictor]
          specifications[[specification_index]] <- specification
          specification_index <- specification_index + 1L
        }
      }
      spec <- rbindlist(specifications, use.names = TRUE)
      setcolorder(
        spec,
        c(
          "analysis_profile",
          "sleep_predictor",
          "outcome",
          "extra_covars",
          "qc_excluded_subject_ids"
        )
      )
      spec[]
    }
  ),
  tar_target(
    main_effect_model,
    {
      selected_profile <- model_spec$analysis_profile
      fit_main_effect(
        data = prepared_analysis_data[analysis_profile == selected_profile],
        analysis_profile = selected_profile,
        sleep_predictor = model_spec$sleep_predictor,
        outcome = model_spec$outcome,
        extra_covars = model_spec$extra_covars[[1]],
        base_covariates = base_covariates,
        spline_covariates = spline_covariates,
        knot_probs = rcs_knot_probs
      )
    },
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    main_effect_result,
    extract_main_effect_results(
      model_bundle = main_effect_model,
      contrast_probs = contrast_probs
    ),
    pattern = map(main_effect_model),
    iteration = "list"
  ),
  tar_target(
    main_effect_model_metadata,
    extract_model_metadata(main_effect_model),
    pattern = map(main_effect_model),
    iteration = "list"
  ),
  tar_target(
    main_effect_results,
    merge(
      rbindlist(main_effect_result, use.names = TRUE),
      outcome_result_spec,
      by = "outcome",
      all.x = TRUE,
      sort = FALSE
    )
  ),
  tar_target(
    main_effect_model_metadata_table,
    merge(
      rbindlist(main_effect_model_metadata, use.names = TRUE),
      outcome_result_spec,
      by = "outcome",
      all.x = TRUE,
      sort = FALSE
    )
  ),
  tar_target(
    main_effect_fdr_results,
    {
      adjusted <- copy(main_effect_results[inference_type == "hc3"])
      adjusted[,
        q_value_fdr := p.adjust(p_value, method = fdr_method),
        by = .(analysis_profile, sleep_predictor, outcome_family)
      ]
      adjusted[, significant_fdr := q_value_fdr < fdr_threshold]
      adjusted[]
    }
  )
)
