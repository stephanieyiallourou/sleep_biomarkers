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
  predictor,
  outcome,
  covariates,
  spline_covariates,
  knot_probs
) {
  vars_needed <- unique(c(outcome, predictor, covariates))

  # The .. prefix selects columns named in vars_needed, not a column called vars_needed.
  required_data <- data[, ..vars_needed]

  # TODO: Do we want to impute?
  complete_rows <- complete.cases(required_data)

  model_data <- data[complete_rows, ..vars_needed]
  n_complete <- nrow(model_data)
  n_excluded_missing <- nrow(data) - n_complete

  spline_variables <- unique(c(
    predictor,
    intersect(covariates, spline_covariates)
  ))
  spline_knots <- list()
  for (variable in spline_variables) {
    spline_knots[[variable]] <- quantile(
      model_data[[variable]],
      probs = knot_probs,
      na.rm = TRUE
    )
  }

  predictor_term <- make_rcs_term(
    variable = predictor,
    knots = spline_knots[[predictor]]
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
    predictor_term = predictor_term,
    adjustment_terms = adjustment_terms,
    n_complete = n_complete,
    n_excluded_missing = n_excluded_missing
  )
}

fit_main_effect <- function(
  data,
  analysis_profile,
  cohort,
  n_source,
  predictor,
  outcome,
  extra_covariates,
  base_covariates,
  spline_covariates,
  knot_probs
) {
  inputs <- prepare_model_inputs(
    data = data,
    predictor = predictor,
    outcome = outcome,
    covariates = unique(c(base_covariates, extra_covariates)),
    spline_covariates = spline_covariates,
    knot_probs = knot_probs
  )
  model_data <- inputs$model_data
  full_formula <- as.formula(
    paste(
      outcome,
      "~",
      paste(c(inputs$predictor_term, inputs$adjustment_terms), collapse = " + ")
    )
  )
  reduced_formula <- as.formula(
    paste(outcome, "~", paste(inputs$adjustment_terms, collapse = " + "))
  )

  list(
    full_model = lm(full_formula, data = model_data),
    reduced_model = lm(reduced_formula, data = model_data),
    model_data = model_data,
    analysis_profile = analysis_profile,
    cohort = cohort,
    n_excluded_cohort = n_source - nrow(data),
    predictor = predictor,
    outcome = outcome,
    spline_knots = inputs$spline_knots,
    n_complete = inputs$n_complete,
    n_excluded_missing = inputs$n_excluded_missing
  )
}

extract_comparison <- function(
  model,
  model_data,
  predictor,
  from_value,
  to_value,
  covariance = NULL,
  by = NULL
) {
  variables <- list()
  variables[[predictor]] <- c(from_value, to_value)

  comparison <- avg_comparisons(
    model = model,
    variables = variables,
    newdata = model_data,
    by = if (is.null(by)) TRUE else by,
    vcov = covariance
  )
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

make_predictor_contrasts <- function(model_data, predictor, contrast_probs) {
  sorted_probs <- sort(contrast_probs)
  contrast_values <- quantile(
    model_data[[predictor]],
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
  contrasts[,
    contrast := paste0(
      "p",
      format(from_percentile * 100, trim = TRUE, scientific = FALSE),
      "_to_p",
      format(to_percentile * 100, trim = TRUE, scientific = FALSE)
    )
  ]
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
  predictor <- model_bundle$predictor
  model_data <- model_bundle$model_data
  contrasts <- make_predictor_contrasts(
    model_data = model_data,
    predictor = predictor,
    contrast_probs = contrast_probs
  )

  hc3_covariance <- vcovHC(model_bundle$full_model, type = "HC3")
  standard_test <- anova(
    model_bundle$reduced_model,
    model_bundle$full_model
  )
  hc3_test <- waldtest(
    model_bundle$reduced_model,
    model_bundle$full_model,
    vcov = hc3_covariance
  )
  # Row two tests the addition of the sleep spline to the reduced model.
  standard_spline_p <- standard_test[["Pr(>F)"]][[2]]
  hc3_spline_p <- hc3_test[["Pr(>F)"]][[2]]

  results <- list()
  result_index <- 1L
  for (selected_inference_type in c("standard", "hc3")) {
    if (selected_inference_type == "standard") {
      covariance <- NULL
      spline_p <- standard_spline_p
    } else {
      covariance <- hc3_covariance
      spline_p <- hc3_spline_p
    }

    for (contrast_index in seq_len(nrow(contrasts))) {
      selected_contrast <- contrasts[contrast_index]
      statistics <- extract_comparison(
        model = model_bundle$full_model,
        model_data = model_data,
        predictor = predictor,
        from_value = selected_contrast$from_value,
        to_value = selected_contrast$to_value,
        covariance = covariance
      )
      result <- copy(statistics)
      result[, `:=`(
        analysis_profile = model_bundle$analysis_profile,
        cohort = model_bundle$cohort,
        n_excluded_cohort = model_bundle$n_excluded_cohort,
        predictor = model_bundle$predictor,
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
          "predictor",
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

analysis_targets <- list(
  tar_target(
    model_spec,
    {
      planned_outcomes <- merge(
        analysis_plan,
        model_outcome_spec,
        by = "analysis_profile",
        allow.cartesian = TRUE,
        sort = FALSE
      )
      specifications <- list()
      for (outcome_index in seq_len(nrow(planned_outcomes))) {
        outcome_spec <- planned_outcomes[outcome_index]
        # Keep predictor order, excluding variables already used for adjustment.
        eligible_predictors <- setdiff(
          predictors,
          outcome_spec$extra_covariates[[1]]
        )
        specification <- outcome_spec[
          rep(1L, length(eligible_predictors))
        ]
        specification[, predictor := eligible_predictors]
        specifications[[outcome_index]] <- specification
      }
      spec <- rbindlist(specifications, use.names = TRUE)
      setcolorder(
        spec,
        c(
          "analysis_profile",
          "cohort",
          "predictor",
          "outcome",
          "extra_covariates"
        )
      )
      spec[]
    }
  ),
  tar_target(
    profile_cohort_spec,
    unique(model_spec[, .(analysis_profile, cohort)])
  ),
  tar_target(
    main_effect_model,
    fit_main_effect(
      data = switch(
        model_spec$cohort,
        model_specific = shared_analysis_data,
        standard_complete = standard_complete_case_data
      ),
      analysis_profile = model_spec$analysis_profile,
      cohort = model_spec$cohort,
      n_source = nrow(shared_analysis_data),
      predictor = model_spec$predictor,
      outcome = model_spec$outcome,
      extra_covariates = model_spec$extra_covariates[[1]],
      base_covariates = base_covariates,
      spline_covariates = spline_covariates,
      knot_probs = rcs_knot_probs
    ),
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    main_effect_result,
    extract_main_effect_results(
      model_bundle = main_effect_model,
      contrast_probs = contrast_probs
    ),
    pattern = map(main_effect_model)
  ),
  tar_target(
    main_effect_results,
    merge(
      main_effect_result,
      outcome_settings[, .(outcome, outcome_family)],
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
        by = .(analysis_profile, cohort, predictor, outcome_family)
      ]
      adjusted[, significant_fdr := q_value_fdr < fdr_threshold]
      adjusted[]
    }
  ),
  tar_target(
    primary_cohort_count_comparison,
    {
      counts <- unique(main_effect_results[
        analysis_profile %in% c("biomarker", "mri"),
        .(analysis_profile, predictor, outcome, cohort, n_complete)
      ])
      comparison <- dcast(
        counts,
        analysis_profile + predictor + outcome ~ cohort,
        value.var = "n_complete"
      )
      comparison[, additional_exclusions := model_specific - standard_complete]
      comparison[]
    }
  )
)
