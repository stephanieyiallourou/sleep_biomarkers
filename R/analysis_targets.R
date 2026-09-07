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
  model_covariates <- unique(c(base_covariates, extra_covars))
  vars_needed <- unique(c(outcome, sleep_predictor, model_covariates))

  model_data <- data[complete.cases(data[, ..vars_needed])]
  n_complete <- nrow(model_data)
  n_excluded_missing <- nrow(data) - n_complete

  spline_variables <- c(sleep_predictor, spline_covariates)
  spline_knots <- setNames(
    lapply(
      spline_variables,
      function(variable) {
        quantile(
          model_data[[variable]],
          probs = knot_probs,
          na.rm = TRUE
        )
      }
    ),
    spline_variables
  )

  sleep_term <- make_rcs_term(
    variable = sleep_predictor,
    knots = spline_knots[[sleep_predictor]]
  )
  adjustment_terms <- vapply(
    base_covariates,
    function(variable) {
      if (variable %in% spline_covariates) {
        make_rcs_term(variable = variable, knots = spline_knots[[variable]])
      } else {
        variable
      }
    },
    character(1)
  )
  adjustment_terms <- c(adjustment_terms, extra_covars)

  full_formula <- make_model_formula(
    outcome = outcome,
    terms = c(sleep_term, adjustment_terms)
  )
  reduced_formula <- make_model_formula(
    outcome = outcome,
    terms = adjustment_terms
  )

  list(
    full_model = lm(full_formula, data = model_data),
    reduced_model = lm(reduced_formula, data = model_data),
    model_data = model_data,
    analysis_profile = analysis_profile,
    sleep_predictor = sleep_predictor,
    outcome = outcome,
    spline_knots = spline_knots,
    n_complete = n_complete,
    n_excluded_missing = n_excluded_missing
  )
}

extract_comparison <- function(
  model,
  model_data,
  sleep_predictor,
  from_value,
  to_value,
  inference_type
) {
  variables <- setNames(
    list(c(from_value, to_value)),
    sleep_predictor
  )

  if (inference_type == "standard") {
    comparison <- avg_comparisons(
      model,
      variables = variables,
      newdata = model_data
    )
  } else {
    comparison <- avg_comparisons(
      model,
      variables = variables,
      newdata = model_data,
      vcov = function(model) vcovHC(model, type = "HC3")
    )
  }

  comparison <- as.data.table(comparison)[1]
  setnames(
    comparison,
    c("std.error", "p.value", "conf.low", "conf.high"),
    c("std_error", "p_value", "conf_low", "conf_high")
  )
  comparison[,
    .(
      estimate,
      std_error,
      statistic,
      p_value,
      conf_low,
      conf_high
    )
  ]
}

extract_main_effect_results <- function(model_bundle, contrast_probs) {
  sleep_predictor <- model_bundle$sleep_predictor
  model_data <- model_bundle$model_data
  contrast_values <- quantile(
    model_data[[sleep_predictor]],
    probs = contrast_probs,
    na.rm = TRUE
  )
  contrasts <- data.table(
    contrast = c("p25_to_p50", "p50_to_p75", "p25_to_p75"),
    from_percentile = c(0.25, 0.50, 0.25),
    to_percentile = c(0.50, 0.75, 0.75),
    from_value = c(
      contrast_values[[1]],
      contrast_values[[2]],
      contrast_values[[1]]
    ),
    to_value = c(
      contrast_values[[2]],
      contrast_values[[3]],
      contrast_values[[3]]
    )
  )

  standard_spline_p <- anova(
    model_bundle$reduced_model,
    model_bundle$full_model
  )$`Pr(>F)`[[2]]
  hc3_spline_p <- waldtest(
    model_bundle$reduced_model,
    model_bundle$full_model,
    vcov = vcovHC(model_bundle$full_model, type = "HC3")
  )$`Pr(>F)`[[2]]

  rows <- lapply(
    c("standard", "hc3"),
    function(selected_inference_type) {
      rbindlist(
        lapply(
          seq_len(nrow(contrasts)),
          function(index) {
            statistics <- extract_comparison(
              model = model_bundle$full_model,
              model_data = model_data,
              sleep_predictor = sleep_predictor,
              from_value = contrasts$from_value[[index]],
              to_value = contrasts$to_value[[index]],
              inference_type = selected_inference_type
            )
            result <- copy(statistics)
            result[, `:=`(
              analysis_profile = model_bundle$analysis_profile,
              sleep_predictor = model_bundle$sleep_predictor,
              outcome = model_bundle$outcome,
              contrast = contrasts$contrast[[index]],
              inference_type = selected_inference_type,
              from_percentile = contrasts$from_percentile[[index]],
              to_percentile = contrasts$to_percentile[[index]],
              from_value = contrasts$from_value[[index]],
              to_value = contrasts$to_value[[index]],
              overall_spline_p = if (selected_inference_type == "standard") {
                standard_spline_p
              } else {
                hc3_spline_p
              },
              n_complete = model_bundle$n_complete,
              n_excluded_missing = model_bundle$n_excluded_missing
            )]
            setcolorder(
              result,
              c(
                "analysis_profile", "sleep_predictor", "outcome",
                "contrast", "inference_type",
                "from_percentile", "to_percentile", "from_value", "to_value",
                names(statistics),
                "overall_spline_p", "n_complete", "n_excluded_missing"
              )
            )
            result[]
          }
        ),
        use.names = TRUE
      )
    }
  )

  rbindlist(rows, use.names = TRUE)
}

extract_main_effect_metadata <- function(model_bundle) {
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
      index <- rep(
        seq_len(nrow(model_outcome_spec)),
        each = length(sleep_predictors)
      )
      spec <- copy(model_outcome_spec[index])
      spec[,
        sleep_predictor := rep(
          sleep_predictors,
          times = nrow(model_outcome_spec)
        )
      ]
      setcolorder(
        spec,
        c(
          "analysis_profile",
          "sleep_predictor",
          setdiff(
            names(spec),
            c("analysis_profile", "sleep_predictor")
          )
        )
      )
      spec[]
    }
  ),
  tar_target(
    model_spec_branch,
    split(model_spec, seq_len(nrow(model_spec))),
    iteration = "list"
  ),
  tar_target(
    main_effect_model,
    {
      selected_profile <- model_spec_branch$analysis_profile
      fit_main_effect(
        data = prepared_analysis_data[analysis_profile == selected_profile],
        analysis_profile = selected_profile,
        sleep_predictor = model_spec_branch$sleep_predictor,
        outcome = model_spec_branch$outcome,
        extra_covars = model_spec_branch$extra_covars[[1]],
        base_covariates = base_covariates,
        spline_covariates = spline_covariates,
        knot_probs = rcs_knot_probs
      )
    },
    pattern = map(model_spec_branch),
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
    extract_main_effect_metadata(main_effect_model),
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
