# Explicit biological pairs; the ratio columns are supplied by the input dataset.
make_biomarker_pairs <- function() {
  data.table(
    biomarker = c("pTau-217", "GFAP", "NfL", "Aβ42/40"),
    plasma = c(
      "log_ptau217_mean_conc_plasma",
      "gfap_mean_conc_plasma",
      "nfl_mean_conc_plasma",
      "ab4240ratio_plasma"
    ),
    csf = c(
      "log_ptau217_mean_conc_csf",
      "gfap_mean_conc_csf",
      "nfl_mean_conc_csf",
      "ab4240ratio_csf"
    )
  )
}

make_analysis_specs <- function(
  outcomes,
  plan,
  predictors,
  pairs,
  base_covariates
) {
  planned <- merge(
    plan,
    outcomes,
    by = "analysis_profile",
    allow.cartesian = TRUE
  )
  primary <- outcomes[analysis_profile %in% c("biomarker", "mri")]
  paired_outcomes <- c(pairs$plasma, pairs$csf)
  planned <- planned[cohort != "paired" | outcome %in% paired_outcomes]
  specs <- list()
  for (i in seq_len(nrow(planned))) {
    row <- copy(planned[i])
    paired <- pairs[plasma == row$outcome | csf == row$outcome]
    sample_outcomes <- if (row$cohort == "paired") {
      c(paired$plasma, paired$csf)
    } else {
      row$outcome
    }
    profile <- row$analysis_profile
    profile_rows <- outcomes[
      analysis_profile == profile & outcome %in% sample_outcomes
    ]
    reference_rows <- primary[outcome %in% sample_outcomes]
    sample_covariates <- unique(c(
      base_covariates,
      unlist(profile_rows$extra_covariates),
      unlist(reference_rows$extra_covariates)
    ))
    eligible <- setdiff(predictors, unlist(profile_rows$extra_covariates))
    ref <- primary[outcome == row$outcome]
    row[, `:=`(
      reference_profile = ref$analysis_profile,
      reference_covariates = ref$extra_covariates,
      sample_variables = list(unique(c(sample_outcomes, sample_covariates)))
    )]
    row <- row[rep(1L, length(eligible))]
    row[, predictor := eligible]
    specs[[i]] <- row
  }
  rbindlist(specs)
}

select_model_sample <- function(data, spec) {
  variables <- unique(c(spec$sample_variables[[1]], spec$predictor))
  data[complete.cases(data[, ..variables])]
}

fit_planned_model <- function(
  data,
  spec,
  n_source,
  base_covariates,
  spline_covariates,
  knot_probs
) {
  sample <- select_model_sample(data, spec)
  fit <- function(profile, extra) {
    fit_main_effect(
      data = sample,
      analysis_profile = profile,
      cohort = spec$cohort,
      n_source = n_source,
      predictor = spec$predictor,
      outcome = spec$outcome,
      extra_covariates = extra,
      base_covariates = base_covariates,
      spline_covariates = spline_covariates,
      knot_probs = knot_probs
    )
  }
  model <- fit(spec$analysis_profile, spec$extra_covariates[[1]])
  # Cohort exclusions describe the supplied cohort; model missingness describes
  # selection within it, including the partner outcome for paired models.
  model$n_excluded_cohort <- n_source - nrow(data)
  model$n_excluded_missing <- nrow(data) - nrow(sample)
  model$reference <- NULL
  if (spec$analysis_profile != spec$reference_profile) {
    model$reference <- fit(
      spec$reference_profile,
      spec$reference_covariates[[1]]
    )
  }
  model
}

extract_matched_comparison <- function(model, contrast_probs) {
  if (is.null(model$reference)) {
    return(data.table())
  }
  reference <- extract_main_effect_results(model$reference, contrast_probs)
  sensitivity <- extract_main_effect_results(model, contrast_probs)
  keys <- c("cohort", "predictor", "outcome", "contrast", "inference_type")
  values <- c("estimate", "conf_low", "conf_high", "p_value")
  reference <- reference[,
    c(keys, "analysis_profile", "n_complete", values),
    with = FALSE
  ]
  setnames(
    reference,
    c("analysis_profile", values),
    c("reference_profile", paste0("reference_", values))
  )
  sensitivity <- sensitivity[,
    c(keys, "analysis_profile", values),
    with = FALSE
  ]
  setnames(
    sensitivity,
    c("analysis_profile", values),
    c("sensitivity_profile", paste0("sensitivity_", values))
  )
  result <- merge(reference, sensitivity, by = keys)
  result[, `:=`(
    reference_outcome_sd = sd(model$reference$model_data[[model$outcome]]),
    estimate_change = sensitivity_estimate - reference_estimate
  )]
  result[, estimate_change_sd := estimate_change / reference_outcome_sd]
  result[]
}
