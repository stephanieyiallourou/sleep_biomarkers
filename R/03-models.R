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
  # The CV sensitivity covers the plasma measurements only.
  planned <- planned[cohort != "plasma_cv" | grepl("_plasma$", outcome)]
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

# The moderation analyses model GFAP and NfL on the log scale; the main
# analyses keep them raw. Names are raw = log.
make_moderation_outcome_map <- function() {
  c(
    gfap_mean_conc_plasma = "log_gfap_mean_conc_plasma",
    gfap_mean_conc_csf = "log_gfap_mean_conc_csf",
    nfl_mean_conc_plasma = "log_nfl_mean_conc_plasma",
    nfl_mean_conc_csf = "log_nfl_mean_conc_csf"
  )
}

# Replace the names in `x` found in `outcome_map`; others are unchanged.
map_outcome_names <- function(x, outcome_map) {
  mapped <- unname(outcome_map[x])
  fifelse(is.na(mapped), x, mapped)
}

make_moderation_pairs <- function(pairs, outcome_map) {
  mapped <- copy(pairs)
  mapped[, `:=`(
    plasma = map_outcome_names(plasma, outcome_map),
    csf = map_outcome_names(csf, outcome_map)
  )]
  mapped[]
}

# Every existing profile × cohort × predictor row, once per moderator, with
# outcomes renamed through `outcome_map` (also inside the sample variables).
make_moderation_specs <- function(
  model_spec,
  moderator_spec,
  outcome_map = character()
) {
  specs <- model_spec[, !c("reference_profile", "reference_covariates")]
  specs[, outcome := map_outcome_names(outcome, outcome_map)]
  specs[,
    sample_variables := lapply(sample_variables, map_outcome_names, outcome_map)
  ]
  crossed <- specs[
    rep(seq_len(.N), each = nrow(moderator_spec))
  ]
  crossed[, moderator := rep(moderator_spec$moderator, times = nrow(specs))]
  crossed[]
}

fit_moderation <- function(
  data,
  spec,
  n_source,
  moderator_type,
  base_covariates,
  spline_covariates,
  knot_probs
) {
  moderator <- spec$moderator
  sample <- select_model_sample(data, spec)
  inputs <- prepare_model_inputs(
    data = sample,
    predictor = spec$predictor,
    outcome = spec$outcome,
    covariates = unique(c(
      base_covariates,
      spec$extra_covariates[[1]],
      moderator
    )),
    spline_covariates = spline_covariates,
    knot_probs = knot_probs
  )
  adjustment_terms <- inputs$adjustment_terms[
    names(inputs$adjustment_terms) != moderator
  ]
  full_formula <- make_model_formula(
    spec$outcome,
    c(paste(inputs$predictor_term, "*", moderator), adjustment_terms)
  )
  reduced_formula <- make_model_formula(
    spec$outcome,
    c(inputs$predictor_term, moderator, adjustment_terms)
  )
  # Attach the fitted sample: conditional prediction grids are built from it,
  # and the formula's spline terms need it once the fit leaves this function.
  full_model <- marginaleffects::set_modeldata(
    lm(full_formula, data = inputs$model_data),
    inputs$model_data
  )
  list(
    full_model = full_model,
    reduced_model = lm(reduced_formula, data = inputs$model_data),
    model_data = inputs$model_data,
    analysis_profile = spec$analysis_profile,
    cohort = spec$cohort,
    predictor = spec$predictor,
    outcome = spec$outcome,
    moderator = moderator,
    moderator_type = moderator_type,
    # As in the main paper: everyone supplied = excluded before the cohort
    # dataset (here including missing blood pressure) + excluded within it for
    # missing model variables + fitted.
    n_source = n_source,
    n_excluded_cohort = n_source - nrow(data),
    n_excluded_missing = nrow(data) - nrow(sample),
    n_complete = inputs$n_complete
  )
}
