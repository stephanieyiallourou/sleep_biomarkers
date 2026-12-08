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

prepare_result_export <- function(
  data,
  outcome_settings,
  predictor_display_spec
) {
  displayed <- merge(
    copy(data),
    predictor_display_spec,
    by = "predictor",
    all.x = TRUE,
    sort = FALSE
  )
  merge(
    displayed,
    outcome_settings[, .(outcome, outcome_label)],
    by = "outcome",
    all.x = TRUE,
    sort = FALSE
  )
}

# marginaleffects retains its default grid and representative covariate values.
# Identical model samples align the primary and sensitivity predictor grids.
predict_model_curves <- function(model, conf_level, x_probs) {
  predictions <- list()
  models <- list(analysis = model)
  if (!is.null(model$reference)) {
    models$reference <- model$reference
  }
  limits <- quantile(model$model_data[[model$predictor]], x_probs)
  for (role in names(models)) {
    fit <- models[[role]]$full_model
    for (inference in c("standard", "hc3")) {
      covariance <- if (inference == "hc3") {
        sandwich::vcovHC(fit, type = "HC3")
      } else {
        NULL
      }
      curve <- as.data.table(marginaleffects::plot_predictions(
        fit,
        condition = model$predictor,
        conf_level = conf_level,
        vcov = covariance,
        draw = FALSE
      ))
      curve[, x := get(model$predictor)]
      curve <- curve[
        x >= limits[[1]] & x <= limits[[2]],
        .(x, estimate, conf_low = conf.low, conf_high = conf.high)
      ]
      curve[, `:=`(
        analysis_profile = model$analysis_profile,
        cohort = model$cohort,
        predictor = model$predictor,
        outcome = model$outcome,
        inference_type = inference,
        curve_role = role
      )]
      predictions[[paste(role, inference)]] <- curve
    }
  }
  rbindlist(predictions)
}

extract_plot_observations <- function(model) {
  # Use the exact fitted sample and modelled outcome scale. Matched references
  # have the same rows, so overlay plots need just one set of observations.
  data.table(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    x = model$model_data[[model$predictor]],
    y = model$model_data[[model$outcome]]
  )
}

summarise_demographics <- function(data, cohort, variables) {
  rbindlist(lapply(seq_len(nrow(variables)), function(i) {
    spec <- variables[i]
    values <- data[[spec$variable]]
    available <- sum(!is.na(values))
    missing <- sum(is.na(values))
    common <- data.table(
      cohort = cohort,
      cohort_n = nrow(data),
      section = spec$section,
      variable = spec$variable,
      label = spec$label,
      available = available,
      missing = missing
    )
    if (spec$type == "continuous") {
      x <- values[!is.na(values)]
      quartiles <- if (length(x)) {
        quantile(x, c(.25, .5, .75))
      } else {
        rep(NA_real_, 3)
      }
      return(cbind(
        common,
        data.table(
          level = NA_character_,
          n = NA_integer_,
          percent = NA_real_,
          mean = if (length(x)) mean(x) else NA_real_,
          sd = sd(x),
          q1 = quartiles[[1]],
          median = quartiles[[2]],
          q3 = quartiles[[3]]
        )
      ))
    }
    levels <- if (is.factor(values)) {
      levels(values)
    } else {
      sort(unique(as.character(values[!is.na(values)])))
    }
    if (!length(levels)) {
      levels <- "No observed values"
    }
    counts <- vapply(
      levels,
      function(level) sum(as.character(values) == level, na.rm = TRUE),
      integer(1)
    )
    cbind(
      common[rep(1L, length(levels))],
      data.table(
        level = levels,
        n = counts,
        percent = if (available) 100 * counts / available else NA_real_,
        mean = NA_real_,
        sd = NA_real_,
        q1 = NA_real_,
        median = NA_real_,
        q3 = NA_real_
      )
    )
  }))
}

make_demographic_tables <- function(data, common_data, pairs, variables) {
  cohorts <- list(
    "Overall analysis population" = data,
    "Common complete-case cohort" = common_data
  )
  for (i in seq_len(nrow(pairs))) {
    columns <- c(pairs$plasma[[i]], pairs$csf[[i]])
    cohorts[[paste(
      "Paired",
      pairs$biomarker[[i]]
    )]] <- data[complete.cases(data[, ..columns])]
  }
  rbindlist(lapply(names(cohorts), function(name) {
    summarise_demographics(cohorts[[name]], name, variables)
  }))
}

write_profile_results <- function(
  analysis_profile,
  results,
  fdr_results,
  outcome_settings,
  predictor_display_spec,
  output_root
) {
  selected_profile <- analysis_profile
  directory <- file.path(output_root, selected_profile, "results")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  paths <- file.path(
    directory,
    c(
      "main_effects_standard.csv",
      "main_effects_hc3.csv",
      "main_effects_hc3_fdr.csv"
    )
  )
  standard <- results[
    analysis_profile == selected_profile & inference_type == "standard"
  ]
  hc3 <- results[analysis_profile == selected_profile & inference_type == "hc3"]
  fdr <- fdr_results[analysis_profile == selected_profile]
  tables <- list(standard, hc3, fdr)
  for (i in seq_along(paths)) {
    fwrite(
      prepare_result_export(
        tables[[i]],
        outcome_settings,
        predictor_display_spec
      ),
      paths[[i]]
    )
  }
  paths
}

write_comparison_export <- function(
  results,
  settings,
  predictor_labels,
  output_root
) {
  path <- file.path(output_root, "sensitivity_comparison.csv")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(prepare_result_export(results, settings, predictor_labels), path)
  path
}

# Binary moderators: their levels. Continuous: values at percentiles of the
# model sample, labelled by percentile.
moderator_levels <- function(model, moderator_probs) {
  values <- model$model_data[[model$moderator]]
  if (model$moderator_type == "binary") {
    levels <- levels(droplevels(values))
    return(data.table(
      subgroup = levels,
      moderator_value = levels,
      n_subgroup = as.integer(table(droplevels(values))[levels])
    ))
  }
  data.table(
    subgroup = paste0("p", moderator_probs * 100),
    moderator_value = unname(quantile(values, moderator_probs)),
    n_subgroup = NA_integer_
  )
}

moderation_comparison <- function(model, contrast, covariance, level = NULL) {
  newdata <- copy(model$model_data)
  if (!is.null(level)) {
    value <- level$moderator_value
    if (model$moderator_type == "binary") {
      value <- factor(value, levels = levels(newdata[[model$moderator]]))
    }
    newdata[, (model$moderator) := value]
  }
  extract_comparison(
    model = model$full_model,
    model_data = newdata,
    predictor = model$predictor,
    from_value = contrast$from_value,
    to_value = contrast$to_value,
    covariance = covariance
  )
}

# Overall rows average over each participant's observed moderator value.
# Subgroup/percentile rows set every participant to that moderator value and
# average over the remaining covariates. For a binary moderator this is the
# counterfactual subgroup effect under the full sample's covariate mix.
extract_moderation_results <- function(model, contrast_probs, moderator_probs) {
  contrasts <- make_predictor_contrasts(
    model$model_data,
    model$predictor,
    contrast_probs
  )
  levels <- moderator_levels(model, moderator_probs)
  hc3 <- sandwich::vcovHC(model$full_model, type = "HC3")
  interaction_p <- c(
    standard = anova(model$reduced_model, model$full_model)[["Pr(>F)"]][[2]],
    hc3 = lmtest::waldtest(
      model$reduced_model,
      model$full_model,
      vcov = hc3
    )[["Pr(>F)"]][[2]]
  )
  rows <- list()
  for (inference in c("standard", "hc3")) {
    covariance <- if (inference == "hc3") hc3 else NULL
    for (i in seq_len(nrow(contrasts))) {
      contrast <- contrasts[i]
      overall <- moderation_comparison(model, contrast, covariance)
      overall[, `:=`(
        subgroup = "overall",
        moderator_value = NA_character_,
        n_subgroup = model$n_complete
      )]
      grouped <- rbindlist(lapply(seq_len(nrow(levels)), function(j) {
        result <- moderation_comparison(model, contrast, covariance, levels[j])
        result[, `:=`(
          subgroup = levels$subgroup[[j]],
          moderator_value = as.character(levels$moderator_value[[j]]),
          n_subgroup = levels$n_subgroup[[j]]
        )]
      }))
      result <- rbind(overall, grouped)
      result[, `:=`(
        analysis_profile = model$analysis_profile,
        cohort = model$cohort,
        predictor = model$predictor,
        outcome = model$outcome,
        moderator = model$moderator,
        contrast = contrast$contrast,
        inference_type = inference,
        from_percentile = contrast$from_percentile,
        to_percentile = contrast$to_percentile,
        from_value = contrast$from_value,
        to_value = contrast$to_value,
        interaction_p = interaction_p[[inference]],
        n_source = model$n_source,
        n_excluded_cohort = model$n_excluded_cohort,
        n_excluded_missing = model$n_excluded_missing,
        n_complete = model$n_complete
      )]
      rows[[length(rows) + 1L]] <- result
    }
  }
  results <- rbindlist(rows)
  setcolorder(
    results,
    c(
      "analysis_profile",
      "cohort",
      "moderator",
      "predictor",
      "outcome",
      "subgroup",
      "moderator_value",
      "contrast",
      "inference_type"
    )
  )
  results[]
}

# One conditional curve per subgroup or moderator percentile, clipped to the
# model's own predictor window, for both inference types.
predict_moderation_curves <- function(
  model,
  conf_level,
  x_probs,
  moderator_probs
) {
  limits <- quantile(model$model_data[[model$predictor]], x_probs)
  levels <- moderator_levels(model, moderator_probs)
  values <- levels$moderator_value
  condition <- list(
    seq(limits[[1]], limits[[2]], length.out = 50),
    values
  )
  names(condition) <- c(model$predictor, model$moderator)
  curves <- rbindlist(lapply(c("standard", "hc3"), function(inference) {
    covariance <- if (inference == "hc3") {
      sandwich::vcovHC(model$full_model, type = "HC3")
    } else {
      NULL
    }
    curve <- as.data.table(marginaleffects::plot_predictions(
      model$full_model,
      condition = condition,
      conf_level = conf_level,
      vcov = covariance,
      draw = FALSE
    ))
    curve[, `:=`(
      x = get(model$predictor),
      curve_group = levels$subgroup[match(
        as.character(get(model$moderator)),
        as.character(values)
      )],
      inference_type = inference
    )]
    curve[, .(
      x,
      estimate,
      conf_low = conf.low,
      conf_high = conf.high,
      curve_group,
      inference_type
    )]
  }))
  curves[, `:=`(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    moderator = model$moderator,
    curve_role = "analysis"
  )]
  curves[]
}

# Exact fitted sample; the moderator value colours each point.
extract_moderation_observations <- function(model) {
  moderator <- model$model_data[[model$moderator]]
  data.table(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    moderator = model$moderator,
    x = model$model_data[[model$predictor]],
    y = model$model_data[[model$outcome]],
    group = if (is.factor(moderator)) {
      as.character(moderator)
    } else {
      NA_character_
    },
    moderator_value = if (is.factor(moderator)) NA_real_ else moderator
  )
}

write_moderation_results <- function(
  results,
  settings,
  predictor_labels,
  output_root
) {
  path <- file.path(output_root, "results", "moderation_effects.csv")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(prepare_result_export(results, settings, predictor_labels), path)
  path
}

# Per-cohort result tables are combined cohort by cohort. Restore the order of
# the spec table so every combined table lists models as the spec does, and
# selectors built from row order keep their order. `result_keys` names the
# result columns matching `keys` in the spec when the two differ.
in_spec_order <- function(
  results,
  spec,
  keys = c("analysis_profile", "cohort", "predictor", "outcome"),
  result_keys = keys
) {
  spec_id <- do.call(paste, c(spec[, ..keys], sep = "\r"))
  result_id <- do.call(paste, c(results[, ..result_keys], sep = "\r"))
  results[order(match(result_id, spec_id))]
}
