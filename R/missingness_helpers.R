summarise_missingness_preparation <- function(
  main_data,
  batch_data,
  variable_exclusion_spec,
  prepared_data
) {
  main_ids <- as.numeric(main_data$subject_id)
  batches <- prepare_biomarker_batches(batch_data)
  batch_counts <- batches[, .(n_records = .N), by = subject_id]
  participant_ids <- unique(main_ids)
  matched <- participant_ids %in% batches$subject_id

  retention <- data.table(
    section = "batch_join",
    cohort = c(rep("main_before_batch_join", 5), rep("prepared_analysis", 2)),
    variable = NA_character_,
    metric = c(
      "rows",
      "distinct_participants",
      "participants_with_plasma_batch_match",
      "participants_without_plasma_batch_match",
      "participants_with_multiple_plasma_batch_matches",
      "rows",
      "distinct_participants"
    ),
    count = c(
      nrow(main_data),
      length(participant_ids),
      sum(matched),
      sum(!matched),
      sum(participant_ids %in% batch_counts[n_records > 1L, subject_id]),
      nrow(prepared_data),
      uniqueN(prepared_data$subject_id)
    )
  )

  exclusions <- lapply(seq_len(nrow(variable_exclusion_spec)), function(index) {
    variable <- variable_exclusion_spec$variable[[index]]
    excluded_ids <- variable_exclusion_spec$excluded_subject_ids[[index]]
    missing_before <- is.na(main_data[[variable]])
    newly_missing <- sum(main_ids %in% excluded_ids & !missing_before)

    data.table(
      section = "configured_exclusions",
      cohort = "main_before_batch_join",
      variable = variable,
      metric = c(
        "missing_measurements_before_exclusions",
        "observed_measurements_newly_set_missing",
        "missing_measurements_after_exclusions"
      ),
      count = c(
        sum(missing_before),
        newly_missing,
        sum(missing_before) + newly_missing
      )
    )
  })

  rbindlist(c(list(retention), exclusions), use.names = TRUE)
}

summarise_variable_missingness <- function(
  data,
  predictors,
  model_outcome_spec,
  base_covariates
) {
  variables_by_role <- list(
    predictor = predictors,
    outcome = unique(model_outcome_spec$outcome),
    base_covariate = base_covariates,
    extra_covariate = unique(unlist(model_outcome_spec$extra_covariates))
  )
  role_spec <- rbindlist(lapply(names(variables_by_role), function(role) {
    variables <- variables_by_role[[role]]
    data.table(variable = variables, role = rep(role, length(variables)))
  }))
  variable_spec <- role_spec[, .(roles = paste(unique(role), collapse = ";")),
    by = variable
  ]

  summary <- rbindlist(lapply(seq_len(nrow(variable_spec)), function(index) {
    variable <- variable_spec$variable[[index]]
    values <- data[[variable]]
    n_missing <- sum(is.na(values))
    # NA and NaN are missing; count only infinities in the separate category.
    n_nonfinite <- if (is.numeric(values)) sum(is.infinite(values)) else 0L
    n_total <- nrow(data)

    data.table(
      variable = variable,
      roles = variable_spec$roles[[index]],
      n_total = n_total,
      n_observed = n_total - n_missing - n_nonfinite,
      n_missing = n_missing,
      pct_missing = 100 * n_missing / n_total,
      n_nonfinite = n_nonfinite
    )
  }))
  setorderv(summary, c("pct_missing", "variable"), c(-1L, 1L))
  summary[]
}
