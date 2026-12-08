prepare_biomarker_batches <- function(data) {
  batches <- copy(data)
  batches <- batches[`Sample Type` == "Plasma"]
  batches[,
    batch := factor(
      sub("_.*", "", `SIMOA ID`),
      labels = c("Batch 1", "Batch 2")
    )
  ]
  batches[, subject_id := as.numeric(`Sample ID`)]
  batches[, .(subject_id, batch)]
}

prepare_shared_data <- function(
  main_data,
  batch_data,
  variable_exclusion_spec,
  categorical_covariates,
  csf_excluded_subject_ids
) {
  data <- copy(main_data)
  data[, subject_id := as.numeric(subject_id)]

  # Clean original measurements before deriving analysis variables.
  for (index in seq_len(nrow(variable_exclusion_spec))) {
    variable <- variable_exclusion_spec$variable[[index]]
    excluded_ids <- variable_exclusion_spec$excluded_subject_ids[[index]]
    data[subject_id %in% excluded_ids, (variable) := NA]
  }

  # Apply the explicitly agreed whole-CSF exclusion before log transforms.
  # Includes supplied ratios and any other CSF measurements in the input.
  csf_variables <- grep("_csf$", names(data), value = TRUE)
  data[subject_id %in% csf_excluded_subject_ids, (csf_variables) := NA]
  # Both ab4240ratio_* columns are supplied inputs, not derived here.
  data[,
    APOE_e4_carrier := ifelse(
      (apoe_allele2 == "TC" & apoe_allele1 == "CT") |
        (apoe_allele2 == "TC" & apoe_allele1 == "CC") |
        (apoe_allele2 == "CC" & apoe_allele1 == "CC"),
      "Yes",
      "No"
    )
  ]
  data[, log_ptau217_mean_conc_plasma := log(ptau217_mean_conc_plasma)]
  data[, log_ptau217_mean_conc_csf := log(ptau217_mean_conc_csf)]
  data[, wmh_log := log(wmh_global + 1)]

  batches <- prepare_biomarker_batches(batch_data)
  data <- merge(data, batches, by = "subject_id", sort = FALSE)
  data[,
    (categorical_covariates) := lapply(.SD, as.factor),
    .SDcols = categorical_covariates
  ]
  data[]
}

prepare_complete_case_data <- function(
  data,
  model_outcome_spec,
  predictors,
  base_covariates
) {
  required_variables <- unique(c(
    model_outcome_spec$outcome,
    predictors,
    base_covariates,
    unlist(model_outcome_spec$extra_covariates, use.names = FALSE)
  ))
  complete_rows <- complete.cases(data[, ..required_variables])
  # Retain all columns, not just those required to define the cohort.
  data[complete_rows]
}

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
  variable_spec <- role_spec[,
    .(roles = paste(unique(role), collapse = ";")),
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

# "Yes" if either night-time reading meets its threshold, even when the other
# is missing; "No" only when both are present and below; otherwise missing.
# prepare_moderation_data() then keeps only participants with every moderator,
# including the systolic reading itself, so a missing systolic is excluded there
# (docs/moderation-plan.md).
derive_nocturnal_htn <- function(systolic, diastolic, thresholds) {
  high <- (systolic >= thresholds$systolic) %in%
    TRUE |
    (diastolic >= thresholds$diastolic) %in% TRUE
  low <- (systolic < thresholds$systolic) %in%
    TRUE &
    (diastolic < thresholds$diastolic) %in% TRUE
  factor(
    fifelse(high, "Yes", fifelse(low, "No", NA_character_)),
    levels = c("No", "Yes")
  )
}

# The ABPM population: everyone with all three moderators available.
prepare_moderation_data <- function(data, moderator_spec, thresholds) {
  moderation <- copy(data)
  moderation[,
    nocturnal_htn := derive_nocturnal_htn(
      BP24h_asleep_sys_mean,
      BP24h_asleep_dia_mean,
      thresholds
    )
  ]
  moderation[, BP24h_dipper := factor(BP24h_dipper, levels = c("No", "Yes"))]
  moderators <- moderator_spec$moderator
  moderation[complete.cases(moderation[, ..moderators])]
}
