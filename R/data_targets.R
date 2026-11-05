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

data_targets <- list(
  tar_target(
    main_data_file,
    file.path(root_dir, "example1.csv"),
    format = "file"
  ),
  tar_target(
    biomarker_batch_file,
    biomarker_file_path,
    format = "file"
  ),
  tar_target(imported_main_data, fread(main_data_file)),
  tar_target(imported_biomarker_batches, fread(biomarker_batch_file)),
  tar_target(
    shared_analysis_data,
    prepare_shared_data(
      main_data = imported_main_data,
      batch_data = imported_biomarker_batches,
      variable_exclusion_spec = variable_exclusion_spec,
      categorical_covariates = categorical_covariates,
      csf_excluded_subject_ids = csf_excluded_subject_ids
    )
  ),
  tar_target(
    standard_complete_case_data,
    prepare_complete_case_data(
      data = shared_analysis_data,
      model_outcome_spec = model_outcome_spec[
        analysis_profile %in% c("biomarker", "mri")
      ],
      predictors = predictors,
      base_covariates = base_covariates
    )
  )
)
