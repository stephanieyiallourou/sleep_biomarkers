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
  poor_bp_subject_ids,
  categorical_covariates
) {
  data <- copy(main_data)
  data[, subject_id := as.numeric(subject_id)]
  data[, ab_ratio_plasma := ab42_mean_conc_plasma / ab40_mean_conc_plasma]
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

  batches <- prepare_biomarker_batches(batch_data)
  data <- merge(data, batches, by = "subject_id", sort = FALSE)
  data <- data[!subject_id %in% poor_bp_subject_ids]
  data[,
    (categorical_covariates) := lapply(.SD, as.factor),
    .SDcols = categorical_covariates
  ]
  data[]
}

prepare_profile_data <- function(data, profile_spec, model_outcome_spec) {
  profile <- profile_spec$analysis_profile
  prepared <- copy(data)

  if (profile == "primary") {
    prepared[, analysis_profile := profile]
  } else {
    prepared[, wmh_log := log(wmh_global + 1)]
    er_qc <- model_outcome_spec[
      analysis_profile == profile &
        lengths(qc_excluded_subject_ids) > 0
    ]
    for (index in seq_len(nrow(er_qc))) {
      outcome <- er_qc$outcome[[index]]
      excluded_ids <- er_qc$qc_excluded_subject_ids[[index]]
      prepared[subject_id %in% excluded_ids, (outcome) := NA_real_]
    }
    prepared[, analysis_profile := profile]
  }

  prepared[]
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
      poor_bp_subject_ids = poor_bp_subject_ids,
      categorical_covariates = categorical_covariates
    )
  ),
  tar_target(
    profile_spec_branch,
    split(profile_config, seq_len(nrow(profile_config))),
    iteration = "list"
  ),
  tar_target(
    prepared_profile_data,
    prepare_profile_data(
      data = shared_analysis_data,
      profile_spec = profile_spec_branch,
      model_outcome_spec = model_outcome_spec
    ),
    pattern = map(profile_spec_branch),
    iteration = "list"
  ),
  tar_target(
    prepared_analysis_data,
    rbindlist(prepared_profile_data, use.names = TRUE, fill = TRUE)
  )
)
