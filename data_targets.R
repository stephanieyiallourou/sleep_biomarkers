prepare_biomarker_batches <- function(path) {
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::filter(.data[["Sample Type"]] == "Plasma") |>
    dplyr::mutate(
      batch = factor(
        sub("_.*", "", .data[["SIMOA ID"]]),
        levels = c("batch1", "batch2"),
        labels = c("Batch 1", "Batch 2")
      ),
      subject_id = as.numeric(.data[["Sample ID"]])
    ) |>
    dplyr::select(subject_id, batch)
}

prepare_analysis_data <- function(sleep_path, biomarker_path, remove_cases) {
  d <- readr::read_csv(sleep_path, show_col_types = FALSE)

  d <- d |>
    dplyr::mutate(
      ab_ratio_plasma = ab42_mean_conc_plasma / ab40_mean_conc_plasma,
      APOE_e4e4_carrier = ifelse(
        (apoe_allele2 == "TC" & apoe_allele1 == "CT") |
          (apoe_allele2 == "TC" & apoe_allele1 == "CC") |
          (apoe_allele2 == "CC" & apoe_allele1 == "CC"),
        "Yes",
        "No"
      ),
      medhx_diabetes_new = ifelse(
        medhx_diabetes %in% c("Unknown", "No"),
        "No",
        medhx_diabetes
      ),
      log_ptau217_mean_conc_plasma = log(ptau217_mean_conc_plasma),
      log_ptau217_mean_conc_csf = log(ptau217_mean_conc_csf),
      subject_id = as.numeric(subject_id)
    )

  biomarker_batches <- prepare_biomarker_batches(biomarker_path)

  # This is the intended subject_id merge from the QMD (base merge uses `by`).
  df <- merge(d, biomarker_batches, by = "subject_id")
  df <- df[!df$subject_id %in% remove_cases, , drop = FALSE]

  factor_vars <- c(
    "BP24h_dipper",
    "sex",
    "batch",
    "depression_meds",
    "medhx_diabetes_new",
    "hypertensive_meds",
    "APOE_e4e4_carrier"
  )
  df[factor_vars] <- lapply(df[factor_vars], as.factor)
  df$BP24h_asleep_sys_dip_percent <- as.numeric(
    df$BP24h_asleep_sys_dip_percent
  )
  df
}

complete_for_variables <- function(data, variables) {
  dplyr::filter(
    data,
    dplyr::if_all(dplyr::all_of(variables), function(x) !is.na(x))
  )
}

data_targets <- list(
  tar_target(
    sleep_biomarker_file,
    file.path(root_dir, "example1.csv"),
    format = "file"
  ),
  tar_target(biomarker_batch_file, biomarker_file_path, format = "file"),
  tar_target(
    analysis_data,
    prepare_analysis_data(
      sleep_biomarker_file,
      biomarker_batch_file,
      remove_cases
    )
  ),
  tar_target(
    plasma_complete_data,
    complete_for_variables(
      analysis_data,
      c(sleep_predictors, plasma_outcomes)
    )
  ),
  tar_target(
    csf_complete_data,
    complete_for_variables(
      analysis_data,
      c(sleep_predictors, csf_outcomes)
    )
  )
)
