# Project hooks for the synthetic-data template (agent-workshop
# skills/synthetic-data). Everything specific to sleep_biomarkers lives here.
source("synthetic/core.R")

# Real input paths, resolved the same way as _targets.R. Called only by the
# structure check's human-operator mode; agents never call it.
real_input_paths <- function(env_file = ".env") {
  dotenv::load_dot_env(env_file)
  c(
    main = file.path(Sys.getenv("SLEEP_BIOMARKER_DIR"), "example1.csv"),
    batch = Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE")
  )
}

# One plasma row per participant; CSF rows for participants with any CSF
# value; a few DBS rows. Plasma batch prefixes take exactly two values.
make_batch_data <- function(main_data, n_dbs = 5L) {
  ids <- main_data$subject_id
  plasma_batch <- rep_len(c("batch1", "batch2"), length(ids))
  csf_columns <- grep("_csf$", names(main_data), value = TRUE)
  has_csf <- rowSums(!is.na(main_data[, ..csf_columns])) > 0
  csf_ids <- ids[has_csf]
  dbs_ids <- sample(ids, n_dbs)
  rows <- rbind(
    data.table(type = "Plasma", id = ids, prefix = plasma_batch),
    data.table(type = "CSF", id = csf_ids, prefix = "batch1"),
    data.table(type = "DBS", id = dbs_ids, prefix = "batch2")
  )
  rows[, simoa := paste0(prefix, "_", seq_len(.N)), by = prefix]
  rows[, .(`Sample Type` = type, `SIMOA ID` = simoa, `Sample ID` = id)]
}

# Invented exclusions in the agreed CSV format; IDs are synthetic row numbers.
make_variable_exclusions <- function() {
  data.table(
    variable = c(
      "hip_total",
      "wmh_global",
      "nfl_mean_conc_csf",
      "BP24h_asleep_sys_mean"
    ),
    excluded_subject_ids = c("3;17", "3", "", "8")
  )
}

generate_synthetic_inputs <- function(
  output_dir = "synthetic/data",
  dictionary_file = "synthetic/dictionary.csv",
  blocks_file = "synthetic/blocks.csv",
  effects = read_effects("synthetic/effects.R"),
  config_source = "config",
  n = 241L,
  seed = 20261201L
) {
  set.seed(seed)
  dictionary <- read_dictionary(dictionary_file)
  blocks <- fread(blocks_file)
  main_data <- make_table(dictionary, blocks, "main", n, effects)
  batch_data <- make_batch_data(main_data)
  config_dir <- file.path(output_dir, "config")
  dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)
  # Only the three non-ID configuration files are copied.
  for (name in c(
    "model_outcomes.csv",
    "outcome_settings.csv",
    "predictor_labels.csv"
  )) {
    file.copy(
      file.path(config_source, name),
      file.path(config_dir, name),
      overwrite = TRUE
    )
  }
  write_table(
    make_variable_exclusions(),
    file.path(config_dir, "variable_exclusions.csv")
  )
  write_table(main_data, file.path(output_dir, "example1.csv"))
  write_table(batch_data, file.path(output_dir, "biomarker_batches.csv"))
  invisible(list(main = main_data, batch = batch_data))
}
