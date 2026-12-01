# Generate invented input files for synthetic pipeline runs.
# Run from the repository root: Rscript --vanilla synthetic/generate.R
# Reads only synthetic/ specification files and the three non-ID config CSVs.
library(data.table)

split_list <- function(cell) {
  if (is.na(cell) || cell == "") character() else strsplit(cell, ";", fixed = TRUE)[[1]]
}

# Typical value is the centre; min/max are treated as roughly +/- 3 SD and
# enforced by truncation, so every value stays inside the stated range.
draw_numeric <- function(n, distribution, min, typical, max) {
  values <- if (distribution == "lognormal") {
    exp(rnorm(n, log(typical), (log(max) - log(min)) / 6))
  } else {
    rnorm(n, typical, (max - min) / 6)
  }
  pmin(pmax(values, min), max)
}

draw_categorical <- function(n, levels, probs) {
  sample(levels, n, replace = TRUE, prob = probs)
}

# Effects are functions(data) -> data applied before missingness, so a
# planted effect is visible in complete cases. See synthetic/effects.R.
make_main_data <- function(dictionary, blocks, n, effects = list()) {
  columns <- dictionary[file == "main"]
  data <- data.table(subject_id = seq_len(n))
  for (i in seq_len(nrow(columns))) {
    spec <- columns[i]
    if (spec$type == "numeric") {
      data[, (spec$column) := draw_numeric(
        n, spec$distribution, spec$min, spec$typical, spec$max
      )]
    } else if (spec$type == "categorical") {
      data[, (spec$column) := draw_categorical(
        n, split_list(spec$levels), as.numeric(split_list(spec$probs))
      )]
    }
  }
  for (effect in effects) {
    data <- effect(data)
  }
  for (i in seq_len(nrow(blocks))) {
    block_columns <- columns[block == blocks$block[[i]], column]
    missing <- runif(n) < blocks$missing_pct[[i]] / 100
    data[missing, (block_columns) := NA]
  }
  for (i in seq_len(nrow(columns))) {
    spec <- columns[i]
    if (spec$missing_pct > 0) {
      missing <- runif(n) < spec$missing_pct / 100
      data[missing, (spec$column) := NA]
    }
  }
  data[]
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
    variable = c("hip_total", "wmh_global", "nfl_mean_conc_csf", "BP24h_asleep_sys_mean"),
    excluded_subject_ids = c("3;17", "3", "", "8")
  )
}

generate_synthetic_inputs <- function(
  output_dir = "synthetic/data",
  dictionary_file = "synthetic/dictionary.csv",
  blocks_file = "synthetic/blocks.csv",
  effects_file = "synthetic/effects.R",
  config_source = "config",
  n = 241L,
  seed = 20261201L
) {
  set.seed(seed)
  dictionary <- fread(dictionary_file, na.strings = "")
  dictionary[is.na(missing_pct), missing_pct := 0]
  blocks <- fread(blocks_file)
  effects <- local({
    source(effects_file, local = TRUE)
    synthetic_effects
  })
  main_data <- make_main_data(dictionary, blocks, n, effects)
  batch_data <- make_batch_data(main_data)
  config_dir <- file.path(output_dir, "config")
  dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)
  # Only the three non-ID configuration files are copied.
  for (name in c("model_outcomes.csv", "outcome_settings.csv", "predictor_labels.csv")) {
    file.copy(file.path(config_source, name), file.path(config_dir, name), overwrite = TRUE)
  }
  fwrite(make_variable_exclusions(), file.path(config_dir, "variable_exclusions.csv"))
  fwrite(main_data, file.path(output_dir, "example1.csv"), na = "NA")
  fwrite(batch_data, file.path(output_dir, "biomarker_batches.csv"))
  invisible(list(main = main_data, batch = batch_data))
}

if (sys.nframe() == 0L) {
  generate_synthetic_inputs()
  cat("Synthetic inputs written to synthetic/data\n")
}
