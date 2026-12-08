# Project-specific synthetic inputs (see the synthetic-data skill). The
# dictionary describes every raw input column the pipeline reads; this file
# turns it into the invented files stage 0 hands to the load stage. Every value
# is invented; nothing is derived from study data.

# Planted effects for the synthetic run: functions(data) -> data, applied to
# complete generated values before missingness. They act on raw input columns,
# so write them on the scale the pipeline models (pTau-217 is logged in
# preparation: multiply it by exp(effect)). A function, not a list, so targets
# tracks changes to it. Empty: structure only. Example:
#   list(function(data) {
#     z <- as.numeric(scale(data$psg_n3_per))
#     nocturnal <- data$BP24h_asleep_sys_mean >= 120 | data$BP24h_asleep_dia_mean >= 70
#     data[, ptau217_mean_conc_plasma := ptau217_mean_conc_plasma * exp(-0.10 * z - 0.20 * z * nocturnal)]
#   })
synthetic_effects <- function() {
  list()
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
# `unused_measure` stands for the real file's many columns the pipeline never
# reads: the exclusions file may list them, and the load stage must drop them.
make_variable_exclusions <- function() {
  data.table(
    variable = c(
      "hip_total",
      "wmh_global",
      "nfl_mean_conc_csf",
      "BP24h_asleep_sys_mean",
      "unused_measure"
    ),
    excluded_subject_ids = c("3;17", "3", "", "8", "5;9")
  )
}

# Both input tables from one fixed seed, so the invented study is identical on
# every run and machine, independent of target order or worker.
generate_synthetic_tables <- function(
  dictionary,
  blocks,
  effects,
  n = 241L,
  seed = 20261201L
) {
  set.seed(seed)
  main <- make_synthetic_table(dictionary, blocks, "main", n, effects)
  list(main = main, batch = make_batch_data(main))
}
