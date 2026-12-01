# Run from the repository root: Rscript --vanilla tests/test-moderation.R
# Invented data only. Generates synthetic inputs with a planted effect into a
# temporary directory and runs the project's real preparation, moderation fit
# and inference code on them. Reads synthetic/ files and the three non-ID
# configuration CSVs; never sources _targets.R or reads .env or study data.
library(data.table)
library(rms)
library(marginaleffects)
library(targets)
for (file in c(
  "R/config_helpers.R",
  "R/data_targets.R",
  "R/analysis_targets.R",
  "R/cohort_helpers.R",
  "R/moderation_helpers.R"
)) {
  source(file)
}
source("synthetic/project.R")

thresholds <- list(systolic = 120, diastolic = 70)

# Nocturnal hypertension rule, including one-reading-missing cases.
local({
  systolic <- c(119, 120, 119, 119, NA, NA, 130, 110, NA)
  diastolic <- c(69, 60, 70, NA, 75, 65, NA, NA, NA)
  expected <- c("No", "Yes", "Yes", NA, "Yes", NA, "Yes", NA, NA)
  derived <- derive_nocturnal_htn(systolic, diastolic, thresholds)
  stopifnot(
    identical(levels(derived), c("No", "Yes")),
    identical(as.character(derived), expected)
  )
})

moderator_spec <- data.table(
  moderator = c("nocturnal_htn", "BP24h_dipper", "BP24h_asleep_sys_mean"),
  label = c("Nocturnal hypertension", "BP dipping", "Night-time systolic BP"),
  type = c("binary", "binary", "continuous")
)

# Spec crossing keeps every existing row once per moderator.
local({
  spec <- data.table(
    analysis_profile = "biomarker", cohort = c("model_specific", "paired"),
    outcome = "y", predictor = "x", extra_covariates = list(character()),
    reference_profile = "biomarker", reference_covariates = list(character()),
    sample_variables = list("y")
  )
  crossed <- make_moderation_specs(spec, moderator_spec)
  stopifnot(
    nrow(crossed) == 6L,
    identical(crossed$moderator, rep(moderator_spec$moderator, 2)),
    !"reference_profile" %in% names(crossed)
  )
})

# Planted effect, written on the modelled (log) scale of plasma pTau-217:
# N3% lowers it only with nocturnal hypertension. The effect is large so that
# a 241-participant run detects it reliably.
planted <- list(function(data) {
  z <- as.numeric(scale(data$psg_n3_per))
  nocturnal <- data$BP24h_asleep_sys_mean >= 120 |
    data$BP24h_asleep_dia_mean >= 70
  data[,
    ptau217_mean_conc_plasma := ptau217_mean_conc_plasma *
      exp(-0.6 * z * nocturnal)
  ]
})

directory <- tempfile("synthetic-moderation-")
on.exit(unlink(directory, recursive = TRUE))
generated <- generate_synthetic_inputs(output_dir = directory, effects = planted)
config <- file.path(directory, "config")
shared <- prepare_shared_data(
  main_data = fread(file.path(directory, "example1.csv")),
  batch_data = fread(file.path(directory, "biomarker_batches.csv")),
  variable_exclusion_spec = read_variable_exclusion_spec(
    file.path(config, "variable_exclusions.csv")
  ),
  categorical_covariates = c(
    "sex", "batch", "diabetes_meds", "depression_meds",
    "hypertensive_meds", "APOE_e4_carrier"
  ),
  csf_excluded_subject_ids = 59
)
moderation_data <- prepare_moderation_data(shared, moderator_spec, thresholds)
stopifnot(
  nrow(moderation_data) < nrow(shared),
  !anyNA(moderation_data$nocturnal_htn),
  !anyNA(moderation_data$BP24h_dipper)
)

base_covariates <- c(
  "age", "sex", "bmi", "batch", "diabetes_meds",
  "depression_meds", "hypertensive_meds", "APOE_e4_carrier"
)
outcomes <- read_model_outcome_spec(file.path(config, "model_outcomes.csv"))
model_spec <- make_analysis_specs(
  outcomes[analysis_profile == "biomarker" & outcome == "log_ptau217_mean_conc_plasma"],
  data.table(analysis_profile = "biomarker", cohort = "model_specific"),
  "psg_n3_per",
  make_biomarker_pairs(),
  base_covariates
)
specs <- make_moderation_specs(model_spec, moderator_spec)

fit <- function(selected) {
  spec <- specs[moderator == selected]
  fit_moderation(
    moderation_data, spec,
    moderator_spec[moderator == selected, type],
    base_covariates, c("age", "bmi", "psg_tst"), c(0.1, 0.5, 0.9)
  )
}

# Planted interaction is recovered: a strong joint test, a clearly negative
# 25th -> 75th N3% contrast with nocturnal hypertension and a weaker one
# without it.
htn <- fit("nocturnal_htn")
htn_results <- extract_moderation_results(htn, c(.25, .5, .75), c(.25, .5, .75))
wide <- htn_results[inference_type == "hc3" & contrast == "p25_to_p75"]
stopifnot(
  setequal(wide$subgroup, c("overall", "No", "Yes")),
  wide[subgroup == "Yes", estimate < 0 & conf_high < 0],
  wide[subgroup == "Yes", estimate] < wide[subgroup == "No", estimate],
  wide$interaction_p[[1]] < 0.01,
  sum(wide[subgroup != "overall", n_subgroup]) == htn$n_complete
)

# Moderators without a planted effect still fit and report all rows.
for (selected in c("BP24h_dipper", "BP24h_asleep_sys_mean")) {
  results <- extract_moderation_results(fit(selected), c(.25, .5, .75), c(.25, .5, .75))
  expected <- if (selected == "BP24h_dipper") c("overall", "No", "Yes") else c("overall", "p25", "p50", "p75")
  stopifnot(
    setequal(results$subgroup, expected),
    nrow(results) == 2L * 3L * length(expected),
    all(is.finite(results$estimate))
  )
}

# The continuous moderator's percentile values come from the model sample.
continuous <- fit("BP24h_asleep_sys_mean")
levels <- moderator_levels(continuous, c(.25, .5, .75))
stopifnot(all.equal(
  levels$moderator_value,
  unname(quantile(continuous$model_data$BP24h_asleep_sys_mean, c(.25, .5, .75)))
))

# Curves: one per subgroup and inference type, within the model's X window.
curves <- predict_moderation_curves(htn, .95, c(.03, .97), c(.25, .5, .75))
window <- quantile(htn$model_data$psg_n3_per, c(.03, .97))
stopifnot(
  setequal(curves$curve_group, c("No", "Yes")),
  setequal(curves$inference_type, c("standard", "hc3")),
  all(curves$x >= window[[1]] - 1e-9 & curves$x <= window[[2]] + 1e-9),
  curves[curve_group == "Yes", estimate[which.max(x)] < estimate[which.min(x)]]
)

cat("PASS: nocturnal hypertension rule, spec crossing, ABPM population and",
  "recovery of a planted sleep x nocturnal hypertension effect\n")
