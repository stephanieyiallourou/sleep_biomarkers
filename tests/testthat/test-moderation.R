# Invented data only. Generates synthetic inputs with a planted effect and runs
# the project's real preparation, moderation fit and inference code on them.
# Reads synthetic/ files and the three non-ID configuration CSVs; never reads
# .env or study data.
thresholds <- list(systolic = 120, diastolic = 70)
moderator_spec <- data.table(
  moderator = c(
    "nocturnal_htn",
    "BP24h_dipper",
    "BP24h_asleep_sys_dip_percent"
  ),
  label = c(
    "Nocturnal hypertension",
    "BP dipping",
    "Night-time systolic BP dip"
  ),
  type = c("binary", "binary", "continuous")
)
base_covariates <- c(
  "age",
  "sex",
  "bmi",
  "batch",
  "diabetes_meds",
  "depression_meds",
  "hypertensive_meds",
  "APOE_e4_carrier"
)
probs <- c(.25, .5, .75)
moderator_probs <- c(.10, .90)

test_that("nocturnal hypertension is Yes if either reading meets its threshold", {
  systolic <- c(119, 120, 119, 119, NA, NA, 130, 110, NA)
  diastolic <- c(69, 60, 70, NA, 75, 65, NA, NA, NA)
  derived <- derive_nocturnal_htn(systolic, diastolic, thresholds)
  expect_identical(levels(derived), c("No", "Yes"))
  expect_identical(
    as.character(derived),
    c("No", "Yes", "Yes", NA, "Yes", NA, "Yes", NA, NA)
  )
})

test_that("moderator specs repeat every existing row once per moderator", {
  spec <- data.table(
    analysis_profile = "biomarker",
    cohort = c("model_specific", "paired"),
    outcome = "y",
    predictor = "x",
    extra_covariates = list(character()),
    reference_profile = "biomarker",
    reference_covariates = list(character()),
    sample_variables = list("y")
  )
  crossed <- make_moderation_specs(spec, moderator_spec)
  expect_all(
    nrow(crossed) == 6L,
    identical(crossed$moderator, rep(moderator_spec$moderator, 2)),
    !"reference_profile" %in% names(crossed)
  )
})

# Planted effect, written on the modelled (log) scale of plasma pTau-217:
# N3% lowers it only with nocturnal hypertension. The effect is large so that
# a 241-participant run detects it reliably. Set the 0.6 to 0 once to confirm
# these tests go red.
planted <- list(function(data) {
  z <- as.numeric(scale(data$psg_n3_per))
  nocturnal <- data$BP24h_asleep_sys_mean >= 120 |
    data$BP24h_asleep_dia_mean >= 70
  data[,
    ptau217_mean_conc_plasma := ptau217_mean_conc_plasma *
      exp(-0.6 * z * nocturnal)
  ]
})

# One fit per moderator on the planted data, built once for the tests below.
tables <- generate_synthetic_tables(dictionary, blocks, planted)
exclusions_path <- write_table(
  make_variable_exclusions(),
  tempfile(fileext = ".csv")
)
shared <- prepare_shared_data(
  main_data = tables$main,
  batch_data = tables$batch,
  variable_exclusion_spec = drop_unread_exclusions(
    read_variable_exclusion_spec(exclusions_path),
    dictionary
  ),
  categorical_covariates = c(
    "sex",
    "batch",
    "diabetes_meds",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4_carrier"
  ),
  csf_excluded_subject_ids = 59
)
moderation_data <- prepare_moderation_data(shared, moderator_spec, thresholds)
outcomes <- read_model_outcome_spec(file.path(
  root,
  "config",
  "model_outcomes.csv"
))
model_spec <- make_analysis_specs(
  outcomes[
    analysis_profile == "biomarker" & outcome == "log_ptau217_mean_conc_plasma"
  ],
  data.table(analysis_profile = "biomarker", cohort = "model_specific"),
  "psg_n3_per",
  make_biomarker_pairs(),
  base_covariates
)
moderation_specs <- make_moderation_specs(model_spec, moderator_spec)
fit <- function(selected) {
  fit_moderation(
    moderation_data,
    moderation_specs[moderator == selected],
    nrow(shared),
    moderator_spec[moderator == selected, type],
    base_covariates,
    c("age", "bmi", "psg_tst"),
    c(0.1, 0.5, 0.9)
  )
}
htn <- fit("nocturnal_htn")

test_that("the ABPM population has every moderator", {
  expect_all(
    nrow(moderation_data) < nrow(shared),
    !anyNA(moderation_data$nocturnal_htn),
    !anyNA(moderation_data$BP24h_dipper)
  )
})

# A strong joint test, a clearly negative 25th -> 75th N3% contrast with
# nocturnal hypertension and a weaker one without it.
test_that("a planted sleep x nocturnal hypertension effect is recovered", {
  results <- extract_moderation_results(htn, probs, probs)
  wide <- results[inference_type == "hc3" & contrast == "p25_to_p75"]
  expect_all(
    setequal(wide$subgroup, c("overall", "No", "Yes")),
    wide[subgroup == "Yes", estimate < 0 & conf_high < 0],
    wide[subgroup == "Yes", estimate] < wide[subgroup == "No", estimate],
    wide$interaction_p[[1]] < 0.01,
    sum(wide[subgroup != "overall", n_subgroup]) == htn$n_complete
  )
})

test_that("counts add up from everyone supplied to the fitted model", {
  results <- extract_moderation_results(htn, probs, probs)
  expect_all(
    results$n_source == nrow(shared),
    results$n_excluded_cohort == nrow(shared) - nrow(moderation_data),
    results$n_excluded_cohort > 0,
    results$n_source ==
      results$n_excluded_cohort +
        results$n_excluded_missing +
        results$n_complete
  )
})

test_that("moderators without a planted effect still fit and report every row", {
  for (selected in c("BP24h_dipper", "BP24h_asleep_sys_dip_percent")) {
    results <- extract_moderation_results(fit(selected), probs, moderator_probs)
    expected <- if (selected == "BP24h_dipper") {
      c("overall", "No", "Yes")
    } else {
      c("overall", "p10", "p90")
    }
    expect_all(
      setequal(results$subgroup, expected),
      nrow(results) == 2L * 3L * length(expected),
      all(is.finite(results$estimate))
    )
  }
})

test_that("the continuous moderator's percentile values come from the model sample", {
  continuous <- fit("BP24h_asleep_sys_dip_percent")
  expect_equal(
    moderator_levels(continuous, moderator_probs)$moderator_value,
    unname(quantile(
      continuous$model_data$BP24h_asleep_sys_dip_percent,
      moderator_probs
    ))
  )
})

test_that("curves cover each subgroup within the model's X window", {
  curves <- predict_moderation_curves(htn, .95, c(.03, .97), probs)
  window <- quantile(htn$model_data$psg_n3_per, c(.03, .97))
  expect_all(
    setequal(curves$curve_group, c("No", "Yes")),
    setequal(curves$inference_type, c("standard", "hc3")),
    curves$x >= window[[1]] - 1e-9 & curves$x <= window[[2]] + 1e-9,
    curves[
      curve_group == "Yes",
      estimate[which.max(x)] < estimate[which.min(x)]
    ]
  )
})
