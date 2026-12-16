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

test_that("the plasma CV cohort keeps an outcome only with a CV below the cutoff", {
  # CVs are fractions; singlicates have none (NA). Invented fixture rows:
  # 1 passes everything; 2 has CV exactly at the cutoff; 3 is a singlicate;
  # 4 fails only the Abeta42 CV; 5 has an outcome already missing.
  data <- data.table(
    subject_id = 1:5,
    log_ptau217_mean_conc_plasma = c(1, 2, 3, 4, NA),
    gfap_mean_conc_plasma = c(1, 2, 3, 4, 5),
    log_gfap_mean_conc_plasma = log(c(1, 2, 3, 4, 5)),
    nfl_mean_conc_plasma = c(1, 2, 3, 4, 5),
    log_nfl_mean_conc_plasma = log(c(1, 2, 3, 4, 5)),
    ab4240ratio_plasma = c(.1, .1, .1, .1, .1),
    ptau217_cv_plasma = c(.05, .2, NA, .05, .05),
    gfap_cv_plasma = c(.05, .05, NA, .3, .05),
    nfl_cv_plasma = c(.19, .05, .05, .05, .05),
    ab40_cv_plasma = c(.05, .05, .05, .05, .05),
    ab42_cv_plasma = c(.05, .05, .05, .25, .05)
  )
  before <- copy(data)
  kept <- prepare_plasma_cv_data(data, make_plasma_cv_spec(), 0.2)
  expect_all(
    # Strictly below: a CV of exactly 0.2 and a missing CV are both dropped.
    identical(
      !is.na(kept$log_ptau217_mean_conc_plasma),
      c(TRUE, FALSE, FALSE, TRUE, FALSE)
    ),
    # Raw and log versions of one analyte follow the same CV.
    identical(
      !is.na(kept$gfap_mean_conc_plasma),
      c(TRUE, TRUE, FALSE, FALSE, TRUE)
    ),
    identical(
      !is.na(kept$log_gfap_mean_conc_plasma),
      !is.na(kept$gfap_mean_conc_plasma)
    ),
    identical(
      !is.na(kept$nfl_mean_conc_plasma),
      c(TRUE, TRUE, TRUE, TRUE, TRUE)
    ),
    identical(
      !is.na(kept$log_nfl_mean_conc_plasma),
      !is.na(kept$nfl_mean_conc_plasma)
    ),
    # The ratio needs both Abeta CVs.
    identical(
      !is.na(kept$ab4240ratio_plasma),
      c(TRUE, TRUE, TRUE, FALSE, TRUE)
    ),
    # One outcome's CV never removes another outcome, nor any row.
    nrow(kept) == nrow(data),
    identical(data, before)
  )
})

test_that("moderation specs rename GFAP and NfL to their log versions", {
  outcome_map <- make_moderation_outcome_map()
  spec <- data.table(
    analysis_profile = "biomarker",
    cohort = "paired",
    outcome = c("gfap_mean_conc_plasma", "log_ptau217_mean_conc_csf"),
    predictor = "x",
    extra_covariates = list(character()),
    reference_profile = "biomarker",
    reference_covariates = list(character()),
    sample_variables = list(
      c("gfap_mean_conc_plasma", "gfap_mean_conc_csf", "age"),
      c("log_ptau217_mean_conc_plasma", "log_ptau217_mean_conc_csf", "age")
    )
  )
  crossed <- make_moderation_specs(spec, moderator_spec, outcome_map)
  first <- crossed[outcome == "log_gfap_mean_conc_plasma"]
  pairs <- make_moderation_pairs(make_biomarker_pairs(), outcome_map)
  expect_all(
    nrow(first) == nrow(moderator_spec),
    identical(
      first$sample_variables[[1]],
      c("log_gfap_mean_conc_plasma", "log_gfap_mean_conc_csf", "age")
    ),
    # Outcomes outside the map, and the unmapped spec, are unchanged.
    "log_ptau217_mean_conc_csf" %in% crossed$outcome,
    identical(spec$outcome[[1]], "gfap_mean_conc_plasma"),
    identical(
      pairs$plasma,
      c(
        "log_ptau217_mean_conc_plasma",
        "log_gfap_mean_conc_plasma",
        "log_nfl_mean_conc_plasma",
        "ab4240ratio_plasma"
      )
    ),
    identical(
      pairs$csf,
      c(
        "log_ptau217_mean_conc_csf",
        "log_gfap_mean_conc_csf",
        "log_nfl_mean_conc_csf",
        "ab4240ratio_csf"
      )
    )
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

test_that("shared data carries log GFAP and NfL beside the raw columns", {
  logged <- c(
    "log_gfap_mean_conc_plasma",
    "log_gfap_mean_conc_csf",
    "log_nfl_mean_conc_plasma",
    "log_nfl_mean_conc_csf"
  )
  raw <- sub("^log_", "", logged)
  expect_all(
    all(c(logged, raw) %in% names(shared)),
    isTRUE(all.equal(
      shared$log_gfap_mean_conc_plasma,
      log(shared$gfap_mean_conc_plasma)
    )),
    isTRUE(all.equal(
      shared$log_nfl_mean_conc_csf,
      log(shared$nfl_mean_conc_csf)
    ))
  )
})

test_that("the plasma CV cohort plans only plasma outcomes, biomarker profile", {
  plan <- data.table(
    analysis_profile = c("biomarker", "biomarker"),
    cohort = c("model_specific", "plasma_cv")
  )
  specs <- make_analysis_specs(
    outcomes[analysis_profile == "biomarker"],
    plan,
    "psg_n3_per",
    make_biomarker_pairs(),
    base_covariates
  )
  cv <- specs[cohort == "plasma_cv"]
  expect_all(
    nrow(cv) > 0L,
    all(grepl("_plasma$", cv$outcome)),
    identical(unique(cv$analysis_profile), "biomarker"),
    # The other cohort keeps its CSF outcomes.
    any(grepl("_csf$", specs[cohort == "model_specific", outcome]))
  )
})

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

test_that("observed points have no colour gradient for the continuous moderator", {
  settings <- data.table(
    outcome = "log_ptau217_mean_conc_plasma",
    outcome_label = "pTau-217"
  )
  labels <- data.table(predictor = "psg_n3_per", predictor_label = "N3%")
  has_points <- function(selected) {
    model <- fit(selected)
    curves <- predict_moderation_curves(
      model,
      .95,
      c(.03, .97),
      moderator_probs
    )
    curves[, moderator := selected]
    observations <- extract_moderation_observations(model)
    window <- quantile(model$model_data$psg_n3_per, c(.03, .97))
    spec <- data.table(
      moderator = selected,
      analysis_profile = model$analysis_profile,
      cohort = model$cohort,
      predictor = model$predictor,
      inference_type = "standard",
      outcomes = list(model$outcome)
    )
    plot <- build_moderation_plot(
      spec,
      curves,
      data.table(
        predictor = "psg_n3_per",
        x_min = window[[1]],
        x_max = window[[2]]
      ),
      settings,
      labels,
      observations,
      show_points = TRUE,
      moderator_spec = moderator_spec
    )
    point_layers <- Filter(
      function(layer) inherits(layer$geom, "GeomPoint"),
      plot$layers
    )
    list(
      n = length(point_layers),
      maps_colour = any(vapply(
        point_layers,
        function(layer) "colour" %in% names(layer$mapping),
        logical(1)
      )),
      fixed = point_layers[[1]]$aes_params$colour,
      scales = vapply(plot$scales$scales, function(s) s$aesthetics[[1]], "")
    )
  }
  binary <- has_points("nocturnal_htn")
  continuous <- has_points("BP24h_asleep_sys_dip_percent")
  expect_all(
    # Binary: subgroup colours, as before.
    binary$n == 1L,
    binary$maps_colour,
    # Continuous: points are drawn, in one fixed grey, with no colour mapping
    # and no extra colour scale beyond the one for the curves.
    continuous$n == 1L,
    !continuous$maps_colour,
    identical(continuous$fixed, "#555555"),
    sum(continuous$scales == "colour") == 1L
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
