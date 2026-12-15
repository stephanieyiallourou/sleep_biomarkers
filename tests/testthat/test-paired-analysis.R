test_that("paired samples, matched references, contrasts and the whole-CSF exclusion work on invented fixtures", {
  # Synthetic fixtures only. Never source _targets.R or read configuration/data.

  pairs <- data.table(biomarker = "Synthetic", plasma = "p", csf = "c")
  outcomes <- data.table(
    analysis_profile = rep(c("biomarker", "ahi_sensitivity"), each = 2),
    outcome = rep(c("p", "c"), 2),
    extra_covariates = list(character(), "batch", "ahi", c("batch", "ahi"))
  )
  plan <- CJ(
    analysis_profile = c("biomarker", "ahi_sensitivity"),
    cohort = c("model_specific", "paired")
  )
  spec <- make_analysis_specs(outcomes, plan, "sleep", pairs, "age")
  expect_all(
    nrow(spec) == 8L,
    !anyDuplicated(spec[, .(analysis_profile, cohort, outcome, predictor)])
  )
  set.seed(12)
  n <- 120L
  fixture <- data.table(
    p = rnorm(n),
    c = rnorm(n),
    sleep = rnorm(n),
    age = rnorm(n),
    ahi = rnorm(n),
    batch = rep(c(0, 1), n / 2)
  )
  fixture[1, p := NA_real_]
  fixture[2, c := NA_real_]
  fixture[3, ahi := NA_real_]
  fixture[4, batch := NA_real_]
  paired <- spec[cohort == "paired" & analysis_profile == "ahi_sensitivity"]
  a <- select_model_sample(fixture, paired[outcome == "p"])
  b <- select_model_sample(fixture, paired[outcome == "c"])
  expect_all(identical(a, b), nrow(a) == n - 4L)
  model <- fit_planned_model(
    fixture,
    paired[outcome == "p"],
    n,
    "age",
    "age",
    c(.1, .5, .9)
  )
  expect_all(
    model$n_complete == n - 4L,
    model$reference$n_complete == model$n_complete,
    identical(model$model_data$sleep, model$reference$model_data$sleep),
    identical(model$spline_knots$sleep, model$reference$spline_knots$sleep)
  )
  expect_all(identical(
    make_predictor_contrasts(model$model_data, "sleep", c(.25, .5, .75)),
    make_predictor_contrasts(
      model$reference$model_data,
      "sleep",
      c(.25, .5, .75)
    )
  ))
  # The whole-CSF rule uses supplied IDs, before transformations, without
  # changing plasma or MRI fields. IDs here are invented fixture keys.
  main <- data.table(
    subject_id = 1:4,
    ptau217_mean_conc_plasma = 1:4,
    ptau217_mean_conc_csf = 2:5,
    gfap_mean_conc_plasma = 3:6,
    gfap_mean_conc_csf = 4:7,
    nfl_mean_conc_plasma = 5:8,
    nfl_mean_conc_csf = 6:9,
    ab4240ratio_csf = rep(.1, 4),
    ab4240ratio_plasma = rep(.2, 4),
    wmh_global = 1:4,
    apoe_allele1 = "CT",
    apoe_allele2 = "TC"
  )
  batches <- data.table(
    `Sample Type` = "Plasma",
    `SIMOA ID` = c("A_1", "A_2", "B_1", "B_2"),
    `Sample ID` = 1:4
  )
  prepared <- prepare_shared_data(
    main,
    batches,
    data.table(variable = character(), excluded_subject_ids = list()),
    "batch",
    2
  )
  expect_all(
    is.na(prepared[subject_id == 2, ab4240ratio_csf]),
    is.na(prepared[subject_id == 2, log_ptau217_mean_conc_csf]),
    is.na(prepared[subject_id == 2, log_gfap_mean_conc_csf]),
    is.na(prepared[subject_id == 2, log_nfl_mean_conc_csf]),
    prepared[subject_id == 2, log_gfap_mean_conc_plasma] == log(4),
    prepared[subject_id == 2, log_nfl_mean_conc_plasma] == log(6),
    prepared[subject_id == 2, ab4240ratio_plasma] == .2,
    !"ab_ratio_plasma" %in% names(prepared),
    !anyNA(main)
  )
  cat(
    "PASS: synthetic paired samples, matched references, contrasts and CSF exclusion\n"
  )
})
