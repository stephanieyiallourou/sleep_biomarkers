# Stage 3: one model per spec row. Static branching is only the outer layer,
# one block per cohort: a cohort's models depend on that cohort's data alone,
# so a change to one cohort's preparation refits only its own models. Inside
# each block, models branch dynamically over spec rows.
cohort_values <- data.table(
  chosen_cohort = c(
    "model_specific",
    "paired",
    "standard_complete",
    "plasma_cv"
  ),
  main_data = rlang::syms(c(
    "shared_analysis_data",
    "shared_analysis_data",
    "standard_complete_case_data",
    "plasma_cv_data"
  )),
  moderation_data = rlang::syms(c(
    "moderation_analysis_data",
    "moderation_analysis_data",
    "moderation_complete_case_data",
    "moderation_plasma_cv_data"
  ))
)

model_targets <- list(
  # Which profiles run in which cohorts (profile-cohort plan).
  tar_target(
    analysis_plan,
    data.table(
      analysis_profile = c(
        "biomarker",
        "mri",
        "tst_sensitivity",
        "ahi_sensitivity",
        "waso_sensitivity",
        "biomarker",
        "mri",
        "biomarker",
        "biomarker",
        "tst_sensitivity",
        "ahi_sensitivity",
        "waso_sensitivity"
      ),
      cohort = c(
        "model_specific",
        "model_specific",
        "model_specific",
        "model_specific",
        "model_specific",
        "standard_complete",
        "standard_complete",
        "plasma_cv",
        "paired",
        "paired",
        "paired",
        "paired"
      )
    )
  ),
  tar_target(biomarker_pairs, make_biomarker_pairs()),
  tar_target(moderation_outcome_map, make_moderation_outcome_map()),
  tar_target(
    moderation_biomarker_pairs,
    make_moderation_pairs(biomarker_pairs, moderation_outcome_map)
  ),
  tar_target(spline_covariates, c("age", "bmi", "psg_tst")),
  tar_target(
    rcs_knot_probs,
    c(lower = 0.10, middle = 0.50, upper = 0.90)
  ),
  tar_target(
    model_spec,
    make_analysis_specs(
      model_outcome_spec,
      analysis_plan,
      predictors,
      biomarker_pairs,
      base_covariates
    )
  ),
  tar_target(
    moderation_model_spec,
    make_moderation_specs(model_spec, moderator_spec, moderation_outcome_map)
  ),
  tar_map(
    values = cohort_values,
    names = chosen_cohort,
    tar_target(main_spec, model_spec[cohort == chosen_cohort]),
    tar_target(
      main_effect_model,
      fit_planned_model(
        data = main_data,
        spec = main_spec,
        n_source = nrow(shared_analysis_data),
        base_covariates = base_covariates,
        spline_covariates = spline_covariates,
        knot_probs = rcs_knot_probs
      ),
      pattern = map(main_spec),
      iteration = "list"
    ),
    tar_target(
      moderation_spec,
      moderation_model_spec[cohort == chosen_cohort]
    ),
    tar_target(
      moderation_model,
      fit_moderation(
        data = moderation_data,
        spec = moderation_spec,
        n_source = nrow(shared_analysis_data),
        moderator_type = moderator_spec[
          moderator == moderation_spec$moderator,
          type
        ],
        base_covariates = base_covariates,
        spline_covariates = spline_covariates,
        knot_probs = rcs_knot_probs
      ),
      pattern = map(moderation_spec),
      iteration = "list"
    )
  )
)
