# Approved sleep × blood-pressure moderation plan

Implementation specification agreed in the interactive planning session for a
new paper. This file contains design decisions only, not study inputs or
results. Main-effect decisions in `report-plan.md` remain unchanged.

## Scope and framing

- Separate paper: adults with poor sleep in combination with hypertension may
  be particularly vulnerable to brain injury. This paper reports moderation
  only, with no plain main-effect results.
- Shares this repository, `_targets.R`, the targets store and upstream data
  preparation with the main paper (`moderation_targets` group). Main-paper
  targets and outputs must not change, apart from the agreed move of generic
  report JavaScript into a shared file (same content and behaviour).
- Outcomes: all existing plasma, CSF and MRI outcomes. Predictors: the existing
  seven PSG measures. Profiles: biomarker, MRI, TST, AHI and WASO adjustments.
  Cohorts: model-specific, common complete-case and paired.
- Out of scope for now: FDR correction, between-group contrast differences,
  matched main-effect or primary references, overlay views, minimum subgroup
  sizes and publication-mode report rendering.

## Moderators

| Moderator | Variable | Type | Label |
|---|---|---|---|
| Nocturnal hypertension | `nocturnal_htn` (derived) | Binary Yes/No | Nocturnal hypertension |
| BP dipping | `BP24h_dipper` (existing) | Binary Yes/No | BP dipping |
| Night-time systolic BP | `BP24h_asleep_sys_mean` | Continuous, linear | Night-time systolic BP (mmHg) |

- `nocturnal_htn` is "Yes" if `BP24h_asleep_sys_mean >= 120` or
  `BP24h_asleep_dia_mean >= 70`. It is "Yes" if either reading meets its
  threshold, even if the other is missing. It is "No" only if both readings are
  present and below threshold. Otherwise it is missing. Thresholds are explicit
  targets.
- Binary moderators are factors with "No" as the first (reference) level.
  Reference coding does not affect subgroup effects or the joint test. It only
  affects ordering, colours and raw coefficients.
- Each moderator is a separate analysis, fitted separately.

## Analysis population

- `moderation_analysis_data` is a `copy()` of `shared_analysis_data`, with
  `nocturnal_htn` derived and the dipper factor levels set. It then keeps only
  participants with all three moderators non-missing (the ABPM population).
  The existing per-variable exclusions, including BP QC IDs already in
  `variable_exclusions.csv`, apply upstream. Agents must not open that file.
- The existing cohort definitions are applied unchanged within this population:
  - model-specific complete cases;
  - a moderation common complete-case cohort, built by
    `prepare_complete_case_data` on the ABPM population;
  - paired per-biomarker cohorts with identical rows for both fluids.
  Every moderator therefore uses the same rows within each cohort.
- Knots, contrast percentiles, moderator percentiles and plot X windows are
  computed from this paper's populations and samples, so they may differ from
  the main paper's.

## Model and inference

- For each existing model specification and each moderator, fit
  `outcome ~ rcs(sleep) * moderator + base covariates + profile extras`, with
  the existing spline covariates and knot rules. Hypertensive medication
  remains a base covariate. Night-time systolic BP enters linearly.
- Joint interaction test: the full model versus the additive model
  (`rcs(sleep) + moderator + covariates`). Report conventional F and HC3 Wald
  p-values.
- Report sleep contrasts at the existing 25th, 50th and 75th percentile pairs,
  with conventional and HC3 inference:
  - Overall: averaged over the model sample at each participant's observed
    moderator value. Label it "Averaged over moderator" and show it in tables
    only, not in plots.
  - Binary moderators: within each subgroup, with the subgroup N.
  - Systolic BP: with the moderator set to its 25th, 50th and 75th percentiles
    in the model sample, averaged over the sample.
- No FDR correction or q-values. Every row reports model N, excluded counts and,
  where applicable, the subgroup N. If a fit fails, it errors rather than being
  skipped.

## Plots

- Adjusted prediction curves with confidence bands, one per subgroup or
  systolic percentile, from `marginaleffects::plot_predictions(draw = FALSE)`.
  Plots show conventional bands only; HC3 inference is in the tables. Each
  curve is clipped to its model's 3rd–97th percentile sleep window.
- The X range for each predictor is the 3rd–97th percentile of the ABPM
  population. Y limits are fitted to the visible bands, plus observations when
  points are shown, with 4% padding. Use the cowplot theme and a bottom legend.
- Optional observed points from the exact model sample: coloured by subgroup,
  or with a continuous colour scale for systolic BP. Points are unadjusted and
  carry no identifiers.
- Views: all-fluid and all-MRI panels, and paired-biomarker views showing both
  fluids. No single-outcome views (each outcome appears in its panel). One
  shared legend per panel; continuous-moderator points share one colour scale
  per job. About 1,200 PNGs in total.

## Report

- A separate self-contained offline HTML,
  `<output_root>/moderation/sleep-bp-moderation-exploration.html`, rendered
  only in exploration mode (100 dpi PNG, no PDF). Assets are stored under
  `<output_root>/moderation/report-assets/exploration/`.
- Tabs: Moderation and Demographics. No methods section.
- Moderation selectors: moderator, cohort, adjustment profile, predictor,
  outcome group, table inference (default conventional) and contrast (default
  25th–75th, or all). Global points toggle, off by default.
- Table columns: outcome, subgroup or systolic level, N, subgroup N, contrast,
  difference (95% CI), p and interaction p. CSV downloads contain the
  selection's full-precision data, all contrasts and both inference types.
- No model fitting in the document. No participant-level data in the payload.

## Demographics

- A new table for this paper, not stratified by moderator. It covers the ABPM
  analysis population, the moderation common complete-case cohort and each
  measurement-available paired cohort.
- It uses the existing demographic variables, plus `BP24h_asleep_sys_mean`,
  `BP24h_asleep_dia_mean` (continuous), `BP24h_dipper` and `nocturnal_htn`
  (categorical). Summaries follow the existing format.

## Implementation map

New:

- `R/moderation_helpers.R`: `derive_nocturnal_htn`,
  `prepare_moderation_data`, `fit_moderation`, `extract_moderation_results`,
  `predict_moderation_curves`, `extract_moderation_observations`,
  `build_moderation_plot` and the moderation payload writer.
- `R/moderation_targets.R`: thresholds, `moderator_spec`,
  `moderation_analysis_data`, the common complete-case cohort,
  `moderation_model_spec` (the existing spec builder crossed with
  `moderator_spec`), fits, results, predictions, observations, X limits,
  plot specs and jobs, files, fragments, payload, the Quarto shell, the
  published report, demographics and result CSV exports under
  `<output_root>/moderation/`.
- `report/moderation/`: a Quarto shell, `controls.html` and `moderation.js`.
- `report/report-common.js`: selector, table, CSV, download and tab helpers
  moved out of `report.js`.

Generalised, with main-paper outputs kept identical:

- `make_plot_jobs`: job key columns become an argument (default unchanged).
  Moderation jobs also key on the moderator.
- `write_plot_job` / `build_job_components`: the plot builder becomes an
  argument (default `build_report_plot`).
- `publish_report`: the output filename becomes an argument.
- `report.js` and the main Quarto shell: load `report-common.js`.

Removed: `R/interaction_targets.R`, `R/interaction_plot_helpers.R` and their
references in the README and `config/README.md`.

`_targets.R`: add `moderation_targets` and remove the commented-out interaction
group.

## Verification (data-free only)

- `nocturnal_htn`: both below, each at threshold, one missing with the other
  high or low, and both missing.
- Spec crossing and moderator sample variables; ABPM population filter.
- Interaction and additive formulas; the joint test; subgroup, overall and
  continuous-percentile contrasts on synthetic fits.
- Plot job keys with a moderator, and moderation plot construction.
- Payload, published HTML and UI (Node) on synthetic fixtures.
- Main paper: unchanged plot specs, jobs, payload tables and UI behaviour on
  the existing fixtures.
- Pipeline definition check per `tests/README.md` (source-only, synthetic).
