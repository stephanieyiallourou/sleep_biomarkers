# Approved sleep × blood-pressure moderation plan

Implementation specification agreed in the interactive planning session for a
new paper. This file contains design decisions only, not study inputs or
results. Main-effect decisions in `report-plan.md` remain unchanged.

## Scope and framing

- Separate paper: adults with poor sleep in combination with hypertension may
  be particularly vulnerable to brain injury. This paper reports moderation
  only, with no plain main-effect results.
- Shares this repository, the pipeline, the targets store and upstream data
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
| Night-time systolic BP dip | `BP24h_asleep_sys_dip_percent` | Continuous, linear | Night-time systolic BP dip (%) |

- `nocturnal_htn` is "Yes" if `BP24h_asleep_sys_mean >= 120` or
  `BP24h_asleep_dia_mean >= 70`. It is "Yes" if either reading meets its
  threshold, even if the other is missing. It is "No" only if both readings are
  present and below threshold. Otherwise it is missing. Thresholds are explicit
  targets.
- Population consequence (decided 2026-12-08): the continuous moderator is
  the systolic reading itself, so a participant missing systolic is outside the
  ABPM population even when a diastolic reading of at least 70 would make
  `nocturnal_htn` "Yes". All moderators are analysed on the same participants,
  so demographics, the complete-case cohort and comparisons across moderators
  share one population. On the real data no participant is in that situation
  (checked by the user), so the rule excludes nobody it would otherwise keep.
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
  - Systolic BP dip %: with the moderator set to its 10th and 90th percentiles
    in the model sample, averaged over the sample.
- Counts follow the main paper: `n_source` (everyone supplied) =
  `n_excluded_cohort` (dropped before the cohort dataset, including missing
  blood pressure) + `n_excluded_missing` (dropped within it for missing model
  variables) + `n_complete` (decided 2026-12-08).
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
  points are shown, with 4% padding. Use the lab theme (`theme_lab()`, identical to the cowplot theme used before) and a bottom legend.
- Optional observed points from the exact model sample for the binary
  moderators, coloured by subgroup. The continuous systolic BP dip moderator
  shows curves only, with no points or colour bar. Points are unadjusted and
  carry no identifiers.
- Views: all-fluid and all-MRI panels, and paired-biomarker views showing both
  fluids. No single-outcome views (each outcome appears in its panel). One
  shared legend per panel. About 1,200 PNGs in total.

## Report

- A separate self-contained offline HTML,
  `<output_root>/moderation/sleep-bp-moderation-exploration.html`, rendered
  only in exploration mode (150 dpi WebP, no PDF). Assets are stored under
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
- It uses the existing demographic variables, plus `BP24h_asleep_sys_mean`, `BP24h_asleep_sys_dip_percent`,
  `BP24h_asleep_dia_mean` (continuous), `BP24h_dipper` and `nocturnal_htn`
  (categorical). Summaries follow the existing format.

## Implementation map

The moderation paper is part of the stage files, after the workbench migration
(the original design put it in separate `moderation_*` files):

- `R/02-prepare.R`: `derive_nocturnal_htn`, `prepare_moderation_data`.
- `R/03-models.R`: `make_moderation_specs` (the existing spec builder crossed with
  `moderator_spec`) and `fit_moderation`.
- `R/04-results.R`: `extract_moderation_results`, `predict_moderation_curves`,
  `extract_moderation_observations` and the result CSV writer.
- `R/05-plots.R`: `make_moderation_plot_specs`, `build_moderation_plot`,
  `compose_moderation_plot`.
- `R/06-report.R`: the moderation payload writer.
- `pipeline/`: thresholds, `moderator_spec` and the populations (02); model
  specs and fits, one static layer by cohort (03); results, predictions,
  observations, demographics and exports under `<output_root>/moderation/`
  (04); X limits, plot specs, jobs and files (05); fragments, payload, the
  Quarto shell and the published report (06).
- `report/moderation.qmd`, `report/moderation-controls.html`,
  `report/moderation.js`; shared selector helpers in `report/report-common.js`.

Generalised, with main-paper outputs kept identical: `make_plot_jobs` (job key
columns are an argument), `write_plot_job` / `build_job_components` (the plot
builder is an argument), `publish_report` (the output filename is an argument).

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
