# Analysis configuration

## Agent confidentiality boundary

**Agents MUST NOT read any data files or execute code that could reveal study data.** See `../AGENTS.md` for the mandatory rules. This document describes configuration semantics; it does not authorize agents to open configuration CSVs (including participant exclusion lists), inspect inputs or outputs, or run the pipeline. Instructions below to edit configuration are for human operators or specifically authorized tasks. Scientific changes also require explicit approval.

## Common-cohort primary analyses

`model_spec` retains every existing profile with `cohort = "model_specific"`
and repeats only the `biomarker` and `mri` profiles with
`cohort = "standard_complete"`. The latter use `standard_complete_case_data`:
complete cases across the union of standard biomarker/MRI outcomes, all sleep
predictors, base covariates, and those profiles' extra covariates. Existing
exclusions and transformations apply before cohort selection. Sensitivity-only
variables such as AHI and the disabled BP-dipping moderator do not determine
this cohort.

Common-cohort model preparation errors if it would exclude additional rows.
Result tables distinguish `n_excluded_cohort` (relative to shared analysis data)
from `n_excluded_missing` (within the selected input cohort), alongside
`n_complete`. `primary_cohort_count_comparison` is an in-memory table comparing
original and common-cohort model counts; it does not write a file.

Formulas and inference methods are unchanged. Knots and percentile contrast
endpoints are calculated from each fitted cohort, so original-versus-restricted
contrasts may use different endpoints. FDR families are kept separate by cohort.
Existing outputs retain their locations; common-cohort tables and plots go under
`<output_root>/standard_complete/<analysis_profile>/results/` and `plots/`.
The existing adjustment-sensitivity comparison export and disabled interaction
pipeline use only `model_specific` models.

## Output directory

Set `OUTPUT_DIR` in the project `.env` file to choose the root directory for result tables and plots, including interaction exports. If unset, it defaults to `outputs`. Relative paths are resolved from the project working directory. Leave the variable unset rather than setting it to an empty string to use the default.

The entrypoint reads this into `output_root` and passes it explicitly to export helpers; it is not a separate target. Existing profile and results/plots subdirectories are retained.

## Model outcomes

Edit `model_outcomes.csv` with one row per profile–outcome combination:

- `analysis_profile`: profile name, such as `primary` or `tst_sensitivity`.
- `outcome`: exact analysis column name; derived names such as `wmh_log` are allowed.
- `extra_covariates`: additional adjustment column names separated by semicolons, for example `eTIV;AHI`. Leave blank for no additional adjustments. Shared base covariates are still defined in R.

Keep the existing headers and save as comma-separated CSV. Spaces around entries are trimmed. Do not use R syntax or empty entries within a semicolon list. Row order is preserved. Profiles are derived from this table; the existing model-specification code expands each row over eligible predictors, excluding predictors already listed as extra covariates.

The file is tracked by `targets`; changing it may change model specifications and trigger refitting. Adding outcomes may also require updating their preparation in R, plus their labels and panel membership in `outcome_settings.csv`.

## Outcome settings

Edit `outcome_settings.csv` with one row per outcome:

- `outcome`: exact analysis column name, matching `model_outcomes.csv`.
- `outcome_label`: individual-plot y-axis label and readable label in result exports.
- `panel_label`: short label for composite panels.
- `y_min`, `y_max`: numeric y-axis display limits; these do not exclude observations or change fitted models.
- `outcome_family`: FDR correction family (`plasma`, `csf`, or `mri` in the current analyses). Changing this is a statistical decision: it changes which contrast p-values are adjusted together.
- `panel`: `fluid` or `mri`, selecting the panel and its labelling style. This is independent of FDR family membership.

Within each panel, CSV row order determines placement: left-to-right in two columns, then top-to-bottom. Fluid panels use the first outcome's `panel_label` for each pair; MRI panels label individual plots. An odd number of outcomes leaves the final slot empty. To reorder plots, move their CSV rows; explicit row/column fields are not needed.

Each individual plot target returns one table row with its profile, predictor, outcome, and a plot list-column. Panel exports filter this aggregated table by profile and predictor, select panel membership from the available outcomes, and match plots to CSV row order. They do not need a separate model-specification lookup. The configuration is assumed to provide all plots needed for each selected panel; there is no separate completeness check. The two existing panel styles and filename suffixes remain defined in R; their builders receive only ordered plots and labels.

Quote labels containing commas, as in `"pTau-217 (log, pg/mL)"`. This file is tracked by `targets` and read into one `outcome_settings` target used directly by results, plots, and exports. Display edits may re-trigger downstream FDR processing, but not model fitting.

## Sensitivity comparison export

The `sensitivity_comparison_file` target writes `<output_root>/sensitivity_comparison.csv` from existing HC3 results. `sensitivity_comparison_spec` in `R/constant_targets.R` explicitly pairs the `biomarker` reference profile with `tst_sensitivity` and `ahi_sensitivity`; the MRI profile is not included.

Each row pairs a predictor, outcome, and contrast present in both profiles. The CSV contains only `reference_profile`, `sensitivity_profile`, `predictor`, `outcome`, `contrast`, `reference_estimate`, `reference_p_value`, `sensitivity_estimate`, `sensitivity_p_value`, `estimate_change`, and `estimate_change_sd`. Predictor and outcome columns contain readable labels rather than raw variable names. The contrast label (for example, `p25_to_p50`) is retained without separate endpoint columns. `estimate_change` is sensitivity minus reference, calculated before rounding all three estimates to three decimal places. The two p-value columns are the unadjusted HC3 p-values for each model's contrast, rounded to three significant figures; they are not overall spline tests or tests of the difference between models. Confidence limits, sample counts, and direction-change flags are omitted.

This is a descriptive comparison, with no new fits or contrast calculations. Each model retains its own percentile values and complete-case sample, so differences can reflect changes in endpoints, sample composition, and adjustment. Raw changes are on the modelled outcome scale and should not be ranked across different outcomes. `estimate_change_sd` divides the unrounded change by the outcome's sample SD in the reference model's complete-case data, then rounds to three decimal places. For logged outcomes, this uses the logged outcome's SD. The dynamically branched `main_effect_outcome_sd` target extracts these SDs from existing model bundles; it does not refit models. The standardised change supports comparisons across outcome scales, but does not remove differences in samples or predictor endpoints. No confidence interval, p-value, or FDR adjustment is calculated for the difference itself.

## Prediction curves

Prediction tables are calculated with `marginaleffects::plot_predictions(draw = FALSE)`, using the predictor as `condition` and adding the moderator for interaction curves. Grid construction and representative covariate values follow the library's defaults, as in the original QMD approach; there is no separate grid-setting target. Confidence levels remain controlled by `plot_conf_level`, and predictions use the model's standard covariance (`vcov = NULL`). These are conditional curves, not participant-averaged predictions.

Plot formatting remains a separate step. The configured x-axis percentile limits and outcome y-axis limits affect display, not the prediction grid. Exact numerical equivalence to the former custom grid has not been tested.

## Predictor labels

Edit `predictor_labels.csv` with columns `predictor` (exact predictor column name) and `predictor_label` (plot x-axis and exported label). This file does not select which predictors are analysed; that list remains in R.

There are no display-order columns or explicit result-export sorting. Exports retain the order produced by result assembly and joins, not a user-defined order from these CSVs. Sort the exported tables separately when needed.

## Variable exclusions

Edit `variable_exclusions.csv` in a text editor or spreadsheet, and save it as a comma-separated CSV with the existing headers.

- `variable`: exact original dataset column name, before transformations.
- `excluded_subject_ids`: whole-number participant IDs separated by semicolons, for example `34;98;119;222`. Spaces around IDs are allowed. A blank cell means no exclusions for that variable.
- Use one row per variable. Do not include R syntax such as `c(...)`, or a trailing semicolon.

These rules set only the specified measurements to missing (`NA`) for the listed participants, in every analysis profile. They do not delete participant rows. Derived variables inherit the missing values.

The pipeline tracks this CSV as an input file. Changes are picked up on the next run. The reader converts the ID cells into numeric vectors and reports malformed IDs as errors.
